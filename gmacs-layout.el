;;; gmacs-layout.el --- Layout save, list and best-effort restore for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; The GUI owns its own layout (DESIGN.org D5): which buffers are open as
;; tabs, which one is in front, and whatever else the browser chooses to
;; remember.  This file persists that arrangement and restores it
;; (DESIGN.org section 8 "Layouts", API.org section 10.12).
;;
;; Storage.  Every layout is one JSON file:
;;
;;     <user-emacs-directory>/gmacs/layouts/<daemon>/<name>.json
;;
;; `gmacs-layout-directory' is the `layouts/' directory itself; the
;; per-daemon subdirectory is how layouts are *scoped per daemon, keyed by
;; `server-name'*.  Buffers are daemon-numbered ("1:Claude Agent @ .claude"),
;; so a layout saved on daemon 1 cannot match on daemon 2, and two daemons
;; that both save a layout called "default" must not overwrite each other.
;; Both directory levels are created with mode #o700 and every file is
;; written with mode #o600.  Files are written to a temporary file in the
;; same directory and renamed into place, so a crash mid-write never leaves
;; a truncated layout behind.
;;
;; The file holds an envelope around the browser's opaque layout:
;;
;;     {"schemaVersion":1, "name":"default", "daemon":"0",
;;      "savedAt":1764800000, "layout":{...}}
;;
;; The layout itself is never interpreted on save.  It is validated only as
;; far as being a JSON-encodable keyword plist of bounded size.
;;
;; Names.  `gmacs-layout-file' maps every character of a layout name outside
;; [A-Za-z0-9_-] to "_", so a name can never escape the directory ("../x",
;; "/etc/passwd", "a\0b" all stay inside).  Over-long names are truncated
;; and suffixed with a hash of the original so the result stays a valid,
;; deterministic file name.  The original, unsanitised name is stored in the
;; envelope and is what `gmacs-layout-list' reports.  Two names that sanitise
;; to the same file ("my layout", "my_layout") share that file: the later
;; save replaces the earlier one, exactly as saving under the same name would.
;;
;; Restore is explicitly best-effort.  A daemon restart kills buffers.
;; `gmacs-layout-restore' reports every buffer the layout refers to, in
;; layout order, and an entry whose buffer no longer exists is returned with
;; :missing t and a human-readable :reason.  IT IS NEVER OMITTED: silent
;; dropping is how a layout is lost without anyone noticing (DESIGN.org
;; section 8).  Restore does not touch Emacs windows or create buffers; the
;; browser re-opens the surviving tabs from the report.
;;
;; Only `gmacs-layout-save' and `gmacs-layout-file' signal, and only
;; `gmacs-error' for invalid input, which `gmacs-protocol-handle' turns into
;; an `error' message.  Listing, loading, deleting and restoring never
;; signal: an unreadable or corrupt file is logged and reported, not raised.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'gmacs-core)

;;;; Limits
;;
;; These are hard safety bounds, not preferences, so they are constants
;; rather than settings (API.org section 3.1 reserves `defcustom' for
;; gmacs-settings.el).

(defconst gmacs--layout-max-bytes (* 1024 1024)
  "Largest layout file, in bytes, that is written or read.
A layout is a handful of buffer names; anything near this size is either
a bug or hostile, and reading it would stall the single Emacs thread.")

(defconst gmacs--layout-max-name-length 200
  "Longest layout name, in characters, that `gmacs-layout-save' accepts.")

(defconst gmacs--layout-max-file-stem 64
  "Longest sanitised file-name stem, in characters.
Longer stems are truncated and suffixed with a hash of the original name
so that the file name stays deterministic and below file-system limits.")

(defconst gmacs--layout-max-files 1000
  "Most layout files `gmacs-layout-list' reads for one daemon.
Bounds the work a single `list-layouts' message can cause.")

(defconst gmacs--layout-max-depth 4
  "How deeply `gmacs-layout-restore' looks for buffer names in a layout.")

(defconst gmacs--layout-buffer-keys '(:tabs :active :primary :buffers :splits :sidebar)
  "Layout keys whose values name buffers, in report order.
The browser's layout (assets/gmacs.js `currentLayout') carries `tabs', an
array of buffer names, and `active', the name in front.  The remaining
keys cover the other parts of the DESIGN.org D5 arrangement - primary
view, splits and sidebar - should the browser start saving them.  A
value may be a buffer name, an array of values, or an object carrying a
`buffer' or `name' field.")

(defconst gmacs--layout-file-regexp "\\`[A-Za-z0-9_-]+\\.json\\'"
  "Regexp matching the non-directory part of a layout file name.")

;;;; Helpers

(defun gmacs--layout-daemon-name ()
  "Return this daemon's `server-name' as a string, defaulting to \"0\"."
  (let ((name (and (boundp 'server-name) (symbol-value 'server-name))))
    (if (and (stringp name) (not (string-empty-p name)))
        (substring-no-properties name)
      "0")))

(defun gmacs--layout-hash (string)
  "Return the first 16 hex digits of the SHA-1 of STRING, as UTF-8."
  (substring (secure-hash 'sha1 (encode-coding-string string 'utf-8 t)) 0 16))

(defun gmacs--layout-sanitize (string)
  "Return STRING with every character outside [A-Za-z0-9_-] replaced by \"_\".
A result longer than `gmacs--layout-max-file-stem' is truncated and
suffixed with a hash of STRING.  Returns nil when STRING is not a string
or is empty."
  (when (and (stringp string) (not (string-empty-p string)))
    (let ((clean (replace-regexp-in-string
                  "[^A-Za-z0-9_-]" "_" (substring-no-properties string) t t)))
      (if (<= (length clean) gmacs--layout-max-file-stem)
          clean
        (concat (substring clean 0 (- gmacs--layout-max-file-stem 17))
                "-" (gmacs--layout-hash string))))))

(defun gmacs--layout-daemon-key ()
  "Return the directory name scoping layouts to this daemon.
It is `server-name' sanitised to [A-Za-z0-9_-]; when sanitising changed
anything a hash of the real name is appended, so two daemons whose names
differ only in punctuation never share a directory."
  (let* ((daemon (gmacs--layout-daemon-name))
         (clean (gmacs--layout-sanitize daemon)))
    (if (equal clean daemon)
        clean
      (concat (substring clean 0 (min (length clean) 40))
              "-" (gmacs--layout-hash daemon)))))

(defun gmacs--layout-ensure-directory (dir)
  "Create DIR, with parents, using mode #o700, and tighten it if looser.
Return DIR."
  (unless (file-directory-p dir)
    (with-file-modes #o700
      (make-directory dir t)))
  (let ((modes (file-modes dir)))
    (when (and modes (/= 0 (logand modes #o077)))
      (set-file-modes dir #o700)))
  dir)

(defun gmacs--layout-daemon-directory ()
  "Return this daemon's layout directory, creating it with mode #o700."
  (gmacs--layout-ensure-directory
   (file-name-as-directory
    (expand-file-name (gmacs--layout-daemon-key) (gmacs-layout-directory)))))

(defun gmacs--layout-path (name)
  "Return the layout file for NAME, or nil when NAME is not a usable name.
Never signals for a bad NAME."
  (when (and (stringp name) (not (string-blank-p name)))
    (let ((stem (gmacs--layout-sanitize name)))
      (when stem
        (expand-file-name (concat stem ".json") (gmacs--layout-daemon-directory))))))

(defun gmacs--layout-keyword-plist-p (value)
  "Return non-nil when VALUE is a non-empty plist whose keys are keywords."
  (and (consp value)
       (proper-list-p value)
       (cl-evenp (length value))
       (cl-loop for (key _) on value by #'cddr always (keywordp key))))

(defun gmacs--layout-read-file (path &optional level)
  "Read and decode the layout envelope in PATH.
Return the decoded plist, or nil when PATH is missing, too large,
unreadable or not a JSON object.  Never signals.  A file that exists but
cannot be used is logged at LEVEL, default `warn'; listing passes `info'
so that one corrupt file does not raise a warning on every refresh of
the picker, where it stays visible anyway."
  (let ((level (or level 'warn))
        (name (file-name-nondirectory path)))
    (condition-case err
        (let ((size (file-attribute-size (file-attributes path))))
          (cond
           ((not (and size (file-regular-p path) (file-readable-p path))) nil)
           ((> size gmacs--layout-max-bytes)
            (gmacs-log level "Ignoring layout file %s: %d bytes exceeds the %d byte limit"
                       name size gmacs--layout-max-bytes)
            nil)
           (t
            (let* ((text (with-temp-buffer
                           (set-buffer-multibyte nil)
                           ;; Literally: no format conversion, no
                           ;; decompression, no file-name handlers' hooks.
                           (insert-file-contents-literally
                            path nil 0 gmacs--layout-max-bytes)
                           (decode-coding-string
                            (buffer-substring-no-properties (point-min) (point-max))
                            'utf-8-unix t)))
                   (decoded (gmacs-json-decode text)))
              (if (gmacs--layout-keyword-plist-p decoded)
                  decoded
                (gmacs-log level "Ignoring layout file %s: not a JSON object" name)
                nil)))))
      (error
       (gmacs-log level "Ignoring layout file %s: %s" name (error-message-string err))
       nil))))

(defun gmacs--layout-envelope-ours-p (envelope)
  "Return non-nil when ENVELOPE was saved by this daemon.
An envelope without a daemon field is accepted, because its directory
already scopes it."
  (let ((daemon (plist-get envelope :daemon)))
    (or (not (stringp daemon))
        (equal daemon (gmacs--layout-daemon-name)))))

(defun gmacs--layout-write (path content)
  "Write the string CONTENT to PATH atomically with mode #o600.
CONTENT is written to a temporary file in the same directory, which is
then renamed over PATH, so readers never see a partial file."
  (let ((temp (make-temp-file
               (expand-file-name ".gmacs-layout-" (file-name-directory path))
               nil ".tmp"))
        (done nil))
    (unwind-protect
        (progn
          (set-file-modes temp #o600)
          (with-temp-buffer
            (insert content)
            (let ((coding-system-for-write 'utf-8-unix)
                  (create-lockfiles nil)
                  (write-region-inhibit-fsync nil))
              (write-region nil nil temp nil 'silent)))
          (rename-file temp path t)
          (setq done t))
      (unless done
        (ignore-errors (delete-file temp))))
    (set-file-modes path #o600)
    path))

(defun gmacs--layout-buffer-name (value)
  "Return the buffer name VALUE designates, or nil.
VALUE is a string, or an object carrying a `buffer' or `name' string."
  (cond
   ((stringp value) value)
   ((gmacs--layout-keyword-plist-p value)
    (let ((buffer (plist-get value :buffer))
          (name (plist-get value :name)))
      (cond ((stringp buffer) buffer)
            ((stringp name) name))))))

(defun gmacs--layout-absent-p (value)
  "Return non-nil when VALUE means \"nothing here\" rather than a reference."
  (memq value '(nil :null :false)))

(defun gmacs--layout-describe (value)
  "Return a short printable description of the unusable layout VALUE."
  (let ((text (condition-case nil
                  (format "%S" value)
                (error "unprintable value"))))
    (substring-no-properties
     (if (> (length text) 80) (concat (substring text 0 77) "...") text))))

(defun gmacs--layout-collect (value depth push)
  "Call PUSH on every buffer reference in VALUE, in order.
PUSH receives either (:name STRING) or (:invalid VALUE).  DEPTH bounds
the recursion into arrays and lists."
  (cond
   ((gmacs--layout-absent-p value))
   ((gmacs--layout-buffer-name value)
    (funcall push (list :name (gmacs--layout-buffer-name value))))
   ((and (> depth 0) (vectorp value))
    (mapc (lambda (item) (gmacs--layout-collect item (1- depth) push)) value))
   ((and (> depth 0) (consp value) (proper-list-p value)
         (not (keywordp (car value))))
    (mapc (lambda (item) (gmacs--layout-collect item (1- depth) push)) value))
   ((and (> depth 0) (gmacs--layout-keyword-plist-p value))
    ;; A nested object without its own buffer field, e.g. a split
    ;; {"left": "a", "right": "b"}.  Report every value it holds.
    (cl-loop for (_key item) on value by #'cddr
             do (gmacs--layout-collect item (1- depth) push)))
   (t (funcall push (list :invalid value)))))

(defun gmacs--layout-entry (reference)
  "Return the restore entry for REFERENCE, as built by `gmacs--layout-collect'."
  (let ((name (plist-get reference :name)))
    (cond
     ((plist-member reference :invalid)
      (list :buffer (gmacs--layout-describe (plist-get reference :invalid))
            :missing t
            :reason "This part of the saved layout does not name a buffer."))
     ((string-blank-p name)
      (list :buffer (substring-no-properties name)
            :missing t
            :reason "This part of the saved layout has an empty buffer name."))
     (t
      (let ((buffer (get-buffer name)))
        (if (and buffer (buffer-live-p buffer))
            (list :buffer (substring-no-properties name)
                  :missing :false
                  :reason :null)
          (list :buffer (substring-no-properties name)
                :missing t
                :reason (format "No buffer named \"%s\" is open in Emacs any more; it was closed or Emacs was restarted since the layout was saved."
                                (substring-no-properties name)))))))))

;;;; Public API

(defun gmacs-layout-directory ()
  "Return the directory holding Gmacs layouts, creating it if absent.
The directory is (expand-file-name \"gmacs/layouts/\"
`user-emacs-directory'), created with mode #o700 and tightened to #o700
if it exists with looser permissions.  Layouts for each daemon live in a
subdirectory of it named after that daemon's `server-name'."
  (gmacs--layout-ensure-directory
   (expand-file-name "gmacs/layouts/" user-emacs-directory)))

(defun gmacs-layout-file (name)
  "Return the absolute path of the layout file for NAME.
NAME is sanitised to [A-Za-z0-9_-], so the file always lies inside this
daemon's layout directory under `gmacs-layout-directory', whatever NAME
contains.  Signals `gmacs-error' when NAME is not a non-blank string."
  (or (gmacs--layout-path name)
      (gmacs-error "A layout name must be a non-blank string, not %s"
                   (gmacs--layout-describe name))))

(defun gmacs-layout-save (name layout)
  "Save LAYOUT under NAME for this daemon and return the file's path.
LAYOUT is an opaque, non-empty keyword plist, as the browser sent it; it
is stored unchanged together with NAME, this daemon's `server-name' and
the time.  Saving under an existing name replaces that layout.  The
file is written atomically with mode #o600.  Signals `gmacs-error' when
NAME is blank or longer than `gmacs--layout-max-name-length' characters,
when LAYOUT is not a keyword plist that encodes as JSON, or when the
encoded layout exceeds `gmacs--layout-max-bytes'."
  (unless (and (stringp name) (not (string-blank-p name)))
    (gmacs-error "A layout needs a name"))
  (when (> (length name) gmacs--layout-max-name-length)
    (gmacs-error "A layout name may be at most %d characters long"
                 gmacs--layout-max-name-length))
  (unless (gmacs--layout-keyword-plist-p layout)
    (gmacs-error "The layout to save must be a JSON object"))
  (let* ((name (substring-no-properties name))
         (envelope (list :schemaVersion 1
                         :name name
                         :daemon (gmacs--layout-daemon-name)
                         :savedAt (floor (float-time))
                         :layout layout))
         (json (condition-case err
                   (gmacs-json-encode envelope)
                 (error (gmacs-error "The layout cannot be saved as JSON: %s"
                                     (error-message-string err)))))
         (path (gmacs-layout-file name)))
    (when (> (string-bytes json) gmacs--layout-max-bytes)
      (gmacs-error "The layout is too large to save (%d bytes; the limit is %d)"
                   (string-bytes json) gmacs--layout-max-bytes))
    (gmacs--layout-write path json)
    (gmacs-log 'info "Saved layout %s to %s" name path)
    path))

(defun gmacs-layout-load (name)
  "Return the layout plist saved under NAME for this daemon, or nil.
The value is the opaque layout exactly as `gmacs-layout-save' received
it, decoded with `gmacs-json-decode'.  Returns nil, without signalling,
when NAME is not a usable name, when no such layout exists, or when its
file is unreadable, corrupt or belongs to another daemon."
  (let ((result
         (gmacs-safely "loading a layout"
           (let* ((path (gmacs--layout-path name))
                  (envelope (and path (file-exists-p path)
                                 (gmacs--layout-read-file path)))
                  (layout (and envelope
                               (gmacs--layout-envelope-ours-p envelope)
                               (plist-get envelope :layout))))
             (and (gmacs--layout-keyword-plist-p layout) layout)))))
    (gmacs-result-value result)))

(defun gmacs-layout-list ()
  "Return the layouts saved for this daemon.
The value is a list of (:name S :savedAt N :daemon S), one per layout
file of the current `server-name', sorted by name.  Layouts saved by
other daemons are never included (DESIGN.org section 8).  A corrupt
layout file is still listed, under its file name and modification time,
so that it stays visible and can be deleted.  Never signals."
  (let ((result
         (gmacs-safely "listing layouts"
           (let* ((dir (gmacs--layout-daemon-directory))
                  (daemon (gmacs--layout-daemon-name))
                  (files (directory-files dir t gmacs--layout-file-regexp t))
                  (entries nil))
             (when (> (length files) gmacs--layout-max-files)
               (gmacs-log 'warn "Listing only %d of %d layout files in %s"
                          gmacs--layout-max-files (length files) dir)
               (setq files (seq-take (sort files #'string<) gmacs--layout-max-files)))
             (dolist (path files)
               (when (file-regular-p path)
                 (let* ((envelope (gmacs--layout-read-file path 'info))
                        (stored-name (plist-get envelope :name))
                        (saved-at (plist-get envelope :savedAt))
                        (mtime (file-attribute-modification-time
                                (file-attributes path))))
                   (when (or (null envelope)
                             (gmacs--layout-envelope-ours-p envelope))
                     (push (list :name (if (and (stringp stored-name)
                                                (not (string-blank-p stored-name)))
                                           stored-name
                                         (file-name-base path))
                                 :savedAt (if (natnump saved-at)
                                              saved-at
                                            (if mtime (floor (float-time mtime)) 0))
                                 :daemon daemon)
                           entries)))))
             (sort entries
                   (lambda (a b)
                     (let ((x (plist-get a :name)) (y (plist-get b :name)))
                       (if (string= (downcase x) (downcase y))
                           (string< x y)
                         (string< (downcase x) (downcase y))))))))))
    (gmacs-result-value result)))

(defun gmacs-layout-delete (name)
  "Delete the layout saved under NAME for this daemon.
Return t when a layout file was deleted, nil when there was none or NAME
is not a usable name.  Never signals; a failed deletion is logged and
returns nil."
  (let ((result
         (gmacs-safely "deleting a layout"
           (let ((path (gmacs--layout-path name)))
             (when (and path (file-exists-p path))
               (let ((delete-by-moving-to-trash nil))
                 (delete-file path))
               (gmacs-log 'info "Deleted layout %s" path)
               t)))))
    (and (gmacs-result-value result) t)))

(defun gmacs-layout-restore (layout)
  "Restore LAYOUT on a best-effort basis and report what happened.
LAYOUT is a plist as returned by `gmacs-layout-load'.  Every buffer it
refers to - its `tabs', its `active' buffer, and any `primary',
`buffers', `splits' or `sidebar' entries - is checked in that order,
each buffer once.  The value is

  (:entries [(:buffer S :missing BOOL :reason S-or-:null) ...])

An entry whose buffer no longer exists has :missing t and a
human-readable :reason.  It is never omitted: silent dropping is how a
layout is lost without anyone noticing (DESIGN.org section 8).  A part
of the layout that does not name a buffer is likewise reported as
missing rather than skipped.  Restoring creates no buffer and changes no
Emacs window; the GUI owns its own layout (DESIGN.org D5) and re-opens
the surviving entries itself.  Never signals."
  (let ((result
         (gmacs-safely "restoring a layout"
           (let* ((layout (if (and (gmacs--layout-keyword-plist-p layout)
                                   (plist-member layout :schemaVersion)
                                   (gmacs--layout-keyword-plist-p
                                    (plist-get layout :layout)))
                              ;; A whole envelope was passed; use its layout.
                              (plist-get layout :layout)
                            layout))
                  (seen (make-hash-table :test 'equal))
                  (entries nil)
                  (add (lambda (reference)
                          (let ((key (if (plist-member reference :name)
                                         (plist-get reference :name)
                                       reference)))
                            (unless (gethash key seen)
                              (puthash key t seen)
                              (push (gmacs--layout-entry reference) entries))))))
             (when (gmacs--layout-keyword-plist-p layout)
               (dolist (key gmacs--layout-buffer-keys)
                 (gmacs--layout-collect (plist-get layout key)
                                        gmacs--layout-max-depth add)))
             (list :entries (vconcat (nreverse entries)))))))
    (if (gmacs-result-ok-p result)
        (gmacs-result-value result)
      (list :entries (vector)))))

(provide 'gmacs-layout)

;;; gmacs-layout.el ends here
