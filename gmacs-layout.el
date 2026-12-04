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
;; "/etc/passwd", "a\0b" all stay inside).  Sanitising alone would let two
;; names share a file ("my layout" and "my_layout", or "日本" and "中国",
;; or "Work" and "work" on a case-insensitive file system), and saving or
;; deleting one would silently overwrite or delete the other.  So whenever
;; sanitising changes a name, or the name has an upper-case letter, the
;; stem is lower-cased, truncated if need be, and suffixed with a hash of
;; the original name; a name that is already lower-case [a-z0-9_-] and
;; short maps to itself ("default" -> default.json).  As a backstop the
;; original, unsanitised name is stored in the envelope: loading or
;; deleting a file whose stored name differs from the one asked for
;; does nothing, and saving over such a file is refused.  The stored name
;; is also what `gmacs-layout-list' reports.  The daemon directory is
;; named by the same rule from `server-name'.
;;
;; Restore is explicitly best-effort.  A daemon restart kills buffers.
;; `gmacs-layout-restore' reports every buffer reference in the layout, in
;; layout order, and an entry whose buffer no longer exists is returned with
;; :missing t and a human-readable :reason.  IT IS NEVER OMITTED: silent
;; dropping is how a layout is lost without anyone noticing (DESIGN.org
;; section 8).  Only buffer-reference positions are read (see
;; `gmacs--layout-buffer-keys'); the rest of the layout - sidebar filter
;; text, collapsed groups, widths, mode, theme - is browser state, not
;; buffers, and is never reported.  Restore does not touch Emacs windows or
;; create buffers; the browser re-opens the surviving tabs from the report.
;;
;; Known limitation: the API.org section 10.12 report is only `:entries',
;; in tab order, so it cannot say which buffer was in front; the browser
;; brings the first live entry forward.  Recording the saved `active'
;; buffer in the report needs a contract amendment first (API.org
;; section 1, 11.1).
;;
;; Only `gmacs-layout-directory', `gmacs-layout-file' and
;; `gmacs-layout-save' signal, and only `gmacs-error': invalid input, and
;; file-system failures (an unwritable directory, a full disk), which are
;; re-signalled as `gmacs-error' with a readable message.
;; `gmacs-protocol-handle' turns it into an `error' message.  Listing,
;; loading, deleting and restoring never signal: an unreadable or corrupt
;; file is logged and reported, not raised.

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

(defconst gmacs--layout-max-bytes (* 64 1024)
  "Largest layout file, in bytes, that is written or read.
A layout is a list of tab names and a little browser state; 64 KiB holds
hundreds of tabs.  The bound keeps `gmacs-layout-list', which reads every
layout file on each `layouts' reply, quick on the single Emacs thread.")

(defconst gmacs--layout-max-name-length 200
  "Longest layout name, in characters, that `gmacs-layout-save' accepts.")

(defconst gmacs--layout-max-file-stem 64
  "Longest sanitised file-name stem, in characters.
A stem that needs a hash suffix is truncated so that, with the suffix,
it stays within this length and below file-system limits.")

(defconst gmacs--layout-max-files 256
  "Most layouts one daemon may hold.
`gmacs-layout-save' refuses a new name beyond it, so no saved layout is
ever hidden from `gmacs-layout-list', which reads at most this many
files.  Together with `gmacs--layout-max-bytes' it bounds the work a
single `list-layouts' message can cause.")

(defconst gmacs--layout-max-depth 4
  "How deeply nested arrays of buffer references are followed.")

(defconst gmacs--layout-buffer-keys
  '((:tabs . refs) (:active . ref) (:primary . ref)
    (:buffers . refs) (:splits . refs) (:sidebar . sidebar))
  "Layout keys holding buffer references, in report order, with their shape.
The browser's layout (assets/gmacs.js `currentLayout') carries `tabs', an
array of buffer names, and `active', the name in front.  The remaining
keys cover the other parts of the DESIGN.org D5 arrangement - primary
view, splits and sidebar - should the browser start saving them.

A buffer reference is a buffer name, or an object carrying a `buffer' or
`name' string.  The shapes are:

  ref      a single reference.
  refs     a reference, or an array of references; arrays may nest
           (splits), up to `gmacs--layout-max-depth' levels.
  sidebar  an array of references, or an object whose `buffers' field
           is one.  Any other sidebar content (filter text, collapsed
           groups, widths) is browser state and is not read.

A value at a reference position that is not a usable reference is
reported as missing, never skipped.  Nothing outside these positions is
ever treated as a buffer.")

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
  "Return the file-name stem for STRING, or nil when it is not usable.
A STRING that is non-empty, at most `gmacs--layout-max-file-stem'
characters and made only of [a-z0-9_-] is its own stem.  Any other
STRING - one with a character outside [A-Za-z0-9_-], an upper-case
letter, or too many characters - is lower-cased, has every character
outside [a-z0-9_-] replaced by \"_\", is truncated, and is suffixed with
\"-\" and a hash of STRING itself.  So two different names never share a
stem, even on a case-insensitive file system, and the stem is always
deterministic, short and confined to [a-z0-9_-].  Returns nil when
STRING is not a string or is empty."
  (when (and (stringp string) (not (string-empty-p string)))
    (let ((string (substring-no-properties string))
          (case-fold-search nil))
      (if (and (<= (length string) gmacs--layout-max-file-stem)
               (string-match-p "\\`[a-z0-9_-]+\\'" string))
          string
        (let* ((clean (replace-regexp-in-string
                       "[^a-z0-9_-]" "_" (downcase string) t t))
               (keep (- gmacs--layout-max-file-stem 17)))
          (concat (substring clean 0 (min (length clean) keep))
                  "-" (gmacs--layout-hash string)))))))

(defun gmacs--layout-daemon-key ()
  "Return the directory name scoping layouts to this daemon.
It is `server-name' turned into a stem by `gmacs--layout-sanitize', so
two daemons whose names differ only in punctuation or case never share
a directory."
  (gmacs--layout-sanitize (gmacs--layout-daemon-name)))

(defmacro gmacs--layout-with-file-errors (what &rest body)
  "Run BODY, re-signalling a `file-error' as `gmacs-error'.
WHAT completes the sentence \"Could not ...\" in the message, for
example \"write the layout file\"."
  (declare (indent 1) (debug t))
  `(condition-case err
       (progn ,@body)
     (file-error
      (gmacs-error "Could not %s: %s" ,what (error-message-string err)))))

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

(defun gmacs--layout-stored-name (envelope path)
  "Return the layout name ENVELOPE, read from PATH, is addressed by.
That is the name stored in ENVELOPE when it maps to PATH's file name.
Otherwise - no stored name, a blank one, or one that maps to another
file, as with a hand-copied file - it is PATH's file-name stem, which
`gmacs--layout-sanitize' maps back to PATH, so the layout stays
loadable and deletable under the name it is listed as."
  (let ((stored (plist-get envelope :name))
        (base (file-name-base path)))
    (if (and (stringp stored)
             (not (string-blank-p stored))
             (equal (gmacs--layout-sanitize stored) base))
        stored
      base)))

(defun gmacs--layout-envelope-for-p (envelope path name)
  "Return non-nil when ENVELOPE, read from PATH, is this daemon's layout NAME.
This is the backstop against two names ever sharing a file: a file
holding a layout addressed by another name (see
`gmacs--layout-stored-name') is never loaded, deleted or overwritten
under NAME."
  (and (gmacs--layout-envelope-ours-p envelope)
       (equal (gmacs--layout-stored-name envelope path) name)))

(defun gmacs--layout-write (path content)
  "Write the string CONTENT to PATH atomically with mode #o600.
CONTENT is written to a temporary file in the same directory, which is
then renamed over PATH, so readers never see a partial file."
  (let ((temp (with-file-modes #o600
                (make-temp-file
                 (expand-file-name ".gmacs-layout-" (file-name-directory path))
                 nil ".tmp")))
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

(defun gmacs--layout-collect-ref (value push)
  "Call PUSH on the single buffer reference VALUE.
PUSH receives (:name STRING) for a buffer name, or (:invalid VALUE) for
anything else that is present, so an unusable reference is reported
rather than dropped.  An absent VALUE (nil, :null, :false) is skipped."
  (cond
   ((gmacs--layout-absent-p value))
   ((gmacs--layout-buffer-name value)
    (funcall push (list :name (gmacs--layout-buffer-name value))))
   (t (funcall push (list :invalid value)))))

(defun gmacs--layout-collect-refs (value depth push)
  "Call PUSH on every buffer reference in VALUE, in order.
VALUE is a reference or an array of them; arrays nest up to DEPTH
levels.  See `gmacs--layout-collect-ref' for what PUSH receives."
  (cond
   ((gmacs--layout-absent-p value))
   ((or (vectorp value)
        (and (consp value) (proper-list-p value)
             (not (keywordp (car value)))))
    (if (> depth 0)
        (mapc (lambda (item) (gmacs--layout-collect-refs item (1- depth) push))
              value)
      (funcall push (list :invalid value))))
   (t (gmacs--layout-collect-ref value push))))

(defun gmacs--layout-collect (shape value push)
  "Call PUSH on every buffer reference in VALUE, read as SHAPE.
SHAPE is one of the shapes of `gmacs--layout-buffer-keys'."
  (pcase shape
    ('ref (gmacs--layout-collect-ref value push))
    ('refs (gmacs--layout-collect-refs value gmacs--layout-max-depth push))
    ('sidebar
     (cond
      ((vectorp value)
       (gmacs--layout-collect-refs value gmacs--layout-max-depth push))
      ((gmacs--layout-keyword-plist-p value)
       (gmacs--layout-collect-refs (plist-get value :buffers)
                                   gmacs--layout-max-depth push))))))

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
subdirectory of it named after that daemon's `server-name'.  Signals
`gmacs-error' when the directory cannot be created."
  (gmacs--layout-with-file-errors "create the layouts directory"
    (gmacs--layout-ensure-directory
     (expand-file-name "gmacs/layouts/" user-emacs-directory))))

(defun gmacs-layout-file (name)
  "Return the absolute path of the layout file for NAME.
The file is <`gmacs-layout-directory'>/<server-name stem>/<NAME stem>.json.
NAME is sanitised to [A-Za-z0-9_-] (see `gmacs--layout-sanitize'), so
the file always lies inside this daemon's layout directory, whatever
NAME contains, and two different names never share a file.  Signals
`gmacs-error' when NAME is not a non-blank string or the directory
cannot be created."
  (or (gmacs--layout-with-file-errors "create the layouts directory"
        (gmacs--layout-path name))
      (gmacs-error "A layout name must be a non-blank string, not %s"
                   (gmacs--layout-describe name))))

(defun gmacs--layout-files (dir)
  "Return the absolute paths of the layout files in DIR, sorted.
Only files a layout name can address are included, that is files whose
stem `gmacs--layout-sanitize' maps to itself; anything else in DIR was
not written by this file and is ignored."
  (sort (seq-filter
         (lambda (path)
           (let ((base (file-name-base path)))
             (and (equal (gmacs--layout-sanitize base) base)
                  (file-regular-p path))))
         (directory-files dir t gmacs--layout-file-regexp t))
        #'string<))

(defun gmacs-layout-save (name layout)
  "Save LAYOUT under NAME for this daemon and return the file's path.
LAYOUT is an opaque, non-empty keyword plist, as the browser sent it; it
is stored unchanged together with NAME, this daemon's `server-name' and
the time.  Saving under an existing name replaces that layout.  The
file is written atomically with mode #o600.

Signals `gmacs-error' when NAME is blank or longer than
`gmacs--layout-max-name-length' characters; when LAYOUT is empty, is not
a keyword plist or does not encode as JSON; when the encoded layout
exceeds `gmacs--layout-max-bytes'; when NAME is new and this daemon
already holds `gmacs--layout-max-files' layouts; when the file belongs
to a different name; or when the file cannot be written."
  (unless (and (stringp name) (not (string-blank-p name)))
    (gmacs-error "A layout needs a name"))
  (when (> (length name) gmacs--layout-max-name-length)
    (gmacs-error "A layout name may be at most %d characters long"
                 gmacs--layout-max-name-length))
  (cond
   ((null layout) (gmacs-error "A layout cannot be empty"))
   ((not (gmacs--layout-keyword-plist-p layout))
    (gmacs-error "The layout to save must be a JSON object")))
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
    (gmacs--layout-with-file-errors "write the layout file"
      (if (file-exists-p path)
          (let ((existing (gmacs--layout-read-file path)))
            ;; A corrupt file has no envelope and may be replaced.
            (when (and existing
                       (not (gmacs--layout-envelope-for-p existing path name)))
              (gmacs-error "The layout file for %s already holds another layout; choose a different name"
                           name)))
        (when (>= (length (gmacs--layout-files (file-name-directory path)))
                  gmacs--layout-max-files)
          (gmacs-error "There are already %d saved layouts; delete one before saving another"
                       gmacs--layout-max-files)))
      (gmacs--layout-write path json))
    (gmacs-log 'info "Saved layout %s to %s" name path)
    path))

(defun gmacs-layout-load (name)
  "Return the layout plist saved under NAME for this daemon, or nil.
The value is the opaque layout exactly as `gmacs-layout-save' received
it, decoded with `gmacs-json-decode'.  Returns nil, without signalling,
when NAME is not a usable name, when no such layout exists, or when its
file is unreadable, corrupt, belongs to another daemon or was saved
under another name."
  (let ((result
         (gmacs-safely "loading a layout"
           (let* ((path (gmacs--layout-path name))
                  (envelope (and path (file-exists-p path)
                                 (gmacs--layout-read-file path)))
                  (layout (and envelope
                               (gmacs--layout-envelope-for-p envelope path name)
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
                  (files (gmacs--layout-files dir))
                  (entries nil))
             ;; `gmacs-layout-save' never exceeds the limit; only files
             ;; copied in by hand can.
             (when (> (length files) gmacs--layout-max-files)
               (gmacs-log 'warn "Listing only %d of %d layout files in %s"
                          gmacs--layout-max-files (length files) dir)
               (setq files (seq-take files gmacs--layout-max-files)))
             (dolist (path files)
               (let* ((envelope (gmacs--layout-read-file path 'info))
                      (saved-at (plist-get envelope :savedAt))
                      (mtime (file-attribute-modification-time
                              (file-attributes path))))
                 (when (or (null envelope)
                           (gmacs--layout-envelope-ours-p envelope))
                   (push (list :name (gmacs--layout-stored-name envelope path)
                               :savedAt (if (natnump saved-at)
                                            saved-at
                                          (if mtime (floor (float-time mtime)) 0))
                               :daemon daemon)
                         entries))))
             (sort entries
                   (lambda (a b)
                     (let ((x (plist-get a :name)) (y (plist-get b :name)))
                       (if (string= (downcase x) (downcase y))
                           (string< x y)
                         (string< (downcase x) (downcase y))))))))))
    (gmacs-result-value result)))

(defun gmacs-layout-delete (name)
  "Delete the layout saved under NAME for this daemon.
Return t when a layout file was deleted, nil when there was none, NAME
is not a usable name, or the file holds a layout saved under another
name or by another daemon.  A corrupt file is deleted, so that it can be
cleared from the list.  Never signals; a failed deletion is logged and
returns nil."
  (let ((result
         (gmacs-safely "deleting a layout"
           (let ((path (gmacs--layout-path name)))
             (when (and path (file-exists-p path))
               (let ((envelope (gmacs--layout-read-file path 'info)))
                 (when (or (null envelope)
                           (gmacs--layout-envelope-for-p envelope path name))
                   (let ((delete-by-moving-to-trash nil))
                     (delete-file path))
                   (gmacs-log 'info "Deleted layout %s" path)
                   t)))))))
    (and (gmacs-result-value result) t)))

(defun gmacs-layout-restore (layout)
  "Restore LAYOUT on a best-effort basis and report what happened.
LAYOUT is a plist as returned by `gmacs-layout-load'.  Every buffer
reference it holds - its `tabs', its `active' buffer, and any `primary',
`buffers', `splits' or sidebar `buffers' entries, as described in
`gmacs--layout-buffer-keys' - is checked in that order, each buffer
once.  The value is

  (:entries [(:buffer S :missing BOOL :reason S-or-:null) ...])

An entry whose buffer no longer exists has :missing t and a
human-readable :reason.  It is never omitted: silent dropping is how a
layout is lost without anyone noticing (DESIGN.org section 8).  A value
at a buffer-reference position that does not name a buffer is likewise
reported as missing rather than skipped.  Nothing else in the layout -
sidebar filter text, collapsed groups, widths, mode or theme - is read
as a buffer.  Entries follow tab order, so the report does not record
which buffer was in front (see the Commentary).  Restoring creates no
buffer and changes no Emacs window; the GUI owns its own layout
\(DESIGN.org D5) and re-opens the surviving entries itself.  Never
signals."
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
               (pcase-dolist (`(,key . ,shape) gmacs--layout-buffer-keys)
                 (gmacs--layout-collect shape (plist-get layout key) add)))
             (list :entries (vconcat (nreverse entries)))))))
    (if (gmacs-result-ok-p result)
        (gmacs-result-value result)
      (list :entries (vector)))))

(provide 'gmacs-layout)

;;; gmacs-layout.el ends here
