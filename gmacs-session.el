;;; gmacs-session.el --- Multi-daemon session registry for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; Several Emacs daemons usually run side by side on the target machine, so
;; "which daemon am I looking at?" is a day-one question (DESIGN.org section
;; 11).  Every daemon that runs a Gmacs server writes one small JSON file,
;;
;;     <user-emacs-directory>/gmacs/sessions/<server-name>.json
;;
;; holding its name, both OS-assigned ports, its pid, its token, the time it
;; started and its full URL.  Any Gmacs GUI reads that directory to render
;; the daemon switcher (the `sessions' message of API.org section 7.3, which
;; `gmacs-protocol.el' builds from `gmacs-session-list').
;;
;; Security.  The token grants full control of the daemon, so the directory
;; is kept at mode 0700 and every file at mode 0600: the same trust model as
;; the Emacs server socket directory.  Files are written under
;; `with-file-modes' into a fresh temporary file in the same directory,
;; chmod'ed to 0600, then renamed over the target, so a reader never sees a
;; half-written file and a symlink planted at the target name is replaced
;; rather than followed.  The final path is chmod'ed to 0600 again after the
;; rename, every time, as API.org section 10.11 mandates.  Files not owned
;; by the current user, symlinks and oversized files are never read.
;;
;; Liveness.  An entry is live when its pid exists, checked through /proc on
;; GNU/Linux and through `signal-process' with signal 0 elsewhere (which
;; never delivers a signal), falling back to `process-attributes' when the
;; kernel refuses the probe for permission reasons.  When the process start
;; time is available, a process that started after the entry was written is
;; a recycled pid and the entry is dead.
;;
;; Dead entries are reported, never deleted behind the user's back; only
;; `gmacs-session-prune' deletes, and only dead entries.
;;
;; This module contains no network code whatsoever: no socket, no
;; `emacsclient', no `server-eval-at'.  DESIGN.org section 11 rejects
;; cross-daemon proxying because one busy daemon would freeze them all;
;; discovery is a directory read.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gmacs-core)

;;;; Constants

(defconst gmacs--session-subdirectory "gmacs/sessions/"
  "The registry directory, relative to `user-emacs-directory'.")

(defconst gmacs--session-max-file-bytes 65536
  "Session files larger than this many bytes are ignored, never read.
A real entry is a few hundred bytes; anything this large is not ours.")

(defconst gmacs--session-temp-prefix ".gmacs-session-"
  "Prefix of the temporary files used for atomic writes.
Starts with a dot so that the registry listing never mistakes one for an
entry.")

(defconst gmacs--session-temp-max-age 600
  "Seconds after which an orphaned temporary file is removed by pruning.")

(defconst gmacs--session-start-slack 5
  "Seconds of clock tolerance when comparing a process start time.
A process that started more than this long after its entry was written
cannot be the process that wrote it.")

(defconst gmacs--session-plain-name-regexp
  "\\`[A-Za-z0-9_-][A-Za-z0-9._-]\\{0,63\\}\\'"
  "Daemon names matching this are used verbatim as file names.")

(defconst gmacs--session-token-regexp "\\`[A-Za-z0-9_-]\\{16,256\\}\\'"
  "A token must match this to be written to, or read from, the registry.
It is URL-safe by construction, so it can be put in a query string as is.")

;;;; Helpers

(defun gmacs--session-daemon-name ()
  "Return this daemon's name as a non-empty string, defaulting to \"0\"."
  (let ((name (and (boundp 'server-name) (symbol-value 'server-name))))
    (if (and (stringp name) (not (string-empty-p name)))
        (substring-no-properties name)
      "0")))

(defun gmacs--session-directory-name ()
  "Return the registry directory name without creating anything."
  (file-name-as-directory
   (expand-file-name gmacs--session-subdirectory user-emacs-directory)))

(defun gmacs--session-file-base (name)
  "Return the file base name, without extension, for daemon NAME.
A NAME made only of safe characters is used as is.  Anything else (an
absolute socket path, say) is sanitised and suffixed with a short hash of
the original, so two different names can never share a file and no name
can escape the registry directory."
  (if (and (string-match-p gmacs--session-plain-name-regexp name)
           (not (member name '("." ".."))))
      name
    (let ((clean (replace-regexp-in-string "[^A-Za-z0-9_-]+" "_" name)))
      (when (> (length clean) 40)
        (setq clean (substring clean 0 40)))
      (concat clean "-" (substring (secure-hash 'sha1 name) 0 12)))))

(defun gmacs--session-port-p (value)
  "Return non-nil when VALUE is a valid TCP port number."
  (and (integerp value) (<= 1 value 65535)))

(defun gmacs--session-pid-p (value)
  "Return non-nil when VALUE can be a process id.
Zero and negative numbers are rejected: they address process groups."
  (and (integerp value) (> value 0)))

(defun gmacs--session-token-p (value)
  "Return non-nil when VALUE is an acceptable session token string."
  (and (stringp value)
       (string-match-p gmacs--session-token-regexp value)))

(defun gmacs--session-url (http-port token)
  "Return this daemon's GUI URL for HTTP-PORT and TOKEN."
  (format "http://127.0.0.1:%d/?token=%s" http-port token))

(defun gmacs--session-bool (value)
  "Return t or `:false' for VALUE, so a session plist is wire-ready."
  (if (and value (not (eq value :false))) t :false))

(defun gmacs--session-owned-p (attributes)
  "Return non-nil when file ATTRIBUTES belong to the current user.
On systems that report no meaningful owner, everything is accepted."
  (let ((uid (file-attribute-user-id attributes)))
    (or (not (integerp uid))
        (memq system-type '(windows-nt ms-dos))
        (= uid (user-uid)))))

(defun gmacs--session-secure-directory (directory)
  "Create DIRECTORY at mode 0700 if absent, tighten it if present.
Signals `gmacs-error' when DIRECTORY exists but is not a real directory
owned by the current user, because writing a token there would hand it
to whoever controls it."
  (let ((attributes (file-attributes (directory-file-name directory)
                                     'integer)))
    (cond
     ((null attributes)
      (with-file-modes #o700
        (make-directory directory t))
      (set-file-modes directory #o700))
     ((not (eq (file-attribute-type attributes) t))
      (gmacs-error "Gmacs session registry %s is not a directory"
                   (abbreviate-file-name directory)))
     ((not (gmacs--session-owned-p attributes))
      (gmacs-error "Gmacs session registry %s is owned by another user"
                   (abbreviate-file-name directory)))
     (t
      (let ((modes (file-modes directory 'nofollow)))
        (when (or (null modes) (/= (logand modes #o7777) #o700))
          (set-file-modes directory #o700 'nofollow)))))
    directory))

;;;; Public API: paths

(defun gmacs-session-directory ()
  "Return the session registry directory, creating it if needed.
The directory is `gmacs/sessions/' under `user-emacs-directory'.  It is
created with mode 0700 when absent and chmod'ed to 0700 when it exists
with any other permissions, because session files carry tokens.  The
intermediate `gmacs/' directory is created with mode 0700 too.  Signals
`gmacs-error' when the path exists but is not a directory owned by the
current user."
  (let* ((directory (gmacs--session-directory-name))
         (parent (file-name-directory (directory-file-name directory))))
    (unless (file-exists-p parent)
      (with-file-modes #o700
        (make-directory parent t)))
    (gmacs--session-secure-directory directory)))

(defun gmacs-session-file (&optional daemon-name)
  "Return the absolute path of the session file for DAEMON-NAME.
DAEMON-NAME, a non-empty string, defaults to this daemon's
`server-name'; any other non-nil value signals `gmacs-error'.  The file is
\"<name>.json\" inside the registry directory; a name containing
characters unsafe in a file name is sanitised and disambiguated with a
hash.  Nothing is created.

API.org section 10.11 calls the argument SERVER-NAME.  It is spelled
DAEMON-NAME here because `server-name' is a special variable: an
argument of that name would rebind the daemon's own name for the
duration of the call."
  (let ((name (cond ((null daemon-name) (gmacs--session-daemon-name))
                    ((and (stringp daemon-name)
                          (not (string-empty-p daemon-name)))
                     (substring-no-properties daemon-name))
                    (t (gmacs-error "Invalid daemon name: %S" daemon-name)))))
    (expand-file-name (concat (gmacs--session-file-base name) ".json")
                      (gmacs--session-directory-name))))

;;;; Reading entries

(defun gmacs--session-read-file (file)
  "Return the decoded, validated entry stored in FILE, or nil.
Returns nil, after logging at debug level, for a file that is not a
regular file owned by the current user, is too large, does not parse or
does not have the shape `gmacs-session-register' writes.  Never signals.
The returned plist carries :daemon :httpPort :wsPort :pid :token :url and
:startedAt (an integer, or nil when the file lacks it)."
  (condition-case err
      (let ((attributes (file-attributes file 'integer)))
        (cond
         ((or (null attributes) (not (null (file-attribute-type attributes))))
          (gmacs-log 'debug "Ignoring session entry %s: not a regular file"
                     (file-name-nondirectory file))
          nil)
         ((not (gmacs--session-owned-p attributes))
          (gmacs-log 'debug "Ignoring session entry %s: owned by another user"
                     (file-name-nondirectory file))
          nil)
         ((> (file-attribute-size attributes) gmacs--session-max-file-bytes)
          (gmacs-log 'debug "Ignoring session entry %s: too large"
                     (file-name-nondirectory file))
          nil)
         (t
          (let* ((text (with-temp-buffer
                         (set-buffer-multibyte t)
                         (let ((coding-system-for-read 'utf-8-unix))
                           (insert-file-contents file nil 0
                                                 gmacs--session-max-file-bytes))
                         (buffer-string)))
                 (data (gmacs-json-decode text)))
            (gmacs--session-validate data (file-name-nondirectory file))))))
    (error
     (gmacs-log 'debug "Ignoring unreadable session entry %s: %s"
                (file-name-nondirectory file) (error-message-string err))
     nil)))

(defun gmacs--session-validate (data label)
  "Return DATA as a normalised entry plist when it is well formed, else nil.
LABEL names the source in the log.  The token is never logged."
  (let ((daemon (and (listp data) (plist-get data :daemon)))
        (http (and (listp data) (plist-get data :httpPort)))
        (ws (and (listp data) (plist-get data :wsPort)))
        (pid (and (listp data) (plist-get data :pid)))
        (token (and (listp data) (plist-get data :token)))
        (started (and (listp data) (plist-get data :startedAt))))
    (if (and (stringp daemon) (not (string-empty-p daemon))
             (gmacs--session-port-p http)
             (gmacs--session-port-p ws)
             (gmacs--session-pid-p pid)
             (gmacs--session-token-p token))
        (list :daemon daemon
              :httpPort http
              :wsPort ws
              :pid pid
              :token token
              ;; The URL is rebuilt rather than trusted, so that an edited
              ;; file can never point the switcher off loopback.
              :url (gmacs--session-url http token)
              :startedAt (and (integerp started) started))
      (gmacs-log 'debug "Ignoring malformed session entry %s" label)
      nil)))

(defun gmacs--session-entry-files ()
  "Return the candidate entry files in the registry, sorted by name.
Returns nil when the registry does not exist.  Temporary files, which
start with a dot, are excluded.  Never signals."
  (let ((directory (gmacs--session-directory-name)))
    (condition-case err
        (and (file-directory-p directory)
             (directory-files directory t "\\`[^.].*\\.json\\'"))
      (error
       (gmacs-log 'warn "Gmacs could not read the session registry: %s"
                  (error-message-string err))
       nil))))

(defun gmacs--session-entries ()
  "Return a list of (FILE . ENTRY) for every valid file in the registry."
  (let (result)
    (dolist (file (gmacs--session-entry-files))
      (let ((entry (gmacs--session-read-file file)))
        (when entry (push (cons file entry) result))))
    (nreverse result)))

;;;; Liveness

(defun gmacs--session-pid-exists-p (pid)
  "Return non-nil when a process with PID exists.  Never sends a signal."
  (cond
   ((= pid (emacs-pid)) t)
   ((and (eq system-type 'gnu/linux) (file-directory-p "/proc/self"))
    (file-exists-p (format "/proc/%d" pid)))
   ;; Signal 0 performs the existence and permission checks and delivers
   ;; nothing.  It reports failure both for "no such process" and for "not
   ;; permitted"; the latter means the process exists, which the
   ;; process-attributes fallback distinguishes where the OS allows it.
   ((eq 0 (ignore-errors (signal-process pid 0))) t)
   (t (and (ignore-errors (process-attributes pid)) t))))

(defun gmacs--session-pid-recycled-p (pid started-at)
  "Return non-nil when PID provably started after STARTED-AT.
STARTED-AT is the entry's registration time in seconds.  A process that
began after its own entry was written cannot have written it, so its pid
was recycled.  Returns nil whenever the start time is unknown."
  (and (integerp started-at)
       (/= pid (emacs-pid))
       (let* ((attributes (ignore-errors (process-attributes pid)))
              (start (alist-get 'start attributes)))
         (and start
              (> (float-time start)
                 (+ started-at gmacs--session-start-slack))))))

(defun gmacs-session-live-p (entry)
  "Return t when the daemon process recorded in ENTRY still exists.
ENTRY is a plist with at least :pid, as returned by `gmacs-session-list'
or read from a session file.  Existence is checked through /proc on
GNU/Linux and with `signal-process' and signal 0 elsewhere, which never
delivers a real signal.  When ENTRY also carries :startedAt and the
process start time is known, a pid that started after the entry was
written is treated as recycled and the entry as dead.  A dead entry is
only reported, never deleted.  Returns nil for a malformed ENTRY and
never signals."
  (condition-case nil
      (let ((pid (and (listp entry) (plist-get entry :pid))))
        (and (gmacs--session-pid-p pid)
             (gmacs--session-pid-exists-p pid)
             (not (gmacs--session-pid-recycled-p
                   pid (plist-get entry :startedAt)))
             t))
    (error nil)))

;;;; Writing

(defun gmacs--session-write (path content)
  "Atomically write the string CONTENT to PATH with mode 0600.
CONTENT goes to a fresh temporary file in the same directory, created
under `with-file-modes' 0600 and chmod'ed to 0600, which is then renamed
over PATH.  PATH is chmod'ed to 0600 once more after the rename."
  (let* ((directory (file-name-directory path))
         (temp (with-file-modes #o600
                 (make-temp-file (expand-file-name gmacs--session-temp-prefix
                                                   directory)
                                 nil ".tmp")))
         (done nil))
    (unwind-protect
        (progn
          (set-file-modes temp #o600 'nofollow)
          (with-file-modes #o600
            (let ((coding-system-for-write 'utf-8-unix))
              (with-temp-file temp
                (insert content))))
          (set-file-modes temp #o600 'nofollow)
          (rename-file temp path t)
          (setq done t))
      (unless done
        (ignore-errors (delete-file temp))))
    ;; After the write, every time: `with-temp-file' honours `umask'.
    (set-file-modes path #o600 'nofollow)
    path))

(defun gmacs-session-register (http-port ws-port token)
  "Record this daemon in the session registry and return the path written.
HTTP-PORT and WS-PORT are the listeners' OS-assigned ports and TOKEN the
current session token.  The file holds the JSON object
{\"daemon\",\"httpPort\",\"wsPort\",\"pid\",\"token\",\"startedAt\",\"url\"}
and is left at mode 0600 inside a 0700 directory.  Re-registering
replaces the previous file atomically.  Signals `gmacs-error' on invalid
arguments; the token itself never appears in the message or the log."
  (unless (gmacs--session-port-p http-port)
    (gmacs-error "Invalid HTTP port for the session registry: %S" http-port))
  (unless (gmacs--session-port-p ws-port)
    (gmacs-error "Invalid WebSocket port for the session registry: %S" ws-port))
  (unless (gmacs--session-token-p token)
    (gmacs-error "Invalid session token for the session registry"))
  (gmacs-session-directory)
  (let* ((daemon (gmacs--session-daemon-name))
         (path (gmacs-session-file daemon))
         (previous (and (file-exists-p path) (gmacs--session-read-file path)))
         (token (substring-no-properties token)))
    (when (and previous
               (/= (plist-get previous :pid) (emacs-pid))
               (gmacs-session-live-p previous))
      (gmacs-log 'warn "Replacing the session entry of daemon %S held by live pid %d"
                 daemon (plist-get previous :pid)))
    (gmacs--session-write
     path
     (gmacs-json-encode
      (list :daemon daemon
            :httpPort http-port
            :wsPort ws-port
            :pid (emacs-pid)
            :token token
            :startedAt (floor (float-time))
            :url (gmacs--session-url http-port token))))
    (gmacs-log 'info "Registered Gmacs session for daemon %S" daemon)
    path))

(defun gmacs-session-unregister (&optional daemon-name)
  "Remove a session file from the registry and return t.
With DAEMON-NAME nil or equal to this daemon's `server-name', removes
this daemon's own entry, but leaves it in place when it is held by a
different process that is still alive, so a daemon never deletes a live
peer's registration that reuses its name.  With DAEMON-NAME naming
another daemon, removes that entry unconditionally.  See
`gmacs-session-file' for why the argument is not called SERVER-NAME.
Never signals: a failure is logged and t is still returned, because this
runs from `gmacs-stop', whose every step must succeed."
  (condition-case err
      (let* ((own (or (null daemon-name)
                      (equal daemon-name (gmacs--session-daemon-name))))
             (path (gmacs-session-file daemon-name)))
        (when (or (file-exists-p path) (file-symlink-p path))
          (let ((entry (and own (gmacs--session-read-file path))))
            (if (and entry
                     (/= (plist-get entry :pid) (emacs-pid))
                     (gmacs-session-live-p entry))
                (gmacs-log 'info "Leaving session entry %s: it belongs to live pid %d"
                           (file-name-nondirectory path) (plist-get entry :pid))
              (delete-file path)))))
    (error
     (gmacs-log 'warn "Gmacs could not remove its session entry: %s"
                (error-message-string err))))
  t)

;;;; Listing and pruning

(defun gmacs-session-list ()
  "Return every registered Gmacs session, sorted by :daemon.
Each element is the plist
  (:daemon S :httpPort N :wsPort N :pid N :token S :url S
   :live BOOL :self BOOL)
where BOOL is t or `:false', so the plist can go on the wire as is.
:self is t for this daemon's own entry.  Dead entries are included with
:live `:false'; nothing is deleted.  Malformed files, files not owned by
the current user and symlinks are skipped.  The registry directory is not
created.  Never signals."
  (condition-case err
      (let ((self-pid (emacs-pid))
            (result nil))
        (dolist (cell (gmacs--session-entries))
          (let ((entry (cdr cell)))
            (push (list :daemon (plist-get entry :daemon)
                        :httpPort (plist-get entry :httpPort)
                        :wsPort (plist-get entry :wsPort)
                        :pid (plist-get entry :pid)
                        :token (plist-get entry :token)
                        :url (plist-get entry :url)
                        :live (gmacs--session-bool (gmacs-session-live-p entry))
                        :self (gmacs--session-bool
                               (= (plist-get entry :pid) self-pid)))
                  result)))
        (sort (nreverse result)
              (lambda (a b)
                (let ((da (plist-get a :daemon))
                      (db (plist-get b :daemon)))
                  (if (string= da db)
                      (< (plist-get a :pid) (plist-get b :pid))
                    (string< da db))))))
    (error
     (gmacs-log 'warn "Gmacs could not list sessions: %s"
                (error-message-string err))
     nil)))

(defun gmacs--session-prune-temp-files ()
  "Delete temporary files left behind by an interrupted write.
Only files older than `gmacs--session-temp-max-age' seconds are removed,
so a write in progress in another daemon is never disturbed."
  (let ((directory (gmacs--session-directory-name))
        (now (float-time)))
    (when (file-directory-p directory)
      (dolist (file (directory-files directory t
                                     (concat "\\`"
                                             (regexp-quote
                                              gmacs--session-temp-prefix))))
        (ignore-errors
          (let ((attributes (file-attributes file 'integer)))
            (when (and attributes
                       (null (file-attribute-type attributes))
                       (gmacs--session-owned-p attributes)
                       (> (- now (float-time
                                  (file-attribute-modification-time attributes)))
                          gmacs--session-temp-max-age))
              (delete-file file))))))))

(defun gmacs-session-prune ()
  "Delete the registry entries of daemons that are no longer running.
Returns the number of entries removed.  Only well-formed entries whose
process is dead are deleted; a file that cannot be parsed is left alone,
since it may belong to a live daemon running another Gmacs version.
This daemon's own entry is never removed.  Never signals.  When called
interactively, reports the count in the echo area."
  (interactive)
  (let ((count 0))
    (condition-case err
        (progn
          (dolist (cell (gmacs--session-entries))
            (let ((file (car cell))
                  (entry (cdr cell)))
              (unless (or (= (plist-get entry :pid) (emacs-pid))
                          (gmacs-session-live-p entry))
                (condition-case err
                    (progn
                      (delete-file file)
                      (setq count (1+ count))
                      (gmacs-log 'info "Pruned stale session entry for daemon %S"
                                 (plist-get entry :daemon)))
                  (error
                   (gmacs-log 'warn "Gmacs could not prune %s: %s"
                              (file-name-nondirectory file)
                              (error-message-string err)))))))
          (gmacs--session-prune-temp-files))
      (error
       (gmacs-log 'warn "Gmacs could not prune the session registry: %s"
                  (error-message-string err))))
    (when (called-interactively-p 'interactive)
      (message "Gmacs: removed %d stale session %s"
               count (if (= count 1) "entry" "entries")))
    count))

(provide 'gmacs-session)

;;; gmacs-session.el ends here
