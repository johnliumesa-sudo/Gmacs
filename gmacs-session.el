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
;; never delivers a signal), falling back to `process-attributes' and then
;; `list-system-processes' when the kernel refuses the probe for permission
;; reasons (EPERM: the process exists but belongs to someone else).  Every probe runs with
;; `default-directory' bound to the local root, because `signal-process'
;; and `process-attributes' otherwise follow a remote (TRAMP)
;; `default-directory' to another host.
;;
;; Recycled pids.  Beyond API.org section 10.11's "the pid exists", an
;; entry written by this version carries "procStart", the writer's own
;; process start identity: the raw start tick count from /proc/PID/stat on
;; GNU/Linux (immune to wall-clock steps) or the kernel-recorded start time
;; elsewhere.  When the pid's current identity, read from the same source,
;; differs, the pid was recycled and the entry is dead.  The wall-clock
;; "startedAt" is never compared with a peer's process start, because a
;; clock step would turn live peers dead.  Entries without "procStart"
;; (older writers, other implementations) get the plain pid check.  An
;; entry carrying this daemon's own pid is only ours when it is the
;; registration this process wrote (path, name and startedAt match); any
;; other such entry whose startedAt predates this process's start
;; (`before-init-time', a stored reading, so equally immune to later
;; steps) was left by a dead daemon whose pid we inherited.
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
  "Seconds of tolerance when comparing an entry's startedAt with our start.
An entry carrying this daemon's pid whose startedAt is more than this
long before this process started was written by an earlier process.")

(defconst gmacs--session-time-start-tolerance 2.0
  "Seconds by which two kernel-recorded start times of one process may differ.
Used only for the \"time:\" kind of process start identity, which the
kernel stores once at fork time; the tolerance absorbs rounding.")

(defconst gmacs--session-proc-start-regexp
  "\\`\\(ticks\\|time\\):\\([0-9]\\{1,20\\}\\(?:\\.[0-9]\\{1,9\\}\\)?\\)\\'"
  "A valid \"procStart\" value: KIND:NUMBER.")

(defvar gmacs--session-registrations nil
  "The registrations this process wrote, one per registry directory.
An alist of (DIRECTORY . (:path P :daemon S :startedAt N)), DIRECTORY
being an expanded registry directory name.  Set by
`gmacs-session-register', cleared by `gmacs-session-unregister'.  It is
what makes an entry \"self\": matching the pid alone would also claim an
entry left by a dead daemon whose pid this process inherited.  Keying by
directory keeps a registry under a rebound `user-emacs-directory' (a
test, say) from touching the daemon's real registration.")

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

(defun gmacs--session-record (&optional directory)
  "Return this process's registration plist in DIRECTORY, or nil.
DIRECTORY defaults to the current registry directory."
  (cdr (assoc (or directory (gmacs--session-directory-name))
              gmacs--session-registrations)))

(defun gmacs--session-set-record (directory record)
  "Store RECORD as this process's registration in DIRECTORY.
A nil RECORD forgets the registration."
  (setq gmacs--session-registrations
        (cl-remove directory gmacs--session-registrations
                   :key #'car :test #'string=))
  (when record
    (push (cons directory record) gmacs--session-registrations)))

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
The returned plist carries :daemon :httpPort :wsPort :pid :token :url,
:startedAt (an integer, or nil when the file lacks it) and :procStart (a
process start identity string, or nil)."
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
        (started (and (listp data) (plist-get data :startedAt)))
        (proc-start (and (listp data) (plist-get data :procStart))))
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
              :startedAt (and (integerp started) started)
              :procStart (and (stringp proc-start)
                              (string-match-p gmacs--session-proc-start-regexp
                                              proc-start)
                              proc-start))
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

(defmacro gmacs--session-locally (&rest body)
  "Run BODY with `default-directory' bound to the local root directory.
`signal-process', `process-attributes' and file primitives follow a
remote `default-directory' through its file name handler, which would
probe the pid on another host, over the network, on the single thread.
The root \"/\" has no handler, so every probe in BODY stays local."
  (declare (indent 0) (debug t))
  `(let ((default-directory "/"))
     ,@body))

(defun gmacs--session-pid-exists-p (pid)
  "Return non-nil when a process with PID exists on this machine.
Never sends a signal and never consults a remote host."
  (gmacs--session-locally
    (cond
     ((= pid (emacs-pid)) t)
     ((and (eq system-type 'gnu/linux) (file-directory-p "/proc/self"))
      (file-exists-p (format "/proc/%d" pid)))
     ;; Signal 0 performs the existence and permission checks and delivers
     ;; nothing.  It reports failure both for "no such process" (ESRCH) and
     ;; for "not permitted" (EPERM), and Emacs does not say which.  EPERM
     ;; means the process exists, so a failed probe is never taken as
     ;; death on its own: the process table is consulted next, first for
     ;; this one pid and then, where the OS hides another user's process
     ;; attributes, as a whole.
     ((eq 0 (ignore-errors (signal-process pid 0))) t)
     ((ignore-errors (process-attributes pid)) t)
     (t (and (memql pid (ignore-errors (list-system-processes))) t)))))

(defun gmacs--session-linux-start-ticks (pid)
  "Return PID's start time in clock ticks since boot, as a digit string.
Read from field 22 of /proc/PID/stat, which the kernel never rewrites, so
it is immune to wall-clock steps.  Returns nil when unavailable."
  (ignore-errors
    (gmacs--session-locally
      (with-temp-buffer
        ;; A procfs file reports size 0, so it is read whole, to EOF; it is
        ;; a single short line.
        (insert-file-contents-literally (format "/proc/%d/stat" pid))
        ;; Field 2, the command name, is parenthesised and may itself hold
        ;; spaces and parentheses, so fields are counted from the last ")".
        (goto-char (point-max))
        (when (search-backward ")" nil t)
          (let* ((fields (split-string
                          (buffer-substring-no-properties (1+ (point))
                                                          (point-max))
                          "[ \n]+" t))
                 ;; FIELDS starts at field 3, so field 22 is element 19.
                 (ticks (nth 19 fields)))
            (and ticks (string-match-p "\\`[0-9]\\{1,20\\}\\'" ticks)
                 ticks)))))))

(defun gmacs--session-process-start (pid)
  "Return the start identity of local process PID as a string, or nil.
On GNU/Linux it is \"ticks:N\", the raw start tick count of
`gmacs--session-linux-start-ticks'.  Elsewhere it is \"time:SECONDS\",
the start time the kernel recorded when the process was created, as
reported by `process-attributes'.  GNU/Linux never uses the second form,
because there Emacs derives `start' from the current wall clock, which
moves with every clock step."
  (if (eq system-type 'gnu/linux)
      (let ((ticks (gmacs--session-linux-start-ticks pid)))
        (and ticks (concat "ticks:" ticks)))
    (ignore-errors
      (gmacs--session-locally
        (let ((start (alist-get 'start (process-attributes pid))))
          (and start
               (let ((seconds (float-time start)))
                 (and (> seconds 0)
                      (format "time:%.3f" seconds)))))))))

(defun gmacs--session-parse-proc-start (value)
  "Return (KIND . NUMBER) for the procStart string VALUE, or nil.
KIND is the symbol `ticks' or `time'.  Tick counts stay strings, so a
large count is compared exactly."
  (and (stringp value)
       (string-match gmacs--session-proc-start-regexp value)
       (let ((kind (intern (match-string 1 value)))
             (number (match-string 2 value)))
         (cons kind (if (eq kind 'time) (string-to-number number) number)))))

(defun gmacs--session-proc-start-differs-p (recorded current)
  "Return non-nil when start identities RECORDED and CURRENT differ.
Both are procStart strings.  Returns nil when either is missing or the
two are of different kinds, since nothing can then be concluded."
  (let ((a (gmacs--session-parse-proc-start recorded))
        (b (gmacs--session-parse-proc-start current)))
    (and a b (eq (car a) (car b))
         (if (eq (car a) 'time)
             (> (abs (- (cdr a) (cdr b)))
                gmacs--session-time-start-tolerance)
           (not (string= (cdr a) (cdr b)))))))

(defun gmacs--session-own-start-time ()
  "Return this process's start time in seconds, or nil.
This is `before-init-time', the wall-clock reading Emacs stored when it
started.  Being a stored value, it does not move with later clock steps."
  (and (boundp 'before-init-time)
       before-init-time
       (ignore-errors (float-time before-init-time))))

(defun gmacs--session-pid-recycled-p (pid entry)
  "Return non-nil when PID provably is not the process that wrote ENTRY.
When ENTRY carries :procStart, it is compared with PID's current start
identity from the same source.  For this daemon's own pid, an ENTRY
whose :startedAt is more than `gmacs--session-start-slack' seconds
before this process started was written by an earlier process.  Returns
nil whenever nothing can be proved."
  (let ((recorded (plist-get entry :procStart))
        (started (plist-get entry :startedAt)))
    (or (and recorded
             (gmacs--session-proc-start-differs-p
              recorded (gmacs--session-process-start pid)))
        (and (= pid (emacs-pid))
             (integerp started)
             (let ((own (gmacs--session-own-start-time)))
               (and own
                    (< (+ started gmacs--session-start-slack) own)))))))

(defun gmacs--session-own-entry-p (entry &optional file)
  "Return non-nil when ENTRY, read from FILE, is this process's registration.
The pid must be this daemon's, and the entry must be the one
`gmacs-session-register' last wrote: same daemon name, same startedAt
and, when FILE is given, same path.  Before any registration, an entry
counts as ours when it carries our pid and the current daemon name and
sits at that name's path.  Matching the pid alone would also claim the
entry of a dead daemon whose pid this process inherited."
  (and (listp entry)
       (eql (plist-get entry :pid) (emacs-pid))
       (let ((record (gmacs--session-record
                      (if file
                          (file-name-directory (expand-file-name file))
                        (gmacs--session-directory-name))))
             (daemon (plist-get entry :daemon)))
         (if record
             (and (equal daemon (plist-get record :daemon))
                  (eql (plist-get entry :startedAt)
                       (plist-get record :startedAt))
                  (or (null file)
                      (string= (expand-file-name file)
                               (plist-get record :path))))
           (and (equal daemon (gmacs--session-daemon-name))
                (not (gmacs--session-pid-recycled-p (emacs-pid) entry))
                (or (null file)
                    (string= (expand-file-name file)
                             (gmacs-session-file daemon))))))))

(defun gmacs-session-live-p (entry)
  "Return t when the daemon process recorded in ENTRY still exists.
ENTRY is a plist with at least :pid, as returned by `gmacs-session-list'
or read from a session file.  Existence is checked through /proc on
GNU/Linux and with `signal-process' and signal 0 elsewhere, which never
delivers a real signal; every probe is local even when
`default-directory' is remote.  When ENTRY carries :procStart (written
by `gmacs-session-register') and the pid's current start identity
differs, the pid was recycled and the entry is dead.  An entry with this
daemon's own pid whose :startedAt predates this process is dead too.
A dead entry is only reported, never deleted.  Returns nil for a
malformed ENTRY and never signals."
  (condition-case nil
      (let ((pid (and (listp entry) (plist-get entry :pid))))
        (and (gmacs--session-pid-p pid)
             (gmacs--session-pid-exists-p pid)
             (not (gmacs--session-pid-recycled-p pid entry))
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
         (token (substring-no-properties token))
         (started (floor (float-time)))
         (proc-start (gmacs--session-process-start (emacs-pid)))
         (directory (gmacs--session-directory-name))
         (old-record (gmacs--session-record directory)))
    (when (and previous
               (/= (plist-get previous :pid) (emacs-pid))
               (gmacs-session-live-p previous))
      (gmacs-log 'warn "Replacing the session entry of daemon %S held by live pid %d"
                 daemon (plist-get previous :pid)))
    (gmacs--session-write
     path
     (gmacs-json-encode
      (append (list :daemon daemon
                    :httpPort http-port
                    :wsPort ws-port
                    :pid (emacs-pid)
                    :token token
                    :startedAt started
                    :url (gmacs--session-url http-port token))
              (and proc-start (list :procStart proc-start)))))
    (gmacs--session-set-record
     directory (list :path path :daemon daemon :startedAt started))
    ;; Re-registering under a new `server-name' must not leave the old
    ;; registration behind, advertising this process at stale ports.
    (when (and old-record
               (not (string= (plist-get old-record :path) path)))
      (gmacs--session-delete-own-file old-record))
    (gmacs-log 'info "Registered Gmacs session for daemon %S" daemon)
    path))

(defun gmacs--session-delete-own-file (record)
  "Delete the file of RECORD, a former entry of `gmacs--session-registrations'.
The file is deleted only when it still holds that registration: this
pid, the recorded daemon name and the recorded startedAt.  Anything else
at that path now belongs to someone else and is left alone.  Never
signals."
  (condition-case err
      (let* ((path (plist-get record :path))
             (entry (and (stringp path)
                         (file-exists-p path)
                         (gmacs--session-read-file path))))
        (when (and entry
                   (eql (plist-get entry :pid) (emacs-pid))
                   (equal (plist-get entry :daemon) (plist-get record :daemon))
                   (eql (plist-get entry :startedAt)
                        (plist-get record :startedAt)))
          (delete-file path)))
    (error
     (gmacs-log 'warn "Gmacs could not remove a former session entry: %s"
                (error-message-string err)))))

(defun gmacs-session-unregister (&optional daemon-name)
  "Remove a session file from the registry and return t.
With DAEMON-NAME nil or equal to this daemon's `server-name' (or to the
name it last registered under), removes this daemon's own entry: the
file `gmacs-session-register' last wrote, even if `server-name' has
changed since, and the file of the current name.  Either is left in
place when it is held by a different process that is still alive, so a
daemon never deletes a live peer's registration that reuses its name.
With DAEMON-NAME naming another daemon, removes that entry
unconditionally.  See `gmacs-session-file' for why the argument is not
called SERVER-NAME.  Never signals: a failure is logged and t is still
returned, because this runs from `gmacs-stop', whose every step must
succeed."
  (condition-case err
      (let* ((directory (gmacs--session-directory-name))
             (record (gmacs--session-record directory))
             (own (or (null daemon-name)
                      (equal daemon-name (gmacs--session-daemon-name))
                      (and record
                           (equal daemon-name (plist-get record :daemon)))))
             (path (gmacs-session-file daemon-name)))
        (when own
          (gmacs--session-set-record directory nil)
          (when record
            (gmacs--session-delete-own-file record)))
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
:self is t only for the registration this process wrote, not for every
entry that happens to carry its pid.  Dead entries are included with
:live `:false'; nothing is deleted.  Malformed files, files not owned by
the current user and symlinks are skipped.  The registry directory is not
created.  Never signals."
  (condition-case err
      (let ((result nil))
        (dolist (cell (gmacs--session-entries))
          (let* ((entry (cdr cell))
                 (own (gmacs--session-own-entry-p entry (car cell))))
            (push (list :daemon (plist-get entry :daemon)
                        :httpPort (plist-get entry :httpPort)
                        :wsPort (plist-get entry :wsPort)
                        :pid (plist-get entry :pid)
                        :token (plist-get entry :token)
                        :url (plist-get entry :url)
                        :live (gmacs--session-bool
                               (or own (gmacs-session-live-p entry)))
                        :self (gmacs--session-bool own))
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
This daemon's own registration is never removed, but an entry that
merely carries this daemon's pid, left by a dead daemon whose pid was
reused, is pruned like any other dead entry.  Never signals.  When called
interactively, reports the count in the echo area."
  (interactive)
  (let ((count 0))
    (condition-case err
        (progn
          (dolist (cell (gmacs--session-entries))
            (let ((file (car cell))
                  (entry (cdr cell)))
              (unless (or (gmacs--session-own-entry-p entry file)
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
