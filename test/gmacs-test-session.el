;;; gmacs-test-session.el --- Tests for the Gmacs session registry  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; ERT tests for gmacs-session.el, API.org 10.11, and the TESTING.org 7
;; row for feat/daemons: "Registry file mode 0600, directory 0700; stale
;; entry detection; no proxying".
;;
;; Every test runs with `user-emacs-directory' let-bound to a fresh
;; temporary directory, so `gmacs-session-directory' resolves to
;; <tmp>/gmacs/sessions/ and nothing is ever written under the real
;; ~/.emacs.d/gmacs.  `server-name' is let-bound to a test name wherever
;; the test does not need the daemon's own name, and the temporary tree
;; is deleted in `unwind-protect'.
;;
;; Liveness is exercised with real processes: a short-lived "true" whose
;; pid is dead once it has been reaped, and a "sleep" that is alive for
;; the duration of the test and killed in `unwind-protect'.
;;
;; The no-proxying guarantee is checked twice: statically, by reading
;; gmacs-session.el with the Lisp reader and looking for any network or
;; subprocess primitive, and dynamically, by trapping those primitives
;; while the registry is listed, probed and pruned.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'json)
(require 'gmacs-test-helper)

(defvar server-name)
(defvar browse-url-browser-function)
(defvar browse-url-secondary-browser-function)
(defvar gmacs-debug)
(defvar gmacs-custom-file)
(defvar gmacs-log-buffer-name)

;;;; Local helpers

(defconst gmacs-test-session--self-name "gmacs-test-session-self"
  "The `server-name' the unit tests pretend this daemon has.")

(defun gmacs-test-session--mode (file)
  "Return the permission bits of FILE, or nil when it does not exist."
  (let ((modes (file-modes file)))
    (and modes (logand modes #o777))))

(defun gmacs-test-session--truthy (value)
  "Return non-nil when VALUE is true in either elisp or JSON spelling.
API.org 10.11 types :live and :self as BOOL; nil and :false are false."
  (and value (not (eq value :false))))

(defun gmacs-test-session--read-json (file)
  "Parse the JSON object in FILE into a keyword plist, independently.
The native parser is used rather than the package's decoder, so the test
checks what is really on disk."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (json-parse-string (buffer-string)
                       :object-type 'plist
                       :null-object :null
                       :false-object :false)))

(defun gmacs-test-session--random-token ()
  "Return a fresh 64-character lowercase hex string."
  (secure-hash 'sha256 (format "%s-%s-%s" (random most-positive-fixnum)
                               (float-time) (emacs-pid))))

(defun gmacs-test-session--call-with-home (fn)
  "Call FN with the session registry confined to a temporary directory.
`user-emacs-directory' is bound to a fresh temporary directory and
`server-name' to `gmacs-test-session--self-name'.  FN is called with the
expected session directory, which this function does NOT create.  The
whole tree is deleted afterwards, whatever happens."
  (let* ((home (file-name-as-directory
                (make-temp-file "gmacs-test-session-" t)))
         (user-emacs-directory home)
         (server-name gmacs-test-session--self-name)
         (gmacs-debug t)
         (browse-url-browser-function #'ignore))
    (unwind-protect
        (funcall fn (expand-file-name "gmacs/sessions/" home))
      (ignore-errors
        (dolist (dir (list (expand-file-name "gmacs/sessions/" home)
                           (expand-file-name "gmacs/" home)))
          (when (file-directory-p dir) (set-file-modes dir #o700))))
      (delete-directory home t))))

(defmacro gmacs-test-session--with-home (dir-var &rest body)
  "Run BODY with DIR-VAR bound to the expected temporary session directory.
See `gmacs-test-session--call-with-home'."
  (declare (indent 1) (debug (symbolp body)))
  `(gmacs-test-session--call-with-home (lambda (,dir-var) ,@body)))

(defun gmacs-test-session--call-with-umask-0 (fn)
  "Call FN with the umask at 000, so new files are 0666 and dirs 0777.
This is what proves the package chmods explicitly: `with-temp-file'
honours the umask (API.org 10.11).  The previous umask is restored."
  (let ((saved (default-file-modes)))
    (unwind-protect
        (progn (set-default-file-modes #o777)
               (funcall fn))
      (set-default-file-modes saved))))

(defun gmacs-test-session--dead-pid ()
  "Return the pid of a process that has exited and been reaped."
  (let ((process (make-process :name "gmacs-test-session-true"
                               :command '("true")
                               :noquery t
                               :connection-type 'pipe
                               :buffer nil))
        (tries 0))
    (unwind-protect
        (progn
          (while (and (process-live-p process) (< tries 200))
            (accept-process-output process 0.05)
            (setq tries (1+ tries)))
          (should-not (process-live-p process))
          (process-id process))
      (delete-process process))))

(defun gmacs-test-session--call-with-live-process (fn)
  "Call FN with a running \"sleep\" process, killed afterwards."
  (let ((process (make-process :name "gmacs-test-session-sleep"
                               :command '("sleep" "60")
                               :noquery t
                               :connection-type 'pipe
                               :buffer nil)))
    (unwind-protect
        (funcall fn process)
      (when (process-live-p process)
        (delete-process process)))))

(defmacro gmacs-test-session--with-live-process (var &rest body)
  "Run BODY with VAR bound to a running \"sleep\" process."
  (declare (indent 1) (debug (symbolp body)))
  `(gmacs-test-session--call-with-live-process (lambda (,var) ,@body)))

(defun gmacs-test-session--write-peer (dir daemon pid &optional token)
  "Write a registry entry for a peer DAEMON with PID into DIR.
The entry follows API.org 10.11's JSON shape and is chmod'ed 0600 the way
a well-behaved peer would leave it.  TOKEN defaults to a random one.
Returns the file written."
  (make-directory dir t)
  (set-file-modes dir #o700)
  (let* ((token (or token (gmacs-test-session--random-token)))
         (file (expand-file-name (concat daemon ".json") dir)))
    (with-temp-file file
      (insert (json-serialize
               (list :daemon daemon :httpPort 50001 :wsPort 50002
                     :pid pid :token token
                     :startedAt (truncate (float-time))
                     :url (format "http://127.0.0.1:50001/?token=%s"
                                  token)))))
    (set-file-modes file #o600)
    file))

(defun gmacs-test-session--call-with-reversed-listing (fn)
  "Call FN while `directory-files' returns its usual result reversed.
`directory-files' sorts by name, and a registry file is named after its
daemon, so an implementation that forgot to sort would still come back
in order.  Reversing the listing makes the order `gmacs-session-list'
returns the package's own doing (API.org 10.11: \"sorted by :daemon\")."
  (let ((original (symbol-function 'directory-files)))
    (cl-letf (((symbol-function 'directory-files)
               (lambda (&rest args) (reverse (apply original args)))))
      (funcall fn))))

(defun gmacs-test-session--entry (entries daemon)
  "Return the entry in ENTRIES whose :daemon is DAEMON."
  (seq-find (lambda (entry) (equal (plist-get entry :daemon) daemon))
            entries))

(defun gmacs-test-session--log-text ()
  "Return the text of every buffer a log line could reach."
  (mapconcat (lambda (name)
               (let ((buffer (and name (get-buffer name))))
                 (if buffer
                     (with-current-buffer buffer
                       (buffer-substring-no-properties (point-min)
                                                       (point-max)))
                   "")))
             (list (if (boundp 'gmacs-log-buffer-name)
                       gmacs-log-buffer-name
                     " *gmacs-log*")
                   " *gmacs-log*" "*Messages*" "*Warnings*")
             "\n"))

;;;; Static scan for proxying

(defconst gmacs-test-session--forbidden-symbols
  '(;; network
    make-network-process open-network-stream open-protocol-stream
    network-stream-open-plain network-stream-open-tls
    open-gnutls-stream make-serial-process
    url-retrieve url-retrieve-synchronously url-http url-copy-file
    url-insert-file-contents
    websocket-open websocket-server
    ;; cross-daemon evaluation, or a connection to a peer's server socket
    server-eval-at server-send-string server-running-p
    ;; subprocesses, any of which could be an emacsclient invocation
    call-process call-process-region call-process-shell-command
    process-file process-lines make-process start-process
    start-file-process start-process-shell-command
    shell-command shell-command-to-string async-shell-command)
  "Symbols that gmacs-session.el may not mention anywhere in its code.
API.org 10.11: the module contains no network call, no emacsclient
invocation and no `server-eval-at'.  Liveness needs only `signal-process'
or a /proc lookup, so no subprocess primitive has a legitimate use.")

(defun gmacs-test-session--emacsclient-string-p (value)
  "Return non-nil when VALUE is a string naming the emacsclient program.
Only a whole-string program name counts, so a docstring that merely
mentions emacsclient is not flagged."
  (and (stringp value)
       (string-match-p "\\(?:\\`\\|/\\)emacsclient\\(?:\\.exe\\)?\\'" value)))

(defun gmacs-test-session--proxy-hits (forms)
  "Return every forbidden symbol or emacsclient string in FORMS.
FORMS is a list of forms as read by the Lisp reader, so comments are
already gone.  The result is a list without duplicates."
  (let ((hits nil)
        (seen (make-hash-table :test #'eq)))
    (cl-labels
        ((walk (form)
           (cond
            ((symbolp form)
             (when (memq form gmacs-test-session--forbidden-symbols)
               (cl-pushnew form hits)))
            ((stringp form)
             (when (gmacs-test-session--emacsclient-string-p form)
               (cl-pushnew form hits :test #'equal)))
            ((gethash form seen) nil)
            ((consp form)
             (puthash form t seen)
             (walk (car form))
             (walk (cdr form)))
            ((and (vectorp form) (not (stringp form)))
             (puthash form t seen)
             (mapc #'walk form)))))
      (mapc #'walk forms))
    (nreverse hits)))

(defun gmacs-test-session--read-source (file)
  "Return every top-level form of the elisp FILE, read with the reader."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (goto-char (point-min))
    (let ((forms nil))
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

;;;; The directory

(ert-deftest gmacs-test-session-directory-created-0700 ()
  "The registry directory lives under `user-emacs-directory' and is 0700.
It is created with mode 0700 even when the umask would allow 0777, which
is what API.org 10.11 and DESIGN.org 11's trust model require."
  (gmacs-test-session--with-home dir
    (should-not (file-exists-p dir))
    (let ((result (gmacs-test-session--call-with-umask-0
                   (lambda () (gmacs-test-call 'gmacs-session-directory)))))
      (should (equal (file-name-as-directory (expand-file-name result))
                     dir))
      (should (file-directory-p dir))
      (should (eql #o700 (gmacs-test-session--mode dir))))))

(ert-deftest gmacs-test-session-directory-tightens-loose-mode ()
  "A pre-existing registry directory with loose modes is chmod'ed to 0700.
API.org 10.11: \"chmod'ed to #o700 if it exists with looser permissions\".
Entries already in it survive: tightening is not recreating."
  (gmacs-test-session--with-home dir
    (dolist (loose '(#o755 #o777 #o750))
      (make-directory dir t)
      (let ((peer (gmacs-test-session--write-peer dir "peer" (emacs-pid))))
        (set-file-modes dir loose)
        (should (eql loose (gmacs-test-session--mode dir)))
        (gmacs-test-call 'gmacs-session-directory)
        (should (eql #o700 (gmacs-test-session--mode dir)))
        (should (file-exists-p peer))))))

(ert-deftest gmacs-test-session-register-tightens-loose-directory ()
  "Registering into a loose pre-existing directory leaves it 0700.
The directory is the one place a peer's token is protected, so the
register path must not bypass the tightening."
  (gmacs-test-session--with-home dir
    (make-directory dir t)
    (set-file-modes dir #o777)
    (gmacs-test-call 'gmacs-session-register 41001 41002
                     (gmacs-test-session--random-token))
    (should (eql #o700 (gmacs-test-session--mode dir)))))

;;;; Files

(ert-deftest gmacs-test-session-file-names ()
  "`gmacs-session-file' is <directory>/<server-name>.json, absolute.
With no argument it follows `server-name' at call time."
  (gmacs-test-session--with-home dir
    (let ((explicit (gmacs-test-call 'gmacs-session-file "3"))
          (default (gmacs-test-call 'gmacs-session-file)))
      (should (file-name-absolute-p explicit))
      (should (equal (expand-file-name explicit)
                     (expand-file-name "3.json" dir)))
      (should (equal (expand-file-name default)
                     (expand-file-name
                      (concat gmacs-test-session--self-name ".json") dir)))
      (let ((server-name "other-daemon"))
        (should (equal (expand-file-name
                        (gmacs-test-call 'gmacs-session-file))
                       (expand-file-name "other-daemon.json" dir)))))))

(ert-deftest gmacs-test-session-register-writes-entry ()
  "Registering writes this daemon's name, ports, pid, token, time and URL.
API.org 10.11 and DESIGN.org 11: the file is <server-name>.json and holds
{daemon, httpPort, wsPort, pid, token, startedAt, url}; the URL is the
one of API.org 6.5 for that port and token."
  (gmacs-test-session--with-home dir
    (let* ((token (gmacs-test-session--random-token))
           (before (float-time))
           (path (gmacs-test-call 'gmacs-session-register 41001 41002 token))
           (expected (expand-file-name
                      (concat gmacs-test-session--self-name ".json") dir)))
      (should (stringp path))
      (should (equal (expand-file-name path) expected))
      (should (equal (expand-file-name
                      (gmacs-test-call 'gmacs-session-file))
                     expected))
      (should (file-regular-p expected))
      (let ((entry (gmacs-test-session--read-json expected)))
        (should (equal (plist-get entry :daemon)
                       gmacs-test-session--self-name))
        (should (eql (plist-get entry :httpPort) 41001))
        (should (eql (plist-get entry :wsPort) 41002))
        (should (eql (plist-get entry :pid) (emacs-pid)))
        (should (equal (plist-get entry :token) token))
        (should (equal (plist-get entry :url)
                       (format "http://127.0.0.1:41001/?token=%s" token)))
        (let ((started (plist-get entry :startedAt)))
          (should (numberp started))
          ;; Seconds since the epoch, as every timestamp in API.org is.
          (should (<= (- before 5) started (+ (float-time) 5))))))))

(ert-deftest gmacs-test-session-register-modes-despite-umask ()
  "The entry is 0600 and the directory 0700 even with a umask of 000.
API.org 10.11: the chmod follows the write every time because
`with-temp-file' honours the umask.  A re-register over an existing
world-readable entry also ends at 0600 and replaces its contents."
  (gmacs-test-session--with-home dir
    (gmacs-test-session--call-with-umask-0
     (lambda ()
       (let* ((token (gmacs-test-session--random-token))
              (path (gmacs-test-call 'gmacs-session-register
                                     41001 41002 token)))
         (should (eql #o600 (gmacs-test-session--mode path)))
         (should (eql #o700 (gmacs-test-session--mode dir)))
         ;; Loosen it the way a careless copy would, then register again.
         (set-file-modes path #o644)
         (let* ((token2 (gmacs-test-session--random-token))
                (path2 (gmacs-test-call 'gmacs-session-register
                                        42001 42002 token2))
                (entry (gmacs-test-session--read-json path2)))
           (should (equal (expand-file-name path2) (expand-file-name path)))
           (should (eql #o600 (gmacs-test-session--mode path2)))
           (should (eql (plist-get entry :httpPort) 42001))
           (should (equal (plist-get entry :token) token2))))))))

(ert-deftest gmacs-test-session-unregister-removes-only-own-entry ()
  "Unregistering deletes this daemon's file, returns t, and is idempotent.
A peer's entry in the same directory is untouched, and an explicit
SERVER-NAME removes exactly that entry."
  (gmacs-test-session--with-home dir
    (let* ((path (gmacs-test-call 'gmacs-session-register 41001 41002
                                  (gmacs-test-session--random-token)))
           (peer (gmacs-test-session--write-peer dir "peer" (emacs-pid))))
      (should (file-exists-p path))
      (should (eq t (gmacs-test-call 'gmacs-session-unregister)))
      (should-not (file-exists-p path))
      (should (file-exists-p peer))
      ;; Safe when there is nothing to remove.
      (should (eq t (gmacs-test-call 'gmacs-session-unregister)))
      (should (eq t (gmacs-test-call 'gmacs-session-unregister "peer")))
      (should-not (file-exists-p peer))
      (should (null (directory-files dir nil "\\.json\\'"))))))

;;;; Listing, liveness and stale entries

(ert-deftest gmacs-test-session-list-shape-and-order ()
  "`gmacs-session-list' reports every entry, sorted, with :live and :self.
Self is this daemon and alive; a peer with a running pid is alive and not
self; a peer whose pid is dead is reported as not live (API.org 10.11)."
  (gmacs-test-session--with-home dir
    (gmacs-test-session--with-live-process sleeper
      (let* ((token (gmacs-test-session--random-token))
             (dead (gmacs-test-session--dead-pid)))
        (gmacs-test-call 'gmacs-session-register 41001 41002 token)
        (gmacs-test-session--write-peer dir "zeta" (process-id sleeper))
        (gmacs-test-session--write-peer dir "alpha" dead)
        (let* ((entries (gmacs-test-session--call-with-reversed-listing
                         (lambda () (gmacs-test-call 'gmacs-session-list))))
               (names (mapcar (lambda (e) (plist-get e :daemon)) entries))
               (self (gmacs-test-session--entry
                      entries gmacs-test-session--self-name))
               (zeta (gmacs-test-session--entry entries "zeta"))
               (alpha (gmacs-test-session--entry entries "alpha")))
          (should (equal names (list "alpha" gmacs-test-session--self-name
                                     "zeta")))
          ;; This daemon.
          (should (eql (plist-get self :httpPort) 41001))
          (should (eql (plist-get self :wsPort) 41002))
          (should (eql (plist-get self :pid) (emacs-pid)))
          (should (equal (plist-get self :token) token))
          (should (equal (plist-get self :url)
                         (format "http://127.0.0.1:41001/?token=%s" token)))
          (should (gmacs-test-session--truthy (plist-get self :live)))
          (should (gmacs-test-session--truthy (plist-get self :self)))
          ;; A live peer.
          (should (eql (plist-get zeta :pid) (process-id sleeper)))
          (should (gmacs-test-session--truthy (plist-get zeta :live)))
          (should-not (gmacs-test-session--truthy (plist-get zeta :self)))
          ;; A stale peer.
          (should (eql (plist-get alpha :pid) dead))
          (should-not (gmacs-test-session--truthy (plist-get alpha :live)))
          (should-not (gmacs-test-session--truthy (plist-get alpha :self))))))))

(ert-deftest gmacs-test-session-list-empty-registry ()
  "With no entries at all the list is empty rather than an error."
  (gmacs-test-session--with-home _dir
    (should (null (gmacs-test-call 'gmacs-session-list)))))

(ert-deftest gmacs-test-session-live-p-uses-pid-without-signalling ()
  "`gmacs-session-live-p' is t for a running pid and nil for a dead one.
It never sends a real signal: the probed process is still running after
the probe (API.org 10.11)."
  (gmacs-test-session--with-live-process sleeper
    (let ((dead (gmacs-test-session--dead-pid)))
      ;; Preconditions: the dead pid really is gone.
      (should-not (eql 0 (signal-process dead 0)))
      (should (gmacs-test-session--truthy
               (gmacs-test-call 'gmacs-session-live-p
                                (list :daemon "self" :pid (emacs-pid)))))
      (should (gmacs-test-session--truthy
               (gmacs-test-call 'gmacs-session-live-p
                                (list :daemon "zeta"
                                      :pid (process-id sleeper)))))
      (should-not (gmacs-test-session--truthy
                   (gmacs-test-call 'gmacs-session-live-p
                                    (list :daemon "alpha" :pid dead))))
      ;; The live probe was signal 0, not a termination.
      (accept-process-output nil 0.2)
      (should (process-live-p sleeper))
      (should (eq 'run (process-status sleeper))))))

(ert-deftest gmacs-test-session-live-p-pid-owned-by-another-user ()
  "A pid that exists but belongs to another user is still live.
API.org 10.11: live-p is t \"when the pid exists\".  Pid 1 (init, or
launchd on macOS) exists on every Unix and is owned by root, so a probe
with signal 0 from an unprivileged Emacs fails with EPERM rather than
ESRCH.  Treating EPERM as death would mark a live entry dead, and
`gmacs-session-prune' would then delete it."
  (gmacs-test-require-api 'gmacs-session-live-p)
  ;; Precondition: pid 1 really exists on this system.
  (should (memq 1 (list-system-processes)))
  (should (gmacs-test-session--truthy
           (gmacs-test-call 'gmacs-session-live-p
                            (list :daemon "init" :pid 1)))))

(ert-deftest gmacs-test-session-stale-entry-reported-not-deleted ()
  "A dead daemon's entry is reported as dead but left on disk.
API.org 10.11: \"A dead entry is reported, not deleted behind the user's
back.\"  Listing and probing do not prune."
  (gmacs-test-session--with-home dir
    (let* ((dead (gmacs-test-session--dead-pid))
           (stale (gmacs-test-session--write-peer dir "stale" dead)))
      (let ((entry (gmacs-test-session--entry
                    (gmacs-test-call 'gmacs-session-list) "stale")))
        (should entry)
        (should-not (gmacs-test-session--truthy (plist-get entry :live)))
        (should-not (gmacs-test-session--truthy
                     (gmacs-test-call 'gmacs-session-live-p entry))))
      (should (file-exists-p stale))
      ;; A second listing still sees it.
      (should (gmacs-test-session--entry
               (gmacs-test-call 'gmacs-session-list) "stale")))))

(ert-deftest gmacs-test-session-prune-removes-only-dead ()
  "`gmacs-session-prune' deletes dead entries only and returns the count.
This daemon's entry and a live peer survive; pruning again removes
nothing (API.org 10.11)."
  (gmacs-test-session--with-home dir
    (gmacs-test-session--with-live-process sleeper
      (let* ((self (gmacs-test-call 'gmacs-session-register 41001 41002
                                    (gmacs-test-session--random-token)))
             (live (gmacs-test-session--write-peer
                    dir "live" (process-id sleeper)))
             (dead1 (gmacs-test-session--write-peer
                     dir "dead1" (gmacs-test-session--dead-pid)))
             (dead2 (gmacs-test-session--write-peer
                     dir "dead2" (gmacs-test-session--dead-pid))))
        (should (eql 2 (gmacs-test-call 'gmacs-session-prune)))
        (should (file-exists-p self))
        (should (file-exists-p live))
        (should-not (file-exists-p dead1))
        (should-not (file-exists-p dead2))
        (should (equal (sort (mapcar (lambda (e) (plist-get e :daemon))
                                     (gmacs-test-call 'gmacs-session-list))
                             #'string<)
                       (sort (list "live" gmacs-test-session--self-name)
                             #'string<)))
        (should (eql 0 (gmacs-test-call 'gmacs-session-prune)))
        (should (file-exists-p self))
        (should (file-exists-p live))))))

(ert-deftest gmacs-test-session-prune-deletes-the-dead-file-not-a-namesake ()
  "Prune removes the dead entry's own file, never a live namesake's.
A stale copy of a peer's entry (peer-old.json, still saying daemon
\"peer\", with a dead pid) sits next to the restarted peer's live
peer.json.  `gmacs-session-list' reports both, one dead and one live.
API.org 10.11: prune \"Deletes only dead entries\", so the dead file goes
and the live file stays."
  (gmacs-test-session--with-home dir
    (gmacs-test-session--with-live-process sleeper
      (let* ((live (gmacs-test-session--write-peer
                    dir "peer" (process-id sleeper)))
             (old (gmacs-test-session--write-peer
                   dir "peer-old" (gmacs-test-session--dead-pid))))
        ;; Make the stale copy claim the same daemon name as the live entry.
        (let ((entry (gmacs-test-session--read-json old)))
          (with-temp-file old
            (insert (json-serialize (plist-put entry :daemon "peer")))))
        (set-file-modes old #o600)
        ;; Precondition: the registry reports one live and one dead "peer".
        (let ((lives (mapcar (lambda (e)
                               (gmacs-test-session--truthy
                                (plist-get e :live)))
                             (seq-filter
                              (lambda (e) (equal (plist-get e :daemon) "peer"))
                              (gmacs-test-call 'gmacs-session-list)))))
          (should (equal (sort (mapcar (lambda (l) (if l 1 0)) lives) #'<)
                         '(0 1))))
        (should (eql 1 (gmacs-test-call 'gmacs-session-prune)))
        (should (file-exists-p live))
        (should-not (file-exists-p old))))))

(ert-deftest gmacs-test-session-list-survives-a-corrupt-entry ()
  "A truncated or garbage registry file does not hide the good entries.
A peer that dies mid-write leaves a half-written file.  The switcher is
built from `gmacs-session-list', and API.org 9.1 forbids one bad input
from breaking the whole operation, so the list still reports this daemon
and the healthy peer, and does not signal."
  (gmacs-test-session--with-home dir
    (gmacs-test-session--with-live-process sleeper
      (gmacs-test-call 'gmacs-session-register 41001 41002
                       (gmacs-test-session--random-token))
      (gmacs-test-session--write-peer dir "peer" (process-id sleeper))
      (with-temp-file (expand-file-name "broken.json" dir)
        (insert "{\"daemon\":\"broken\",\"httpPort\":5"))
      (with-temp-file (expand-file-name "empty.json" dir))
      (with-temp-file (expand-file-name "array.json" dir)
        (insert "[1,2,3]"))
      (let* ((entries (gmacs-test-call 'gmacs-session-list))
             (names (mapcar (lambda (e) (plist-get e :daemon)) entries)))
        (should (member gmacs-test-session--self-name names))
        (should (member "peer" names))
        (should (gmacs-test-session--truthy
                 (plist-get (gmacs-test-session--entry entries "peer")
                            :live)))))))

;;;; The token

(ert-deftest gmacs-test-session-token-never-logged ()
  "No registry operation puts a token into any log or message buffer.
API.org 6.6 and 9.2: the token is never logged and is written nowhere
but the 0600 session file.  Debug logging is on, so even debug lines
are covered."
  (gmacs-test-session--with-home dir
    (let* ((own (gmacs-test-session--random-token))
           (peer (gmacs-test-session--random-token)))
      (gmacs-test-session--write-peer
       dir "stale" (gmacs-test-session--dead-pid) peer)
      (gmacs-test-call 'gmacs-session-register 41001 41002 own)
      (let ((entries (gmacs-test-call 'gmacs-session-list)))
        (should (equal (plist-get (gmacs-test-session--entry
                                   entries gmacs-test-session--self-name)
                                  :token)
                       own))
        (dolist (entry entries)
          (gmacs-test-call 'gmacs-session-live-p entry)))
      (gmacs-test-call 'gmacs-session-prune)
      (gmacs-test-call 'gmacs-session-unregister)
      (let ((logs (gmacs-test-session--log-text)))
        (should-not (string-search own logs))
        (should-not (string-search peer logs))))))

;;;; Integration with gmacs-start / gmacs-stop

(ert-deftest gmacs-test-session-start-registers-and-stop-removes ()
  "`gmacs-start' writes <server-name>.json; `gmacs-stop' removes it.
API.org 10.1: start registers the session, stop removes this daemon's
session file.  The entry carries the live ports, pid and token, is 0600
in a 0700 directory, its URL is `gmacs-url', and the token reaches no
log even with `gmacs-debug' on."
  (gmacs-test-require-api 'gmacs-start 'gmacs-stop 'gmacs-url
                          'gmacs-server-http-port 'gmacs-server-ws-port
                          'gmacs-server-token)
  (should-not (and (fboundp 'gmacs-running-p) (funcall 'gmacs-running-p)))
  (let* ((home (file-name-as-directory
                (make-temp-file "gmacs-test-session-start-" t)))
         (user-emacs-directory home)
         (gmacs-custom-file (expand-file-name "gmacs-settings.el" home))
         (gmacs-debug t)
         (browse-url-browser-function #'ignore)
         (browse-url-secondary-browser-function #'ignore)
         (dir (expand-file-name "gmacs/sessions/" home))
         (file (expand-file-name (concat server-name ".json") dir))
         token)
    (unwind-protect
        (cl-letf (((symbol-function 'browse-url) #'ignore))
          (gmacs-test-session--call-with-umask-0
           (lambda () (gmacs-test-call 'gmacs-start)))
          (setq token (gmacs-test-call 'gmacs-server-token))
          (should (stringp token))
          (should (file-regular-p file))
          (should (eql #o600 (gmacs-test-session--mode file)))
          (should (eql #o700 (gmacs-test-session--mode dir)))
          (let ((entry (gmacs-test-session--read-json file)))
            (should (equal (plist-get entry :daemon) server-name))
            (should (eql (plist-get entry :httpPort)
                         (gmacs-test-call 'gmacs-server-http-port)))
            (should (eql (plist-get entry :wsPort)
                         (gmacs-test-call 'gmacs-server-ws-port)))
            (should (eql (plist-get entry :pid) (emacs-pid)))
            (should (equal (plist-get entry :token) token))
            ;; The URL a peer's switcher navigates to is this daemon's own.
            (should (equal (plist-get entry :url)
                           (gmacs-test-call 'gmacs-url))))
          (should (eq t (gmacs-test-call 'gmacs-stop)))
          (should-not (file-exists-p file))
          (should-not (string-search token (gmacs-test-session--log-text))))
      (ignore-errors (gmacs-test-call 'gmacs-stop))
      (ignore-errors (set-file-modes dir #o700))
      (delete-directory home t))))

;;;; No cross-daemon proxying

(ert-deftest gmacs-test-session-scanner-detects-proxying ()
  "The proxy scanner flags a subprocess, a network call and emacsclient.
This proves `gmacs-test-session-no-proxying-in-source' can go red: a
docstring that only mentions emacsclient is not a hit, a call is."
  (should (equal (gmacs-test-session--proxy-hits
                  '((defun x () "Ask emacsclient nothing."
                      (signal-process 1 0))))
                 nil))
  (let ((hits (gmacs-test-session--proxy-hits
               '((defun y ()
                   (call-process "emacsclient" nil nil nil "--eval" "1"))
                 (defun z () (apply #'url-retrieve (list "x" #'ignore)))
                 (defun w () (server-eval-at "1" '(+ 1 2)))))))
    (should (memq 'call-process hits))
    (should (memq 'url-retrieve hits))
    (should (memq 'server-eval-at hits))
    (should (member "emacsclient" hits))))

(ert-deftest gmacs-test-session-no-proxying-in-source ()
  "gmacs-session.el contains no network call and no emacsclient invocation.
API.org 10.11 and DESIGN.org 11: no cross-daemon proxying exists.  The
source is read with the Lisp reader, so comments do not count."
  (let ((file (gmacs-test-package-file "gmacs-session.el")))
    (unless (file-regular-p file)
      (error "Gmacs API missing: gmacs-session.el (looked in %s)" file))
    (let ((forms (gmacs-test-session--read-source file)))
      (should (> (length forms) 3))
      (should (equal (gmacs-test-session--proxy-hits forms) nil)))))

(ert-deftest gmacs-test-session-no-network-at-runtime ()
  "Listing, probing and pruning the registry open no connection or process.
A peer entry with a URL is present, so a proxying implementation would
try to reach it.  Every network and subprocess entry point is trapped
for the duration."
  (gmacs-test-require-api 'gmacs-session-list 'gmacs-session-live-p
                          'gmacs-session-prune)
  (gmacs-test-session--with-home dir
    (gmacs-test-session--with-live-process sleeper
      (gmacs-test-call 'gmacs-session-register 41001 41002
                       (gmacs-test-session--random-token))
      (gmacs-test-session--write-peer dir "peer" (process-id sleeper))
      (gmacs-test-session--write-peer dir "gone"
                                      (gmacs-test-session--dead-pid))
      (let ((calls nil)
            (processes-before (length (process-list))))
        (cl-letf* ((trap (lambda (name)
                           (lambda (&rest _)
                             (push name calls)
                             (error "Trapped %s" name))))
                   ;; On a native-compiled Emacs, redefining a primitive
                   ;; may compile a trampoline in a subprocess, so the
                   ;; subprocess primitives are trapped last of all.
                   ((symbol-function 'call-process-region)
                    (funcall trap 'call-process-region))
                   ((symbol-function 'make-network-process)
                    (funcall trap 'make-network-process))
                   ((symbol-function 'open-network-stream)
                    (funcall trap 'open-network-stream))
                   ((symbol-function 'url-retrieve)
                    (funcall trap 'url-retrieve))
                   ((symbol-function 'url-retrieve-synchronously)
                    (funcall trap 'url-retrieve-synchronously))
                   ((symbol-function 'server-eval-at)
                    (funcall trap 'server-eval-at))
                   ((symbol-function 'process-file)
                    (funcall trap 'process-file))
                   ((symbol-function 'make-process)
                    (funcall trap 'make-process))
                   ((symbol-function 'call-process)
                    (funcall trap 'call-process)))
          (ignore-errors
            (let ((entries (gmacs-test-call 'gmacs-session-list)))
              (dolist (entry entries)
                (gmacs-test-call 'gmacs-session-live-p entry))))
          (ignore-errors (gmacs-test-call 'gmacs-session-prune)))
        (should (equal calls nil))
        (should (eql processes-before (length (process-list))))
        ;; And the operations themselves worked under the traps.
        (should (gmacs-test-session--entry
                 (gmacs-test-call 'gmacs-session-list) "peer"))
        (should-not (gmacs-test-session--entry
                     (gmacs-test-call 'gmacs-session-list) "gone"))))))

(provide 'gmacs-test-session)

;;; gmacs-test-session.el ends here
