;;; gmacs-test-settings.el --- Tests for gmacs-settings: custom-file discipline and Beginner/Advanced  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 7, the feat/settings row: settings write to
;; `gmacs-custom-file' and *never* to `user-init-file'; Advanced-only
;; surfaces are hidden in Beginner.  The contract is API.org 10.7, 7.2
;; (`set-setting', `eval'), 7.3 (`settings', `ready'), 6.4 (bootstrap),
;; 8.1-8.2 (the `gmacs-advanced' class) and 11.2 / 11.11, and DESIGN.org
;; sections 7 (Beginner and Advanced) and 8 (Settings).
;;
;; Every test that saves runs inside `gmacs-test-settings--call-in-sandbox',
;; which reproduces the target machine's dangerous configuration -- a nil
;; `custom-file' and a live `user-init-file' -- with both pointed into a
;; temporary directory, so a package bug corrupts a throwaway copy rather
;; than the user's init.el.  The real init and custom file are still
;; stamped before and after, as a second line of defence.
;;
;; The protocol paths are exercised end to end with a real websocket
;; client against a real server (TESTING.org 5, server integration), and
;; compared against the direct elisp call on identical state (TESTING.org
;; 5, command mapping).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

;; Package variables this file binds or reads.  Declared special here only;
;; nothing in this file gives them a value.
(defvar gmacs-custom-file)
(defvar gmacs-export-directory)
(defvar gmacs-command-filter-functions)
(defvar browse-url-browser-function)
(defvar browse-url-secondary-browser-function)
(defvar recentf-exclude)

(declare-function websocket-open "websocket")
(declare-function websocket-openp "websocket")
(declare-function websocket-send-text "websocket")
(declare-function websocket-close "websocket")
(declare-function websocket-frame-text "websocket")

;;;; Constants

(defconst gmacs-test-settings--api-defcustoms
  '(gmacs-custom-file gmacs-advanced-mode gmacs-theme gmacs-export-directory
    gmacs-extractor-overrides gmacs-render-margin gmacs-render-span
    gmacs-render-idle gmacs-patch-max-ops gmacs-imenu-timeout
    gmacs-fontify-timeout gmacs-hello-timeout gmacs-http-max-header-bytes
    gmacs-id-max-length gmacs-palette-max-results gmacs-hidden-buffer-regexps
    gmacs-actions-exclude-regexps gmacs-confirm-destructive gmacs-debug)
  "Every `defcustom' API.org 10.7 assigns to gmacs-settings.el.")

(defconst gmacs-test-settings--protected-settings
  '(gmacs-advanced-mode gmacs-render-margin gmacs-render-span gmacs-theme)
  "Settings these tests change; their value and Custom state are restored.")

(defconst gmacs-test-settings--save-heads
  '(customize-save-variable custom-save-all customize-save-customized
    custom-save-variables Custom-save)
  "Functions that write Custom state to `custom-file', or to the init.
API.org 11.11: none may be reached without `custom-file' let-bound to
`gmacs-custom-file'.")

(defconst gmacs-test-settings--defcustom-heads
  '(defcustom custom-declare-variable define-globalized-minor-mode)
  "Call heads that always define a Custom variable.
`define-minor-mode' also does when it is :global, which is checked
separately.")

(defconst gmacs-test-settings--synthetic-init
  ";;; init.el --- synthetic init for the Gmacs settings tests  -*- lexical-binding: t; -*-
;; Stands in for a long init.el with `custom-file' unset (DESIGN.org 8).
(setq inhibit-startup-screen t)
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 '(fill-column 72))
;;; init.el ends here
"
  "Contents of the throwaway `user-init-file'.
It already holds a `custom-set-variables' block, exactly the thing Custom
rewrites when it saves into an init file.")

(defconst gmacs-test-settings--init-mtime (seconds-to-time 1577836800)
  "Modification time forced onto the throwaway init file, 2020-01-01.
Any write moves it, even one within the same second as the setup.")

(defconst gmacs-test-settings--raw-command-regexp
  "\\`[a-z][a-z0-9]*\\(?:-+[a-z0-9]+\\)+\\'"
  "Matches a string shaped like a raw command symbol, e.g. \"forward-line\".")

(defvar gmacs-test-settings--eval-canary nil
  "Set by the elisp the `eval' tests send; nil unless that elisp ran.")

;;;; Sandbox

(defun gmacs-test-settings--file-string (file)
  "Return FILE's exact bytes as a unibyte string, or nil if it is absent."
  (when (file-exists-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (buffer-string))))

(defun gmacs-test-settings--mtime (file)
  "Return FILE's modification time, or nil if it is absent."
  (let ((attributes (file-attributes file)))
    (and attributes (file-attribute-modification-time attributes))))

(defun gmacs-test-settings--snapshot-settings ()
  "Return (SYMBOL BOUNDP VALUE PLIST) for each setting a test may change.
That is the protected settings, every API.org 10.7 `defcustom' and
`custom-file': a broken `set-setting' handler that accepted a name it
should refuse would otherwise leave that symbol's value or Custom state
changed for the rest of the suite.  The plist is deep-copied because
Custom mutates its theme records in place."
  (mapcar (lambda (symbol)
            (list symbol (default-boundp symbol)
                  (and (default-boundp symbol) (default-value symbol))
                  (copy-tree (symbol-plist symbol))))
          (delete-dups (append gmacs-test-settings--protected-settings
                               gmacs-test-settings--api-defcustoms
                               (list 'custom-file)))))

(defun gmacs-test-settings--restore-settings (snapshot)
  "Restore the values and Custom state recorded in SNAPSHOT.
Uses `set-default', never a Custom setter, so restoring has no side
effects of its own."
  (dolist (entry snapshot)
    (cl-destructuring-bind (symbol boundp value plist) entry
      (when boundp (set-default symbol value))
      (setplist symbol plist))))

(defun gmacs-test-settings--kill-buffers-under (directory)
  "Kill every buffer visiting a file below DIRECTORY, without queries."
  (let ((root (file-truename directory)))
    (dolist (buffer (buffer-list))
      (let ((file (buffer-file-name buffer)))
        (when (and file (string-prefix-p root (file-truename file)))
          (gmacs-test--kill-buffer-quietly buffer))))))

(defun gmacs-test-settings--visiting-buffers (file)
  "Return the names of live buffers visiting FILE."
  (let ((true (file-truename file)))
    (delq nil (mapcar (lambda (buffer)
                        (let ((visited (buffer-file-name buffer)))
                          (and visited (equal (file-truename visited) true)
                               (buffer-name buffer))))
                      (buffer-list)))))

(defun gmacs-test-settings--call-in-sandbox (fn)
  "Call FN with an environment plist, inside a throwaway configuration.
The target machine's state is reproduced: `custom-file' is nil and
`user-init-file' is a real file holding a `custom-set-variables' block,
except that the init file is a synthetic copy under a temporary root.
`gmacs-custom-file', `user-emacs-directory' and `gmacs-export-directory'
all point into that root.  The protected settings' values and Custom
state are restored afterwards, every buffer visiting a file in the root
is killed, and the root is deleted.  On normal exit, the user's real
configuration stamps (`gmacs-test-config-stamps') must be unchanged.

The plist passed to FN has :root, :home (the temporary
`user-emacs-directory'), :init (the temporary `user-init-file'),
:init-bytes and :init-mtime (its state before FN ran), :custom (the
temporary `gmacs-custom-file') and :conf (its directory).

`recentf-exclude' rejects every file for the whole call, cleanup
included, so no throwaway file reaches the user's recent-files list."
  (gmacs-test-require-api 'gmacs-settings-save 'gmacs-settings-get)
  (let* ((real-stamps (gmacs-test-config-stamps))
         (root (file-name-as-directory
                (make-temp-file "gmacs-test-settings-" t)))
         (home (file-name-as-directory (expand-file-name "home" root)))
         (conf (file-name-as-directory (expand-file-name "conf" root)))
         (init (expand-file-name "init.el" home))
         (custom (expand-file-name "gmacs-settings.el" conf))
         (snapshot (gmacs-test-settings--snapshot-settings))
         ;; Bound around the cleanup too: recentf also records a file
         ;; when its buffer is saved or killed, and what it records it
         ;; later saves under the real ~/.emacs.d.
         (recentf-exclude (list ".")))
    (unwind-protect
        (progn
          (make-directory home t)
          (make-directory conf t)
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region gmacs-test-settings--synthetic-init nil init
                          nil 'silent))
          (set-file-times init gmacs-test-settings--init-mtime)
          (let ((custom-file nil)
                (user-init-file init)
                (user-emacs-directory home)
                (gmacs-custom-file custom)
                (gmacs-export-directory
                 (file-name-as-directory (expand-file-name "exports" root)))
                ;; Hygiene only: these keep Emacs from writing beside the
                ;; sandbox (backups, locks) or running the user's hooks on
                ;; the throwaway files.  None of them decides where Custom
                ;; saves.
                (make-backup-files nil)
                (create-lockfiles nil)
                (find-file-hook nil)
                (before-save-hook nil)
                (after-save-hook nil)
                (browse-url-browser-function #'ignore)
                (browse-url-secondary-browser-function #'ignore)
                (gmacs-test-settings--eval-canary nil))
            (funcall fn (list :root root :home home :conf conf :init init
                              :init-bytes (gmacs-test-settings--file-string
                                           init)
                              :init-mtime (gmacs-test-settings--mtime init)
                              :custom custom))))
      (unwind-protect
          (progn (gmacs-test-settings--restore-settings snapshot)
                 (gmacs-test-settings--kill-buffers-under root))
        (delete-directory root t)))
    (ert-info ("the user's real init file and custom file are untouched")
      (should (equal real-stamps (gmacs-test-config-stamps))))))

(defmacro gmacs-test-settings--with-sandbox (env &rest body)
  "Run BODY with ENV bound to a sandbox plist.
See `gmacs-test-settings--call-in-sandbox'."
  (declare (indent 1) (debug (symbolp body)))
  `(gmacs-test-settings--call-in-sandbox (lambda (,env) ,@body)))

(defun gmacs-test-settings--should-not-touch-init (env)
  "Assert the sandbox init file in ENV is byte-for-byte and mtime unchanged."
  (let ((init (plist-get env :init)))
    (ert-info ("user-init-file is byte-for-byte unchanged")
      (should (equal (plist-get env :init-bytes)
                     (gmacs-test-settings--file-string init))))
    (ert-info ("user-init-file modification time is unchanged")
      (should (time-equal-p (plist-get env :init-mtime)
                            (gmacs-test-settings--mtime init))))
    (ert-info ("no buffer is left visiting user-init-file")
      (should-not (gmacs-test-settings--visiting-buffers init)))))

(defun gmacs-test-settings--should-not-leak-custom-file ()
  "Assert `custom-file' is still nil: no `setq' leaked past a save."
  (ert-info ("custom-file is restored to nil after the save")
    (should (null custom-file))
    (should (null (default-value 'custom-file)))
    (should-not (local-variable-p 'custom-file))))

(defun gmacs-test-settings--saved-entries (file)
  "Return the (SYMBOL VALUE-FORM ...) entries Custom saved in FILE.
Reads FILE with the Lisp reader and collects the quoted arguments of every
top-level `custom-set-variables' form."
  (let ((entries nil))
    (when (file-exists-p file)
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8))
          (insert-file-contents file))
        (goto-char (point-min))
        (condition-case nil
            (while t
              (let ((form (read (current-buffer))))
                (when (eq (car-safe form) 'custom-set-variables)
                  (dolist (arg (cdr form))
                    (when (eq (car-safe arg) 'quote)
                      (push (cadr arg) entries))))))
          (end-of-file nil))))
    (nreverse entries)))

(defun gmacs-test-settings--saved-value (file symbol)
  "Return (t . VALUE) when FILE's Custom block saves SYMBOL as VALUE, else nil."
  (let ((entry (assq symbol (gmacs-test-settings--saved-entries file))))
    (and entry (cons t (eval (nth 1 entry) t)))))

(defun gmacs-test-settings--files-in (directory)
  "Return the names of every file and directory in DIRECTORY, sorted."
  (sort (directory-files directory nil directory-files-no-dot-files-regexp)
        #'string<))

;;;; A websocket client for the protocol paths

(cl-defstruct (gmacs-test-settings--conn
               (:constructor gmacs-test-settings--make-conn))
  "One test websocket client and the messages it has received."
  ws (inbox nil))

(defun gmacs-test-settings--receive (conn text)
  "Append the decoded JSON TEXT to CONN's inbox."
  (setf (gmacs-test-settings--conn-inbox conn)
        (append (gmacs-test-settings--conn-inbox conn)
                (list (gmacs-test-json-decode text)))))

(defun gmacs-test-settings--wait-until (predicate what &optional timeout)
  "Process events until PREDICATE returns non-nil; return its value.
Signal an error naming WHAT after TIMEOUT seconds (default 5)."
  (let ((deadline (+ (float-time) (or timeout 5.0)))
        (value nil))
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (or value (error "Timed out waiting for %s" what))))

(defun gmacs-test-settings--take (conn predicate)
  "Remove and return the oldest message in CONN's inbox matching PREDICATE."
  (let ((found (seq-find predicate (gmacs-test-settings--conn-inbox conn))))
    (when found
      (setf (gmacs-test-settings--conn-inbox conn)
            (delq found (gmacs-test-settings--conn-inbox conn))))
    found))

(defun gmacs-test-settings--await (conn predicate what &optional timeout)
  "Wait for, remove and return a message in CONN matching PREDICATE.
WHAT describes it for the timeout error, which also lists the types of
every message that did arrive."
  (condition-case nil
      (gmacs-test-settings--wait-until
       (lambda () (gmacs-test-settings--take conn predicate)) what timeout)
    (error
     (error "Timed out waiting for %s; inbox holds %S" what
            (mapcar (lambda (m) (list (plist-get m :type) (plist-get m :code)
                                      (plist-get m :seq)))
                    (gmacs-test-settings--conn-inbox conn))))))

(defun gmacs-test-settings--reply (conn seq &optional what)
  "Wait for and return the message in CONN that echoes SEQ.
WHAT describes it for the timeout error."
  (gmacs-test-settings--await
   conn (lambda (m) (equal (plist-get m :seq) seq))
   (or what (format "the reply to seq %s" seq))))

(defun gmacs-test-settings--send (conn plist)
  "Send PLIST as one JSON text frame over CONN."
  (websocket-send-text (gmacs-test-settings--conn-ws conn)
                       (gmacs-test-json-encode plist)))

(defun gmacs-test-settings--connect ()
  "Connect to the running server, complete `hello', and return the conn.
The `ready', `settings' and `buffers' replies to the `hello' are left in
the inbox for the caller."
  (require 'websocket)
  (let* ((conn (gmacs-test-settings--make-conn))
         (ws (websocket-open
              (format "ws://127.0.0.1:%d/" (gmacs-test-server-ws-port))
              :on-message (lambda (_ws frame)
                            (gmacs-test-settings--receive
                             conn (websocket-frame-text frame)))
              :on-close #'ignore
              :on-error #'ignore)))
    (setf (gmacs-test-settings--conn-ws conn) ws)
    (gmacs-test-settings--wait-until (lambda () (websocket-openp ws))
                                     "the websocket to open")
    (gmacs-test-settings--send conn (list :type "hello"
                                          :token (gmacs-test-server-token)
                                          :schemaVersion 1
                                          :client "ert"
                                          :seq 1))
    (gmacs-test-settings--await
     conn (lambda (m) (equal (plist-get m :type) "ready")) "ready")
    conn))

(defun gmacs-test-settings--disconnect (conn)
  "Close CONN's websocket if it is still open."
  (when conn
    (let ((ws (gmacs-test-settings--conn-ws conn)))
      (when ws (ignore-errors (websocket-close ws))))))

(defun gmacs-test-settings--call-with-clients (count fn)
  "Start a server, connect COUNT clients, call FN with the list of them.
The clients are closed and the server stopped afterwards."
  (gmacs-test-require-api 'gmacs-protocol-handle 'gmacs-server-start)
  (gmacs-test-with-server
    (let ((conns nil))
      (unwind-protect
          (progn
            (dotimes (_ count)
              (push (gmacs-test-settings--connect) conns))
            (funcall fn (reverse conns)))
        (mapc #'gmacs-test-settings--disconnect conns)
        (accept-process-output nil 0.05)))))

(defmacro gmacs-test-settings--with-clients (spec &rest body)
  "Run BODY with a server up and clients connected.
SPEC is (VAR COUNT): VAR is bound to the list of COUNT conns."
  (declare (indent 1) (debug ((symbolp form) body)))
  `(gmacs-test-settings--call-with-clients ,(nth 1 spec)
                                           (lambda (,(car spec)) ,@body)))

(defun gmacs-test-settings--wire-entry (settings name)
  "Return the entry named NAME in the decoded SETTINGS vector, or nil."
  (seq-find (lambda (entry) (equal (plist-get entry :name) name)) settings))

;;;; Static: every defcustom lives in gmacs-settings.el

(defun gmacs-test-settings--read-forms (file)
  "Return every top-level form of the elisp FILE.  Comments are dropped.
A file the Lisp reader rejects fails loudly, naming the file and the line,
because a scan that skipped it could not vouch for it."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (goto-char (point-min))
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (let ((forms nil))
      (condition-case err
          (while (progn (forward-comment (buffer-size)) (not (eobp)))
            (push (read (current-buffer)) forms))
        ((end-of-file invalid-read-syntax)
         (error "%s does not read (line %d): %S"
                (file-name-nondirectory file) (line-number-at-pos) err)))
      (nreverse forms))))

(defun gmacs-test-settings--defcustoms-in (form)
  "Return (HEAD NAME) for every Custom-variable definition inside FORM.
Walks every cons except quoted data.  `define-minor-mode' counts only when
it is :global, because only then does it define a `defcustom'."
  (let ((found nil))
    (cl-labels
        ((walk (x depth)
           (when (and (consp x) (< depth 200))
             (let ((head (car x)))
               (cond
                ((eq head 'quote) nil)
                (t
                 (when (and (memq head gmacs-test-settings--defcustom-heads)
                            (consp (cdr x)))
                   (push (list head (let ((name (cadr x)))
                                      (if (eq (car-safe name) 'quote)
                                          (cadr name)
                                        name)))
                         found))
                 (when (and (eq head 'define-minor-mode)
                            (proper-list-p x)
                            (plist-get (nthcdr 3 x) :global))
                   (push (list head (cadr x)) found))
                 (while (consp x)
                   (walk (car x) (1+ depth))
                   (setq x (cdr x)))))))))
      (walk form 0))
    (nreverse found)))

(ert-deftest gmacs-test-settings-every-defcustom-lives-in-settings-file ()
  "No package file but gmacs-settings.el defines a Custom variable.
API.org 3.1 and 11.2.  Every package source file is read with the Lisp
reader, so comments and docstrings cannot trip it, and every API.org 10.7
`defcustom' must be found in gmacs-settings.el itself."
  (let* ((files (gmacs-test-package-source-files))
         (settings-file (seq-find (lambda (f)
                                    (equal (file-name-nondirectory f)
                                           "gmacs-settings.el"))
                                  files)))
    (unless settings-file
      (error "Gmacs API missing: gmacs-settings.el in %s"
             (abbreviate-file-name (gmacs-test-resolve-package-root))))
    (let ((outside nil)
          (inside nil))
      (dolist (file files)
        (let ((defs (mapcan #'gmacs-test-settings--defcustoms-in
                            (gmacs-test-settings--read-forms file))))
          (if (equal file settings-file)
              (setq inside (mapcar #'cadr defs))
            (dolist (def defs)
              (push (list (file-name-nondirectory file) (car def) (cadr def))
                    outside)))))
      (ert-info ("Custom variables defined outside gmacs-settings.el")
        (should-not (nreverse outside)))
      (ert-info ("API.org 10.7 defcustoms missing from gmacs-settings.el")
        (should-not (seq-remove (lambda (symbol) (memq symbol inside))
                                gmacs-test-settings--api-defcustoms))))))

(ert-deftest gmacs-test-settings-defcustom-scanner-finds-hidden-definitions ()
  "The scanner sees nested, macro-wrapped and global-mode definitions.
Proves the static scan above can fail: each form here defines a Custom
variable in a way a top-level-only scan would miss, and the quoted one
must not count."
  (should (equal '((defcustom gmacs-x))
                 (gmacs-test-settings--defcustoms-in
                  '(with-eval-after-load 'foo (defcustom gmacs-x 1 "Doc.")))))
  (should (equal '((custom-declare-variable gmacs-y))
                 (gmacs-test-settings--defcustoms-in
                  '(progn (custom-declare-variable 'gmacs-y 1 "Doc.")))))
  (should (equal '((define-minor-mode gmacs-global-mode))
                 (gmacs-test-settings--defcustoms-in
                  '(define-minor-mode gmacs-global-mode "Doc." :global t))))
  (should-not (gmacs-test-settings--defcustoms-in
               '(define-minor-mode gmacs-local-mode "Doc." :lighter " G")))
  (should-not (gmacs-test-settings--defcustoms-in
               '(defconst gmacs-z '(defcustom not-a-definition 1 "Doc."))))
  (let ((file (make-temp-file "gmacs-test-settings-read-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";; c\n(defvar gmacs-a 1)\n;; trailing comment\n"))
          (ert-info ("a well-formed file reads, trailing comments and all")
            (should (equal '((defvar gmacs-a 1))
                           (gmacs-test-settings--read-forms file))))
          (with-temp-file file
            (insert "(defun gmacs-b ()\n  \"Unclosed docstring.\n"
                    "  (defcustom gmacs-hidden 1 \"Doc.\"))\n"))
          (ert-info ("a file that ends inside a form fails, not passes")
            (should-error (gmacs-test-settings--read-forms file))))
      (delete-file file))))

(defun gmacs-test-settings--mentions-p (symbol tree)
  "Return non-nil when SYMBOL occurs anywhere in TREE."
  (cond ((eq tree symbol) t)
        ((consp tree)
         (let ((found nil) (depth 0))
           (while (and (consp tree) (not found) (< depth 10000))
             (setq found (gmacs-test-settings--mentions-p symbol (car tree))
                   tree (cdr tree)
                   depth (1+ depth)))
           (or found (eq tree symbol))))
        (t nil)))

(defun gmacs-test-settings--binds-gmacs-custom-file-p (bindings)
  "Return non-nil when let BINDINGS bind `custom-file' from `gmacs-custom-file'."
  (seq-some (lambda (binding)
              (and (consp binding)
                   (eq (car binding) 'custom-file)
                   (gmacs-test-settings--mentions-p 'gmacs-custom-file
                                                    (cdr binding))))
            (and (listp bindings) bindings)))

(defun gmacs-test-settings--unbound-saves-in (form)
  "Return every save function reached in FORM without the mandatory binding.
A save function is one of `gmacs-test-settings--save-heads', called or
referenced as a function (#\\='f or \\='f).  It is safe only inside a `let'
or `let*' that binds `custom-file' to a value computed from
`gmacs-custom-file' (API.org 10.7 and 11.11); a `setq' does not count.
Quoted lists are data and are skipped."
  (let ((found nil))
    (cl-labels
        ((walk (x bound depth)
           (when (and (consp x) (< depth 200))
             (let ((head (car x)))
               (cond
                ((memq head '(quote function))
                 (when (and (not bound)
                            (memq (car-safe (cdr x))
                                  gmacs-test-settings--save-heads))
                   (push (cadr x) found)))
                ((and (memq head '(let let*)) (consp (cdr x)))
                 (let ((bindings (cadr x)))
                   (when (listp bindings)
                     (dolist (binding bindings)
                       (when (consp binding)
                         (walk (cdr binding) bound (1+ depth)))))
                   (let ((inner (or bound
                                    (gmacs-test-settings--binds-gmacs-custom-file-p
                                     bindings))))
                     (dolist (body (cddr x))
                       (walk body inner (1+ depth))))))
                (t
                 (when (and (not bound)
                            (memq head gmacs-test-settings--save-heads))
                   (push head found))
                 (while (consp x)
                   (walk (car x) bound (1+ depth))
                   (setq x (cdr x)))))))))
      (walk form nil 0))
    (nreverse found)))

(ert-deftest gmacs-test-settings-every-save-binds-custom-file ()
  "Every Custom save in the package is inside the mandatory binding.
API.org 10.7 and 11.11, DESIGN.org 8.  The runtime tests exercise
`gmacs-settings-save' and `set-setting'; this static scan covers every
other path, so a second, unbound `customize-save-variable' in any module
-- a layout or export path, say -- is caught even though no runtime test
reaches it."
  (let ((files (gmacs-test-package-source-files))
        (unbound nil))
    (unless (seq-find (lambda (f) (equal (file-name-nondirectory f)
                                         "gmacs-settings.el"))
                      files)
      (error "Gmacs API missing: gmacs-settings.el in %s"
             (abbreviate-file-name (gmacs-test-resolve-package-root))))
    (dolist (file files)
      (dolist (head (mapcan #'gmacs-test-settings--unbound-saves-in
                            (gmacs-test-settings--read-forms file)))
        (push (list (file-name-nondirectory file) head) unbound)))
    (should-not (nreverse unbound))))

(ert-deftest gmacs-test-settings-save-scanner-finds-unbound-saves ()
  "The save scanner above can fail, and accepts only the API.org binding.
An unbound call, a `setq' instead of a `let', a `let' to some other file
and a function reference are all reported; the mandatory form and quoted
data are not."
  (should (equal '(customize-save-variable)
                 (gmacs-test-settings--unbound-saves-in
                  '(defun f () (customize-save-variable 'x 1)))))
  (should (equal '(customize-save-variable)
                 (gmacs-test-settings--unbound-saves-in
                  '(defun f () (setq custom-file gmacs-custom-file)
                     (customize-save-variable 'x 1)))))
  (should (equal '(custom-save-all)
                 (gmacs-test-settings--unbound-saves-in
                  '(let ((custom-file "/elsewhere.el")) (custom-save-all)))))
  (should (equal '(customize-save-variable)
                 (gmacs-test-settings--unbound-saves-in
                  '(apply #'customize-save-variable args))))
  (should-not (gmacs-test-settings--unbound-saves-in
               '(defun f ()
                  (let ((custom-file (expand-file-name gmacs-custom-file)))
                    (condition-case nil
                        (customize-save-variable 'x 1)
                      (error nil))))))
  (should-not (gmacs-test-settings--unbound-saves-in
               '(defconst gmacs-z '(customize-save-variable not-a-call)))))

(ert-deftest gmacs-test-settings-defcustoms-are-loaded-from-settings-file ()
  "Every API.org 10.7 setting is a Custom variable defined by gmacs-settings.
The runtime counterpart of the static scan: `symbol-file' must name
gmacs-settings.el, so no other module defined it first."
  (gmacs-test-require-api 'gmacs-settings-schema)
  (let ((wrong nil))
    (dolist (symbol gmacs-test-settings--api-defcustoms)
      (let ((file (symbol-file symbol 'defvar)))
        (unless (and (custom-variable-p symbol)
                     file
                     (equal (file-name-base file) "gmacs-settings"))
          (push (list symbol (and file (file-name-nondirectory file)))
                wrong))))
    (should-not (nreverse wrong))))

(ert-deftest gmacs-test-settings-custom-file-default-is-not-init ()
  "The standard `gmacs-custom-file' is gmacs-settings.el, never the init.
API.org 10.7 and DESIGN.org 8: the default is computed from
`user-emacs-directory' and names gmacs-settings.el there."
  (gmacs-test-require-api 'gmacs-settings-schema)
  (let ((home (file-name-as-directory
               (make-temp-file "gmacs-test-settings-home-" t))))
    (unwind-protect
        (let ((standard (let ((user-emacs-directory home))
                          (eval (car (get 'gmacs-custom-file 'standard-value))
                                t))))
          (should (stringp standard))
          (should (equal (expand-file-name "gmacs-settings.el" home)
                         (expand-file-name standard)))
          (should-not (equal (and user-init-file
                                  (file-truename user-init-file))
                             (file-truename standard))))
      (delete-directory home t))))

;;;; Saving writes only to gmacs-custom-file

(ert-deftest gmacs-test-settings-save-writes-only-gmacs-custom-file ()
  "`gmacs-settings-save' persists to `gmacs-custom-file' and nowhere else.
API.org 10.7 and 11.11, DESIGN.org 8.  With `custom-file' nil, an unbound
`customize-save-variable' would rewrite `user-init-file'; the init must be
byte-for-byte and mtime unchanged, `custom-file' must not stay bound, and
the saved value must be readable back out of `gmacs-custom-file'."
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom)))
      (should-not (file-exists-p custom))
      (gmacs-test-call 'gmacs-settings-save 'gmacs-render-margin 4321)
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env)
      (ert-info ("the value is set for this session")
        (should (equal 4321 (gmacs-test-call 'gmacs-settings-get
                                             'gmacs-render-margin))))
      (ert-info ("gmacs-custom-file holds the saved value")
        (should (equal '(t . 4321)
                       (gmacs-test-settings--saved-value
                        custom 'gmacs-render-margin))))
      (ert-info ("nothing else was written: no backup, no stray file")
        (should (equal '("gmacs-settings.el")
                       (gmacs-test-settings--files-in (plist-get env :conf))))
        (should (equal '("init.el")
                       (gmacs-test-settings--files-in (plist-get env :home)))))
      (ert-info ("no buffer is left visiting gmacs-custom-file")
        (should-not (gmacs-test-settings--visiting-buffers custom))))))

(ert-deftest gmacs-test-settings-second-save-updates-in-place ()
  "Saving twice leaves one entry with the newer value, still not in init.
A second save takes the `custom-save-all' path that edits an existing
file, which is the path that found the init in DESIGN.org 8's history."
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom)))
      (gmacs-test-call 'gmacs-settings-save 'gmacs-render-margin 4321)
      (gmacs-test-call 'gmacs-settings-save 'gmacs-render-margin 5555)
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env)
      (should (equal '(t . 5555) (gmacs-test-settings--saved-value
                                  custom 'gmacs-render-margin)))
      (should (= 1 (seq-count (lambda (entry)
                                (eq (car entry) 'gmacs-render-margin))
                              (gmacs-test-settings--saved-entries custom)))))))

(ert-deftest gmacs-test-settings-save-restores-a-set-custom-file ()
  "A user who does set `custom-file' keeps it, and it is never written.
API.org 10.7: the binding is a `let', so after `gmacs-settings-save' the
user's own `custom-file' is back, byte-for-byte and mtime unchanged, and
the setting went to `gmacs-custom-file' instead."
  (gmacs-test-settings--with-sandbox env
    (let* ((user-custom (expand-file-name "user-custom.el"
                                          (plist-get env :home)))
           (contents ";; user's own custom file\n(custom-set-variables\n '(fill-column 70))\n"))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region contents nil user-custom nil 'silent))
      (set-file-times user-custom gmacs-test-settings--init-mtime)
      (let ((bytes (gmacs-test-settings--file-string user-custom))
            (custom-file user-custom))
        (gmacs-test-call 'gmacs-settings-save 'gmacs-render-margin 3131)
        (ert-info ("custom-file is back to the user's own value")
          (should (equal user-custom custom-file))
          (should-not (local-variable-p 'custom-file)))
        (ert-info ("the user's custom-file is untouched")
          (should (equal bytes (gmacs-test-settings--file-string user-custom)))
          (should (time-equal-p gmacs-test-settings--init-mtime
                                (gmacs-test-settings--mtime user-custom))))
        (should (equal '(t . 3131) (gmacs-test-settings--saved-value
                                    (plist-get env :custom)
                                    'gmacs-render-margin))))
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-sandbox-detects-an-unbound-save ()
  "The init-file check above can fail: an unbound save is caught.
Calls `customize-save-variable' exactly as API.org 11.11 forbids, with
`custom-file' nil, against the throwaway init.  It must change that file,
so the byte and mtime comparisons in the other tests are not hollow."
  (gmacs-test-settings--with-sandbox env
    (customize-save-variable 'gmacs-render-margin 7777)
    (should-not (equal (plist-get env :init-bytes)
                       (gmacs-test-settings--file-string (plist-get env :init))))
    (should (equal '(t . 7777) (gmacs-test-settings--saved-value
                                (plist-get env :init) 'gmacs-render-margin)))
    (should-not (file-exists-p (plist-get env :custom)))))

(ert-deftest gmacs-test-settings-set-does-not-persist ()
  "`gmacs-settings-set' changes the session only and writes no file.
API.org 10.7: \"Sets for this session only ... Does not write to disk.\""
  (gmacs-test-require-api 'gmacs-settings-set)
  (gmacs-test-settings--with-sandbox env
    (gmacs-test-call 'gmacs-settings-set 'gmacs-render-margin 2468)
    (should (equal 2468 (gmacs-test-call 'gmacs-settings-get
                                         'gmacs-render-margin)))
    (should (equal 2468 (default-value 'gmacs-render-margin)))
    (should-not (file-exists-p (plist-get env :custom)))
    (gmacs-test-settings--should-not-leak-custom-file)
    (gmacs-test-settings--should-not-touch-init env)))

;;;; Loading and round trip

(ert-deftest gmacs-test-settings-round-trip-through-custom-file ()
  "A saved setting survives being forgotten and reloaded from the file.
API.org 10.7 `gmacs-settings-load' is (load gmacs-custom-file t t) and
returns t."
  (gmacs-test-require-api 'gmacs-settings-load)
  (gmacs-test-settings--with-sandbox env
    (gmacs-test-call 'gmacs-settings-save 'gmacs-render-margin 4321)
    ;; Forget it: a fresh session would start from some other value.
    (set-default 'gmacs-render-margin 17)
    (put 'gmacs-render-margin 'saved-value nil)
    (should (equal 17 (gmacs-test-call 'gmacs-settings-get
                                       'gmacs-render-margin)))
    (should (eq t (gmacs-test-call 'gmacs-settings-load)))
    (should (equal 4321 (gmacs-test-call 'gmacs-settings-get
                                         'gmacs-render-margin)))
    (gmacs-test-settings--should-not-leak-custom-file)
    (gmacs-test-settings--should-not-touch-init env)))

(ert-deftest gmacs-test-settings-load-reads-gmacs-custom-file ()
  "`gmacs-settings-load' applies a file Custom wrote earlier.
The file is written by hand here, so this proves loading independently of
saving.  A missing file loads quietly and creates nothing."
  (gmacs-test-require-api 'gmacs-settings-load)
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom)))
      (ert-info ("absent file: returns t, signals nothing, creates nothing")
        (should (eq t (gmacs-test-call 'gmacs-settings-load)))
        (should-not (file-exists-p custom)))
      (with-temp-file custom
        (insert "(custom-set-variables\n '(gmacs-render-span 12345))\n"))
      (should-not (equal 12345 (default-value 'gmacs-render-span)))
      (should (eq t (gmacs-test-call 'gmacs-settings-load)))
      (should (equal 12345 (gmacs-test-call 'gmacs-settings-get
                                            'gmacs-render-span)))
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-start-loads-gmacs-custom-file ()
  "`gmacs-start' loads `gmacs-custom-file' (API.org 10.1, DESIGN.org 8).
A value present only in the file must be in effect once the server is up."
  (gmacs-test-require-api 'gmacs-start 'gmacs-stop)
  (when (gmacs-test--server-running-p)
    (error "A Gmacs server is already running; refusing to restart it"))
  (gmacs-test-settings--with-sandbox env
    (with-temp-file (plist-get env :custom)
      (insert "(custom-set-variables\n '(gmacs-render-span 23456))\n"))
    (should-not (equal 23456 (default-value 'gmacs-render-span)))
    (unwind-protect
        (progn
          (gmacs-test-call 'gmacs-start)
          (should (equal 23456 (gmacs-test-call 'gmacs-settings-get
                                                'gmacs-render-span))))
      (gmacs-test-call 'gmacs-stop))
    (gmacs-test-settings--should-not-leak-custom-file)
    (gmacs-test-settings--should-not-touch-init env)))

;;;; The set-setting message

(ert-deftest gmacs-test-settings-set-setting-message-persists-like-direct-save ()
  "A `set-setting' message saves exactly what a direct save does.
TESTING.org 5 command mapping: the gesture's message and the elisp call it
maps to are run on identical sandboxes and must leave the same value in
the session and in `gmacs-custom-file', and neither may touch the init.
API.org 7.2: the reply is a `settings' echoing the seq."
  (let (via-protocol via-direct)
    (gmacs-test-settings--with-sandbox env
      (gmacs-test-settings--with-clients (conns 1)
        (let ((conn (car conns)))
          (gmacs-test-settings--send conn (list :type "set-setting"
                                                :name "gmacs-advanced-mode"
                                                :value t
                                                :seq 7))
          (let ((reply (gmacs-test-settings--reply conn 7)))
            (should (equal "settings" (plist-get reply :type)))
            (should (eq t (plist-get (gmacs-test-settings--wire-entry
                                      (plist-get reply :settings)
                                      "gmacs-advanced-mode")
                                     :value))))))
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env)
      (setq via-protocol
            (list (gmacs-test-call 'gmacs-settings-get 'gmacs-advanced-mode)
                  (gmacs-test-settings--saved-value
                   (plist-get env :custom) 'gmacs-advanced-mode))))
    (gmacs-test-settings--with-sandbox env
      (gmacs-test-call 'gmacs-settings-save 'gmacs-advanced-mode t)
      (setq via-direct
            (list (gmacs-test-call 'gmacs-settings-get 'gmacs-advanced-mode)
                  (gmacs-test-settings--saved-value
                   (plist-get env :custom) 'gmacs-advanced-mode))))
    (should (equal '(t (t . t)) via-direct))
    (should (equal via-direct via-protocol))))

(ert-deftest gmacs-test-settings-set-setting-false-turns-advanced-off ()
  "JSON false becomes elisp nil, so Advanced really turns off.
API.org 3.3: a decoded false is :false, which is non-nil.  Stored as is,
`gmacs-settings-advanced-p' would stay true and the evaluator would stay
reachable after the user switched back to Beginner."
  (gmacs-test-settings--with-sandbox env
    (gmacs-test-settings--with-clients (conns 1)
      (let ((conn (car conns)))
        (gmacs-test-settings--send conn (list :type "set-setting"
                                              :name "gmacs-advanced-mode"
                                              :value t :seq 11))
        (gmacs-test-settings--reply conn 11)
        (should (gmacs-test-call 'gmacs-settings-advanced-p))
        (gmacs-test-settings--send conn (list :type "set-setting"
                                              :name "gmacs-advanced-mode"
                                              :value :false :seq 12))
        (let ((reply (gmacs-test-settings--reply conn 12)))
          (should (eq :false (plist-get (gmacs-test-settings--wire-entry
                                         (plist-get reply :settings)
                                         "gmacs-advanced-mode")
                                        :value))))))
    (should-not (gmacs-test-call 'gmacs-settings-advanced-p))
    (should-not (default-value 'gmacs-advanced-mode))
    (should (equal '(t . nil) (gmacs-test-settings--saved-value
                               (plist-get env :custom)
                               'gmacs-advanced-mode)))
    (gmacs-test-settings--should-not-touch-init env)))

(ert-deftest gmacs-test-settings-set-setting-choice-round-trips-as-symbol ()
  "A choice set over the wire is stored, saved and reported as its symbol.
API.org 10.7 makes `gmacs-theme' the symbol auto, light or dark; 7.3
sends it as a string; 6.4's bootstrap :theme is read from it.  A handler
that stored the JSON string \"dark\" would persist a value the defcustom's
type rejects and that no `eq' test in the package matches."
  (gmacs-test-require-api 'gmacs-server-bootstrap-plist)
  (gmacs-test-settings--with-sandbox env
    (set-default 'gmacs-theme 'auto)
    (gmacs-test-settings--with-clients (conns 1)
      (let ((conn (car conns)))
        (gmacs-test-settings--send conn (list :type "set-setting"
                                              :name "gmacs-theme"
                                              :value "dark" :seq 60))
        (let ((reply (gmacs-test-settings--reply conn 60)))
          (should (equal "settings" (plist-get reply :type)))
          (should (equal "dark" (plist-get (gmacs-test-settings--wire-entry
                                            (plist-get reply :settings)
                                            "gmacs-theme")
                                           :value))))
        (ert-info ("the bootstrap a reloaded page reads says dark")
          (should (equal "dark" (plist-get (gmacs-test-call
                                            'gmacs-server-bootstrap-plist)
                                           :theme))))))
    (should (eq 'dark (gmacs-test-call 'gmacs-settings-get 'gmacs-theme)))
    (should (equal '(t . dark) (gmacs-test-settings--saved-value
                                (plist-get env :custom) 'gmacs-theme)))
    (gmacs-test-settings--should-not-leak-custom-file)
    (gmacs-test-settings--should-not-touch-init env)))

(ert-deftest gmacs-test-settings-set-setting-refuses-names-outside-schema ()
  "`set-setting' for a name outside the schema is refused and writes nothing.
API.org 7.2 and 10.7: the schema is the allowlist, not `custom-variable-p'
and not the gmacs- prefix.  The names sent are `custom-file' and
`user-init-file', an unknown name, and every API.org 10.7 `defcustom'
the schema leaves out -- among them, unless the schema lists it,
`gmacs-custom-file', sent with the init file's own path as its value: a
handler that accepted it would point every later save at the init."
  (gmacs-test-require-api 'gmacs-settings-schema)
  (gmacs-test-settings--with-sandbox env
    (let* ((init (plist-get env :init))
           (elsewhere (expand-file-name "elsewhere.el" (plist-get env :root)))
           (schema-names (mapcar (lambda (e) (plist-get e :name))
                                 (gmacs-test-call 'gmacs-settings-schema)))
           (outside (seq-remove (lambda (s) (memq s schema-names))
                                gmacs-test-settings--api-defcustoms))
           (before (mapcar (lambda (s) (cons s (default-value s))) outside))
           (names (append '("custom-file" "user-init-file"
                            "gmacs-test-settings-no-such-setting")
                          (mapcar #'symbol-name outside))))
      (ert-info ("the schema leaves gmacs-custom-file out")
        (should (memq 'gmacs-custom-file outside)))
      (gmacs-test-settings--with-clients (conns 1)
        (let ((conn (car conns))
              (seq 20))
          (dolist (name names)
            (setq seq (1+ seq))
            (gmacs-test-settings--send
             conn (list :type "set-setting" :name name
                        :value (if (equal name "gmacs-custom-file")
                                   init
                                 elsewhere)
                        :seq seq))
            (let ((reply (gmacs-test-settings--reply conn seq)))
              (ert-info ((format "set-setting %s" name))
                (should (equal "error" (plist-get reply :type)))
                (should (equal "unknown-setting" (plist-get reply :code)))
                (should-not (eq t (plist-get reply :fatal))))))))
      (should (null custom-file))
      (should (equal init user-init-file))
      (should (equal (plist-get env :custom) gmacs-custom-file))
      (ert-info ("no refused setting changed value")
        (should (equal before (mapcar (lambda (s) (cons s (default-value s)))
                                      outside))))
      (should-not (file-exists-p elsewhere))
      (should-not (file-exists-p (plist-get env :custom)))
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-set-setting-broadcasts-to-every-client ()
  "A `set-setting' from one browser updates every browser (API.org 7.2).
DESIGN.org D1: two browsers on one daemon must agree."
  (gmacs-test-settings--with-sandbox _env
    (gmacs-test-settings--with-clients (conns 2)
      (let ((sender (nth 0 conns))
            (peer (nth 1 conns)))
        ;; Drop the handshake's own `settings' so only the broadcast counts.
        (gmacs-test-settings--await
         peer (lambda (m) (equal (plist-get m :type) "settings"))
         "the handshake settings")
        (gmacs-test-settings--send sender (list :type "set-setting"
                                                :name "gmacs-advanced-mode"
                                                :value t :seq 30))
        (gmacs-test-settings--reply sender 30)
        (let ((broadcast (gmacs-test-settings--await
                          peer
                          (lambda (m) (equal (plist-get m :type) "settings"))
                          "the settings broadcast to the peer")))
          (should (eq t (plist-get (gmacs-test-settings--wire-entry
                                    (plist-get broadcast :settings)
                                    "gmacs-advanced-mode")
                                   :value))))))))

;;;; Beginner and Advanced

(ert-deftest gmacs-test-settings-beginner-is-the-default ()
  "Beginner is the default and `gmacs-settings-advanced-p' tracks the setting.
DESIGN.org 7: \"Beginner (default)\".  API.org 10.7."
  (gmacs-test-require-api 'gmacs-settings-advanced-p)
  (should (custom-variable-p 'gmacs-advanced-mode))
  (should (null (eval (car (get 'gmacs-advanced-mode 'standard-value)) t)))
  (gmacs-test-settings--with-sandbox _env
    (set-default 'gmacs-advanced-mode nil)
    (should-not (gmacs-test-call 'gmacs-settings-advanced-p))
    (set-default 'gmacs-advanced-mode t)
    (should (gmacs-test-call 'gmacs-settings-advanced-p))))

(ert-deftest gmacs-test-settings-schema-and-wire-agree ()
  "The schema and the `settings' wire vector describe the same settings.
API.org 10.7 and 7.3.  The mode toggle itself must be reachable from
Beginner (:advanced false), every boolean must survive JSON (3.3), and
Advanced is strictly additive: Beginner's settings are a subset."
  (gmacs-test-require-api 'gmacs-settings-schema 'gmacs-settings-to-wire)
  (gmacs-test-settings--with-sandbox _env
    (let* ((schema (gmacs-test-call 'gmacs-settings-schema))
           (schema-names (mapcar (lambda (e) (symbol-name (plist-get e :name)))
                                 schema))
           (wire-for
            (lambda (advanced)
              (set-default 'gmacs-advanced-mode advanced)
              (plist-get (gmacs-test-json-decode
                          (gmacs-test-json-encode
                           (list :settings
                                 (gmacs-test-call 'gmacs-settings-to-wire))))
                         :settings)))
           (beginner (funcall wire-for nil))
           (advanced (funcall wire-for t))
           (names (lambda (wire)
                    (mapcar (lambda (e) (plist-get e :name)) wire))))
      (should (vectorp (gmacs-test-call 'gmacs-settings-to-wire)))
      (should (member "gmacs-advanced-mode" schema-names))
      (should-not (member "custom-file" schema-names))
      (should-not (member "gmacs-custom-file" schema-names))
      (ert-info ("wire names equal schema names")
        (should (equal (sort (copy-sequence schema-names) #'string<)
                       (sort (funcall names beginner) #'string<))))
      (ert-info ("Advanced is additive over Beginner")
        (should-not (seq-difference (funcall names beginner)
                                    (funcall names advanced))))
      (ert-info ("every :advanced flag is JSON true or false, never {}")
        (should-not (seq-remove (lambda (e) (memq (plist-get e :advanced)
                                                  '(t :false)))
                                beginner)))
      (let ((toggle-b (gmacs-test-settings--wire-entry beginner
                                                       "gmacs-advanced-mode"))
            (toggle-a (gmacs-test-settings--wire-entry advanced
                                                       "gmacs-advanced-mode")))
        (ert-info ("the mode toggle is visible in Beginner")
          (should (eq :false (plist-get toggle-b :advanced))))
        (ert-info ("the toggle's value is JSON false then true")
          (should (eq :false (plist-get toggle-b :value)))
          (should (eq t (plist-get toggle-a :value))))))))

(ert-deftest gmacs-test-settings-handshake-reports-beginner ()
  "In Beginner the browser is told Beginner, so CSS hides Advanced surfaces.
API.org 6.4 (bootstrap :advanced), 7.3 (`ready', `settings') and 8.2:
`data-gmacs-mode' comes from these, and a wrong value here shows every
`.gmacs-advanced' element to a Beginner."
  (gmacs-test-require-api 'gmacs-server-bootstrap-plist)
  (gmacs-test-settings--with-sandbox _env
    (set-default 'gmacs-advanced-mode nil)
    (gmacs-test-settings--with-clients (conns 1)
      (let ((conn (car conns)))
        (should (eq :false (plist-get (gmacs-test-call
                                       'gmacs-server-bootstrap-plist)
                                      :advanced)))
        (let ((settings (gmacs-test-settings--await
                         conn (lambda (m) (equal (plist-get m :type)
                                                 "settings"))
                         "the handshake settings")))
          (should (eq :false (plist-get (gmacs-test-settings--wire-entry
                                         (plist-get settings :settings)
                                         "gmacs-advanced-mode")
                                        :value))))
        (set-default 'gmacs-advanced-mode t)
        (should (eq t (plist-get (gmacs-test-call
                                  'gmacs-server-bootstrap-plist)
                                 :advanced)))))))

(ert-deftest gmacs-test-settings-ready-advanced-flag ()
  "The `ready' reply's :advanced is false in Beginner, true in Advanced.
API.org 7.3.  Checked on two separate connections, one per mode."
  (gmacs-test-settings--with-sandbox _env
    (gmacs-test-require-api 'gmacs-protocol-handle 'gmacs-server-start)
    (gmacs-test-with-server
      (dolist (mode '((nil . :false) (t . t)))
        (set-default 'gmacs-advanced-mode (car mode))
        (require 'websocket)
        (let* ((conn (gmacs-test-settings--make-conn))
               (ws (websocket-open
                    (format "ws://127.0.0.1:%d/" (gmacs-test-server-ws-port))
                    :on-message (lambda (_ws frame)
                                  (gmacs-test-settings--receive
                                   conn (websocket-frame-text frame)))
                    :on-close #'ignore :on-error #'ignore)))
          (setf (gmacs-test-settings--conn-ws conn) ws)
          (unwind-protect
              (progn
                (gmacs-test-settings--wait-until
                 (lambda () (websocket-openp ws)) "the websocket to open")
                (gmacs-test-settings--send
                 conn (list :type "hello" :token (gmacs-test-server-token)
                            :schemaVersion 1 :client "ert" :seq 1))
                (let ((ready (gmacs-test-settings--await
                              conn (lambda (m) (equal (plist-get m :type)
                                                      "ready"))
                              "ready")))
                  (ert-info ((format "gmacs-advanced-mode %S" (car mode)))
                    (should (eq (cdr mode) (plist-get ready :advanced))))))
            (gmacs-test-settings--disconnect conn)
            (accept-process-output nil 0.05)))))))

(ert-deftest gmacs-test-settings-eval-refused-in-beginner ()
  "The elisp evaluator is refused in Beginner even when the filter allows all.
API.org 6.8 and 7.2 `eval', DESIGN.org 9, VERIFICATION.org: the reply is
\"advanced-only\" and the form never runs.  In Advanced the evaluator is
still not a bypass: it consults `gmacs-command-filter-functions' with the
symbol `eval' and the form as the single argument, and a denial stops it.
The Advanced control at the end proves the same message would have run,
so both refusals are real."
  (gmacs-test-settings--with-sandbox _env
    (gmacs-test-settings--with-clients (conns 1)
      (let ((conn (car conns))
            (form "(setq gmacs-test-settings--eval-canary 'evaluated)"))
        (set-default 'gmacs-advanced-mode nil)
        (let ((seq 40))
          (dolist (filter (list nil (list (lambda (_command _args) t))))
            (let ((gmacs-command-filter-functions filter))
              (dolist (text (list form "("))
                (setq seq (1+ seq))
                (gmacs-test-settings--send conn (list :type "eval" :form text
                                                      :seq seq))
                (let ((reply (gmacs-test-settings--reply conn seq)))
                  (ert-info ((format "Beginner eval %S, filter %S" text
                                     (and filter t)))
                    (should (equal "error" (plist-get reply :type)))
                    (should (equal "advanced-only" (plist-get reply :code)))
                    (should-not gmacs-test-settings--eval-canary)))))))
        (ert-info ("Advanced still consults the filter, with eval and the form")
          (set-default 'gmacs-advanced-mode t)
          (let* ((seen nil)
                 (gmacs-command-filter-functions
                  (list (lambda (command args)
                          (push (list command args) seen)
                          (not (eq command 'eval))))))
            (gmacs-test-settings--send conn (list :type "eval" :form form
                                                  :seq 49))
            (let ((reply (gmacs-test-settings--reply conn 49)))
              (should (equal "error" (plist-get reply :type)))
              (should (equal "command-denied" (plist-get reply :code)))
              (should-not gmacs-test-settings--eval-canary)
              (should (member (list 'eval (list form)) seen)))))
        (ert-info ("control: the same message runs in Advanced")
          (let ((gmacs-command-filter-functions
                 (list (lambda (_command _args) t))))
            (gmacs-test-settings--send conn (list :type "eval" :form form
                                                  :seq 50))
            (let ((reply (gmacs-test-settings--reply conn 50)))
              (should (equal "eval-result" (plist-get reply :type)))
              (should (eq 'evaluated gmacs-test-settings--eval-canary)))))))))

(defun gmacs-test-settings--node-ids (view)
  "Return the :id of every node in VIEW, via `gmacs-node-walk'."
  (let ((ids nil))
    (gmacs-test-call 'gmacs-node-walk view
                     (lambda (node _depth)
                       (push (plist-get node :id) ids)))
    (nreverse ids)))

(defun gmacs-test-settings--action-ids (actions)
  "Return the :id of every action in the vector ACTIONS."
  (mapcar (lambda (action) (plist-get action :id)) actions))

(defun gmacs-test-settings--raw-labels (actions)
  "Return (ID . LABEL) for every action in ACTIONS labelled by its raw name."
  (delq nil
        (mapcar (lambda (action)
                  (let ((id (plist-get action :id))
                        (label (plist-get action :label)))
                    (when (or (not (stringp label))
                              (and (string-match-p "-" id)
                                   (equal label id))
                              (let ((case-fold-search nil))
                                (string-match-p
                                 gmacs-test-settings--raw-command-regexp
                                 label)))
                      (cons id label))))
                actions)))

(defun gmacs-test-settings--check-additive (fixture)
  "Assert Advanced is strictly additive over Beginner for FIXTURE's buffer."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-node-walk
                          'gmacs-actions-palette)
  (gmacs-test-settings--with-sandbox _env
    (gmacs-test-with-fixture fixture
      (let (beginner advanced palette-b palette-a)
        (set-default 'gmacs-advanced-mode nil)
        (setq beginner (gmacs-test-extract (current-buffer))
              palette-b (gmacs-test-call 'gmacs-actions-palette
                                         (current-buffer)))
        (set-default 'gmacs-advanced-mode t)
        (setq advanced (gmacs-test-extract (current-buffer))
              palette-a (gmacs-test-call 'gmacs-actions-palette
                                         (current-buffer)))
        (let ((actions-b (plist-get beginner :actions))
              (actions-a (plist-get advanced :actions)))
          (ert-info ("the Beginner model offers actions at all")
            (should (> (length actions-b) 0)))
          (ert-info ("mode never changes classification (API.org 5.5)")
            (should (equal (gmacs-test-model-category beginner)
                           (gmacs-test-model-category advanced)))
            (should (equal (plist-get (plist-get beginner :buffer) :extractor)
                           (plist-get (plist-get advanced :buffer)
                                      :extractor))))
          (ert-info ("Beginner model actions are a subset of Advanced's")
            (should-not (seq-difference
                         (gmacs-test-settings--action-ids actions-b)
                         (gmacs-test-settings--action-ids actions-a))))
          (ert-info ("Beginner palette is a subset of Advanced's")
            (should-not (seq-difference
                         (gmacs-test-settings--action-ids palette-b)
                         (gmacs-test-settings--action-ids palette-a))))
          (ert-info ("Beginner view nodes are a subset of Advanced's")
            (should-not (seq-difference
                         (gmacs-test-settings--node-ids
                          (plist-get beginner :view))
                         (gmacs-test-settings--node-ids
                          (plist-get advanced :view)))))
          (ert-info ("no raw command name labels an action in Beginner")
            (should-not (gmacs-test-settings--raw-labels actions-b))
            (should-not (gmacs-test-settings--raw-labels palette-b))))))))

(ert-deftest gmacs-test-settings-advanced-is-additive-org ()
  "Advanced only adds to the Beginner model of an org buffer.
DESIGN.org 7: Advanced reveals more and never rearranges; API.org 10.6:
Beginner labels are never raw command names."
  (gmacs-test-settings--check-additive "org-basic"))

(ert-deftest gmacs-test-settings-advanced-is-additive-elisp ()
  "Advanced only adds to the Beginner model of an elisp buffer.
DESIGN.org 7 and API.org 10.6, as for the org fixture."
  (gmacs-test-settings--check-additive "elisp-source"))

(defun gmacs-test-settings-frobnicate-widget ()
  "A command no curated list names, for the Beginner label test."
  (interactive)
  nil)

(ert-deftest gmacs-test-settings-beginner-label-is-not-raw-symbol ()
  "An uncurated command is labelled in plain words in Beginner.
API.org 10.6: the label is the command name with hyphens turned to spaces
and capitalised, never the raw symbol, in Beginner mode."
  (gmacs-test-require-api 'gmacs-actions-describe-command)
  (gmacs-test-settings--with-sandbox _env
    (set-default 'gmacs-advanced-mode nil)
    (let ((label (plist-get (gmacs-test-call
                             'gmacs-actions-describe-command
                             'gmacs-test-settings-frobnicate-widget)
                            :label)))
      (should (stringp label))
      (should-not (string-match-p "-" label))
      (should (equal "gmacs-test-settings-frobnicate-widget"
                     (replace-regexp-in-string " " "-" (downcase label))))
      (should (let ((case-fold-search nil))
                (string-match-p "\\`[A-Z]" label))))))

(defun gmacs-test-settings--asset (name)
  "Return the text of the package asset NAME, failing loudly if absent."
  (let ((file (gmacs-test-package-file (concat "assets/" name))))
    (unless (file-readable-p file)
      (error "Gmacs API missing: assets/%s" name))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file))
      (buffer-string))))

(defun gmacs-test-settings--strip-css-comments (css)
  "Return CSS with every /* ... */ comment removed."
  (replace-regexp-in-string "/\\*\\(?:[^*]\\|\\*+[^*/]\\)*\\*+/" "" css t t))

(defun gmacs-test-settings--element-classes (html id)
  "Return the class list of the element with id ID in HTML, or :absent."
  (if (string-match (format "<[a-z]+\\([^>]*\\bid=\"%s\"[^>]*\\)>"
                            (regexp-quote id))
                    html)
      (let ((attrs (match-string 1 html)))
        (if (string-match "\\bclass=\"\\([^\"]*\\)\"" attrs)
            (split-string (match-string 1 attrs) "[ \t\n]+" t)
          nil))
    :absent))

(ert-deftest gmacs-test-settings-advanced-surfaces-hidden-in-beginner ()
  "The Advanced-only surfaces start hidden and stay hidden in Beginner.
API.org 8.1 marks the inspector and the evaluator Advanced only; 8.2
requires `.gmacs-advanced' on them, `data-gmacs-mode=\"beginner\"' on the
served page, and a CSS rule hiding `.gmacs-advanced' in Beginner."
  (let ((html (gmacs-test-settings--asset "index.html"))
        (css (gmacs-test-settings--strip-css-comments
              (gmacs-test-settings--asset "gmacs.css"))))
    (ert-info ("the page starts in Beginner")
      (should (string-match-p
               "<html\\b[^>]*\\bdata-gmacs-mode=\"beginner\"" html)))
    (dolist (id '("gmacs-inspector" "gmacs-eval"))
      (ert-info ((format "#%s carries gmacs-advanced" id))
        (should (member "gmacs-advanced"
                        (let ((classes (gmacs-test-settings--element-classes
                                        html id)))
                          (if (eq classes :absent) nil classes))))))
    (ert-info ("CSS hides .gmacs-advanced in Beginner")
      (should
       (string-match-p
        (concat "\\[data-gmacs-mode=\"beginner\"\\][ \t\n]+\\.gmacs-advanced"
                "[ \t\n]*\\(?:,[^{]*\\)?{[^}]*display[ \t\n]*:[ \t\n]*none")
        css)))))

;;;; Values that fail the schema

(defconst gmacs-test-settings--invalid-values
  '((gmacs-advanced-mode "yes")
    (gmacs-advanced-mode 1)
    (gmacs-theme purple)
    (gmacs-theme "purple")
    (gmacs-theme 7)
    (gmacs-export-directory "")
    (gmacs-export-directory "relative/folder")
    (gmacs-export-directory 42)
    (gmacs-export-directory "/tmp/with\nnewline")
    (gmacs-confirm-destructive "no")
    (gmacs-debug 0)
    (gmacs-render-idle "fast")
    (gmacs-render-idle -1.0)
    (gmacs-render-idle 0)
    (gmacs-render-margin -1)
    (gmacs-render-margin 1.5)
    (gmacs-render-margin "4000")
    (gmacs-render-margin nil)
    (gmacs-render-span 0)
    (gmacs-render-span 1.0e+INF)
    (gmacs-patch-max-ops -5)
    (gmacs-fontify-timeout 0)
    (gmacs-imenu-timeout "soon")
    (gmacs-palette-max-results 0)
    (gmacs-palette-max-results 1000000000))
  "Pairs (SETTING VALUE) where VALUE is outside what SETTING accepts.
Each is outside the `:type' its `defcustom' declares and outside the
type and choices `gmacs-settings-schema' reports for it.")

(ert-deftest gmacs-test-settings-set-and-save-reject-invalid-values ()
  "A value that fails a setting's schema is refused and changes nothing.
`gmacs-settings-set' and `gmacs-settings-save' both signal `gmacs-error'
\(API.org 9.2) for every pair in the table.  The setting keeps its
value, its Custom saved state is not touched, `gmacs-custom-file' is not
created, and the init file is untouched."
  (gmacs-test-require-api 'gmacs-settings-set 'gmacs-settings-save)
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom)))
      (pcase-dolist (`(,symbol ,value) gmacs-test-settings--invalid-values)
        (let ((before (default-value symbol))
              (saved (get symbol 'saved-value)))
          (dolist (function '(gmacs-settings-set gmacs-settings-save))
            (ert-info ((format "%s %s %S" function symbol value))
              (should-error (gmacs-test-call function symbol value)
                            :type 'gmacs-error)
              (should (equal before (default-value symbol)))
              (should (equal before (gmacs-test-call 'gmacs-settings-get
                                                     symbol)))
              (should (equal saved (get symbol 'saved-value)))
              (should-not (file-exists-p custom))))))
      (ert-info ("a symbol that is not a Gmacs option is refused too")
        (dolist (function '(gmacs-settings-set gmacs-settings-save))
          (should-error (gmacs-test-call function 'fill-column 20)
                        :type 'gmacs-error)
          (should-error (gmacs-test-call function 'custom-file "/tmp/x.el")
                        :type 'gmacs-error)))
      (should-not (file-exists-p custom))
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-rejected-save-leaves-the-file-alone ()
  "A refused save does not rewrite an existing `gmacs-custom-file'.
After one good save, every invalid pair is offered to
`gmacs-settings-save'; the file keeps its exact bytes and modification
time, still holds the good value, and no temporary or backup file is
left beside it."
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom)))
      (gmacs-test-call 'gmacs-settings-save 'gmacs-render-margin 4321)
      (let ((bytes (gmacs-test-settings--file-string custom))
            (mtime (gmacs-test-settings--mtime custom)))
        (should bytes)
        (pcase-dolist (`(,symbol ,value) gmacs-test-settings--invalid-values)
          (ert-info ((format "%s %S" symbol value))
            (should-error (gmacs-test-call 'gmacs-settings-save symbol value)
                          :type 'gmacs-error)))
        (should (equal bytes (gmacs-test-settings--file-string custom)))
        (should (time-equal-p mtime (gmacs-test-settings--mtime custom)))
        (should (equal 4321 (gmacs-test-call 'gmacs-settings-get
                                             'gmacs-render-margin)))
        (should (equal '("gmacs-settings.el")
                       (gmacs-test-settings--files-in (plist-get env :conf))))
        (should-not (gmacs-test-settings--visiting-buffers custom)))
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-load-discards-invalid-saved-values ()
  "A hand-edited settings file cannot plant a value the schema refuses.
`gmacs-custom-file' is a file a person can edit.  Loading one that holds
two invalid values and one valid value applies the valid one and leaves
each invalid setting at its default; the next save then writes a file
without the invalid values, and a reload of that file agrees."
  (gmacs-test-require-api 'gmacs-settings-load)
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom))
          (default-theme (eval (car (get 'gmacs-theme 'standard-value)) t))
          (default-margin (eval (car (get 'gmacs-render-margin
                                          'standard-value))
                                t)))
      (with-temp-file custom
        (insert "(custom-set-variables\n"
                " '(gmacs-theme 'purple)\n"
                " '(gmacs-render-margin -5)\n"
                " '(gmacs-render-span 23456))\n"))
      (should (eq t (gmacs-test-call 'gmacs-settings-load)))
      (should (equal 23456 (gmacs-test-call 'gmacs-settings-get
                                            'gmacs-render-span)))
      (should (equal default-theme (gmacs-test-call 'gmacs-settings-get
                                                    'gmacs-theme)))
      (should (equal default-margin (gmacs-test-call 'gmacs-settings-get
                                                     'gmacs-render-margin)))
      (gmacs-test-call 'gmacs-settings-save 'gmacs-patch-max-ops 321)
      (ert-info ("the rewritten file keeps the valid, drops the invalid")
        (should (equal '(t . 23456) (gmacs-test-settings--saved-value
                                     custom 'gmacs-render-span)))
        (should (equal '(t . 321) (gmacs-test-settings--saved-value
                                   custom 'gmacs-patch-max-ops)))
        (should-not (gmacs-test-settings--saved-value custom 'gmacs-theme))
        (should-not (gmacs-test-settings--saved-value
                     custom 'gmacs-render-margin)))
      (ert-info ("and survives a reload")
        (set-default 'gmacs-patch-max-ops 17)
        (set-default 'gmacs-render-span 18)
        (should (eq t (gmacs-test-call 'gmacs-settings-load)))
        (should (equal 321 (gmacs-test-call 'gmacs-settings-get
                                            'gmacs-patch-max-ops)))
        (should (equal 23456 (gmacs-test-call 'gmacs-settings-get
                                              'gmacs-render-span))))
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-several-saves-survive-a-reload ()
  "Every saved setting, of every kind, comes back from the file.
A boolean, a choice, a string, an integer and a float are saved one
after the other into the same file, forgotten, and reloaded: each save
keeps the earlier ones, and the values come back with their types."
  (gmacs-test-require-api 'gmacs-settings-load)
  (gmacs-test-settings--with-sandbox env
    (let* ((custom (plist-get env :custom))
           (folder (file-name-as-directory
                    (expand-file-name "exports-é" (plist-get env :root))))
           (wanted `((gmacs-advanced-mode . t)
                     (gmacs-theme . dark)
                     (gmacs-export-directory . ,folder)
                     (gmacs-render-margin . 4321)
                     (gmacs-render-idle . 0.25))))
      (pcase-dolist (`(,symbol . ,value) wanted)
        (gmacs-test-call 'gmacs-settings-save symbol value))
      (pcase-dolist (`(,symbol . ,value) wanted)
        (ert-info ((format "%s in the file" symbol))
          (should (equal (cons t value)
                         (gmacs-test-settings--saved-value custom symbol)))))
      ;; Forget everything, as a new Emacs session would have.
      (pcase-dolist (`(,symbol . ,_) wanted)
        (set-default symbol (eval (car (get symbol 'standard-value)) t))
        (put symbol 'saved-value nil)
        (put symbol 'customized-value nil))
      (should-not (eq t (default-value 'gmacs-advanced-mode)))
      (should (eq t (gmacs-test-call 'gmacs-settings-load)))
      (pcase-dolist (`(,symbol . ,value) wanted)
        (ert-info ((format "%s after the reload" symbol))
          ;; The sandbox let-binds `gmacs-export-directory', and loading
          ;; a Custom file sets the value outside any `let', which is
          ;; where a real session keeps it.
          (should (equal value
                         (if (eq symbol 'gmacs-export-directory)
                             (default-toplevel-value symbol)
                           (gmacs-test-call 'gmacs-settings-get symbol))))))
      (should (equal '("gmacs-settings.el")
                     (gmacs-test-settings--files-in (plist-get env :conf))))
      (should (equal '("init.el")
                     (gmacs-test-settings--files-in (plist-get env :home))))
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-set-setting-refuses-text-for-a-number ()
  "`set-setting' with text where a number belongs is refused, not read as 0.
`gmacs-settings-save' refuses the string \"many\" for an integer
setting.  The same value arriving in a `set-setting' message must be
refused as well: turning it into a number first (`string-to-number'
gives 0 for any text) would save a value the user never chose.  The
setting keeps its value and nothing is written."
  (gmacs-test-require-api 'gmacs-settings-schema)
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom))
          (margin (default-value 'gmacs-render-margin))
          (idle (default-value 'gmacs-render-idle)))
      (ert-info ("precondition: the settings layer refuses these values")
        (should-error (gmacs-test-call 'gmacs-settings-save
                                       'gmacs-render-margin "many")
                      :type 'gmacs-error)
        (should-error (gmacs-test-call 'gmacs-settings-save
                                       'gmacs-render-idle "soon")
                      :type 'gmacs-error))
      (gmacs-test-settings--with-clients (conns 1)
        (let ((conn (car conns))
              (seq 60))
          (pcase-dolist (`(,name ,value)
                         '(("gmacs-render-margin" "many")
                           ("gmacs-render-margin" "")
                           ("gmacs-render-margin" "12 monkeys")
                           ("gmacs-render-idle" "soon")))
            (setq seq (1+ seq))
            (gmacs-test-settings--send
             conn (list :type "set-setting" :name name :value value :seq seq))
            (let ((reply (gmacs-test-settings--reply conn seq)))
              (ert-info ((format "set-setting %s %S" name value))
                (should (equal "error" (plist-get reply :type)))
                (should-not (eq t (plist-get reply :fatal)))
                (should (equal margin (default-value 'gmacs-render-margin)))
                (should (equal idle (default-value 'gmacs-render-idle)))
                (should-not (file-exists-p custom)))))))
      (gmacs-test-settings--should-not-touch-init env))))

(ert-deftest gmacs-test-settings-set-setting-refuses-invalid-values ()
  "`set-setting' with a value outside the schema is an error, not a save.
The name is in the schema, so this is not \"unknown-setting\"; the value
is what fails.  The reply is a non-fatal `error' echoing the seq, the
setting keeps its value, nothing is written, and the connection still
works afterwards: a valid `set-setting' on it is accepted and saved."
  (gmacs-test-require-api 'gmacs-settings-schema)
  (gmacs-test-settings--with-sandbox env
    (let ((custom (plist-get env :custom))
          (theme (default-value 'gmacs-theme))
          (margin (default-value 'gmacs-render-margin)))
      (gmacs-test-settings--with-clients (conns 1)
        (let ((conn (car conns))
              (seq 40))
          (pcase-dolist (`(,name ,value)
                         '(("gmacs-theme" "purple")
                           ("gmacs-theme" 3)
                           ("gmacs-render-margin" -1)
                           ("gmacs-render-margin" 1.5)
                           ("gmacs-export-directory" "relative/folder")))
            (setq seq (1+ seq))
            (gmacs-test-settings--send
             conn (list :type "set-setting" :name name :value value :seq seq))
            (let ((reply (gmacs-test-settings--reply conn seq)))
              (ert-info ((format "set-setting %s %S" name value))
                (should (equal "error" (plist-get reply :type)))
                (should (stringp (plist-get reply :code)))
                (should-not (equal "unknown-setting" (plist-get reply :code)))
                (should-not (eq t (plist-get reply :fatal)))
                (should (equal theme (default-value 'gmacs-theme)))
                (should (equal margin (default-value 'gmacs-render-margin)))
                (should-not (file-exists-p custom)))))
          (ert-info ("the connection survives and a valid value is saved")
            (setq seq (1+ seq))
            (gmacs-test-settings--send
             conn (list :type "set-setting" :name "gmacs-render-margin"
                        :value 4321 :seq seq))
            (should (equal "settings"
                           (plist-get (gmacs-test-settings--reply conn seq)
                                      :type)))
            (should (equal 4321 (default-value 'gmacs-render-margin)))
            (should (equal '(t . 4321)
                           (gmacs-test-settings--saved-value
                            custom 'gmacs-render-margin))))))
      (gmacs-test-settings--should-not-leak-custom-file)
      (gmacs-test-settings--should-not-touch-init env))))

(provide 'gmacs-test-settings)

;;; gmacs-test-settings.el ends here
