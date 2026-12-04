;;; gmacs-test-helper.el --- Fixtures, adapters and macros for the Gmacs suite  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Shared machinery for every Gmacs test file.  It defines no tests.
;;
;; Four things live here:
;;
;; 1. Locations.  `gmacs-test-dir', `gmacs-test-fixtures-dir',
;;    `gmacs-test-expected-dir' and `gmacs-test-package-root', the
;;    directory the package under test is loaded from.  The root defaults
;;    to the worktree (the parent of test/) and is overridden by a
;;    `setq' of `gmacs-test-package-root' or by the environment variable
;;    GMACS_PACKAGE_ROOT; see `gmacs-test-resolve-package-root'.
;;
;; 2. The adapter layer.  Tests never call the package directly.  They
;;    call `gmacs-test-extract', `gmacs-test-model-text' and friends, each
;;    of which resolves the API.org name through `gmacs-test-call' and
;;    signals (error "Gmacs API missing: SYMBOL") when it is unbound, so a
;;    module that has not landed makes its tests FAIL with a clear message
;;    rather than error obscurely.  If API.org renames something, it is
;;    fixed here, in `gmacs-test-adapters', and nowhere else.
;;
;;    This file must never define a symbol API.org assigns to the
;;    package.  A helper that defined `gmacs-model-text' would silently
;;    shadow the real one and the suite would lie.  Only the
;;    `gmacs-test-' and `gmacs-test--' prefixes (and `gmacs-run-tests')
;;    belong to the tests.
;;
;; 3. Fixtures.  A fixture is test/fixtures/NAME.eld, one readable plist:
;;
;;      (:name STR :major-mode SYM :text PROPERTIZED-STRING
;;       :locals ((VAR . VAL) ...) :imenu INDEX :process-p BOOL :point INT
;;       :features (FEATURE ...) :run-mode BOOL :captured "YYYY-MM-DD")
;;
;;    `gmacs-test-with-fixture' replays one into a fresh buffer;
;;    gmacs-test-capture.el records one from a live buffer.
;;
;; 4. Model utilities: `gmacs-test-schema-model' (golden JSON to plist),
;;    `gmacs-test-model-shape' (projection for golden comparison),
;;    `gmacs-test-expected', and the TESTING.org section 4 fixture table
;;    `gmacs-test-fixture-table'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)

(defvar browse-url-browser-function)
(defvar browse-url-secondary-browser-function)
(defvar server-process)
(defvar server-clients)

;;;; Locations

(defvar gmacs-test-dir nil
  "Absolute directory of the Gmacs test suite, with a trailing slash.
Recomputed every time this file is loaded, so a long-lived daemon that
loads the suite from a different worktree follows it.")
(setq gmacs-test-dir
      (file-name-directory
       (expand-file-name (or (macroexp-file-name) default-directory))))

(defvar gmacs-test-fixtures-dir nil
  "Directory holding the fixture corpus, test/fixtures/*.eld.
Let-bind it to point fixture loading and capture somewhere else, as the
harness self-tests do with a temporary directory.")
(setq gmacs-test-fixtures-dir (expand-file-name "fixtures/" gmacs-test-dir))

(defvar gmacs-test-expected-dir nil
  "Directory holding the hand-reviewed golden models, test/expected/*.json.")
(setq gmacs-test-expected-dir (expand-file-name "expected/" gmacs-test-dir))

(defvar gmacs-test-package-root nil
  "Directory the Gmacs package under test is loaded from.
Defaults to the worktree root, the parent of test/.  To test another
checkout, `setq' this before loading run-tests.el, or start the daemon
with the environment variable GMACS_PACKAGE_ROOT set.  An explicit value
set here wins over the environment variable.")

(defvar gmacs-test--default-package-root nil
  "The root `gmacs-test-resolve-package-root' computed by default last time.
Kept so that a value the user `setq'd can be told apart from a value this
file computed itself.")

(defun gmacs-test-worktree-root ()
  "Return the directory containing test/, with a trailing slash."
  (file-name-as-directory (expand-file-name ".." gmacs-test-dir)))

(defun gmacs-test-resolve-package-root ()
  "Compute, store and return `gmacs-test-package-root'.
Precedence: a value the user set explicitly, then the environment variable
GMACS_PACKAGE_ROOT, then the worktree root.  The result is an absolute
directory name with a trailing slash."
  (let* ((explicit (and gmacs-test-package-root
                        (not (equal gmacs-test-package-root
                                    gmacs-test--default-package-root))
                        gmacs-test-package-root))
         (env (getenv "GMACS_PACKAGE_ROOT"))
         (root (file-name-as-directory
                (expand-file-name
                 (cond (explicit)
                       ((and env (not (string-empty-p env))) env)
                       (t (gmacs-test-worktree-root)))))))
    (unless explicit
      (setq gmacs-test--default-package-root root))
    (setq gmacs-test-package-root root)))

(defun gmacs-test-package-file (name)
  "Return the absolute name of NAME inside the package root."
  (expand-file-name name (or gmacs-test-package-root
                             (gmacs-test-resolve-package-root))))

(defun gmacs-test-package-source-files ()
  "Return the absolute names of every gmacs*.el in the package root, sorted."
  (let ((root (or gmacs-test-package-root (gmacs-test-resolve-package-root))))
    (and (file-directory-p root)
         (sort (seq-remove
                (lambda (file)
                  (string-prefix-p ".#" (file-name-nondirectory file)))
                (directory-files root t "\\`gmacs[^/]*\\.el\\'"))
               #'string<))))

;;;; The adapter layer

(defun gmacs-test-api (symbol)
  "Return SYMBOL when it names a function, else fail loudly.
The failure is (error \"Gmacs API missing: SYMBOL\"), which is how a test
that needs a module that has not landed yet FAILS rather than errors
obscurely."
  (unless (fboundp symbol)
    (error "Gmacs API missing: %s" symbol))
  symbol)

(defun gmacs-test-call (symbol &rest args)
  "Call the package function SYMBOL with ARGS, failing loudly if unbound."
  (apply (gmacs-test-api symbol) args))

(defun gmacs-test-require-api (&rest symbols)
  "Fail loudly, naming every one of SYMBOLS that is not a function.
Returns t when all are bound."
  (let ((missing (seq-remove #'fboundp symbols)))
    (when missing
      (error "Gmacs API missing: %s"
             (mapconcat #'symbol-name missing ", ")))
    t))

(defun gmacs-test-extract (buffer &optional region)
  "Adapter for `gmacs-extract' (API.org 5.7) on BUFFER and REGION."
  (if region
      (gmacs-test-call 'gmacs-extract buffer region)
    (gmacs-test-call 'gmacs-extract buffer)))

(defun gmacs-test-server-start ()
  "Adapter for `gmacs-server-start' (API.org 10.3).
This is the programmatic start: it binds both listeners and never calls
`browse-url'.  Use `gmacs-test-with-server' rather than calling it bare."
  (gmacs-test-call 'gmacs-server-start))

(defun gmacs-test-server-stop ()
  "Adapter for `gmacs-server-stop' (API.org 10.3)."
  (gmacs-test-call 'gmacs-server-stop))

(defun gmacs-test-server-http-port ()
  "Adapter for `gmacs-server-http-port' (API.org 6.1)."
  (gmacs-test-call 'gmacs-server-http-port))

(defun gmacs-test-server-ws-port ()
  "Adapter for `gmacs-server-ws-port' (API.org 6.1)."
  (gmacs-test-call 'gmacs-server-ws-port))

(defun gmacs-test-server-token ()
  "Adapter for `gmacs-server-token' (API.org 6.6)."
  (gmacs-test-call 'gmacs-server-token))

(defun gmacs-test-server-asset-directory ()
  "Adapter for `gmacs-server-asset-directory' (API.org 6.2)."
  (gmacs-test-call 'gmacs-server-asset-directory))

(defun gmacs-test-server-loopback-peer-p (process)
  "Adapter for `gmacs-server-loopback-peer-p' (API.org 6.2) on PROCESS."
  (gmacs-test-call 'gmacs-server-loopback-peer-p process))

(defun gmacs-test-model-text (model)
  "Adapter for `gmacs-model-text' (API.org 4.8) on MODEL."
  (gmacs-test-call 'gmacs-model-text model))

(defun gmacs-test-text-normalize (string)
  "Adapter for `gmacs-text-normalize' (API.org 4.8) on STRING."
  (gmacs-test-call 'gmacs-text-normalize string))

(defun gmacs-test-model-region (model)
  "Adapter for `gmacs-model-region' (API.org 4.7) on MODEL."
  (gmacs-test-call 'gmacs-model-region model))

(defun gmacs-test-model-opaque-ranges (model)
  "Adapter for `gmacs-model-opaque-ranges' (API.org 4.8) on MODEL."
  (gmacs-test-call 'gmacs-model-opaque-ranges model))

(defun gmacs-test-model-category (model)
  "Adapter for `gmacs-model-category' (API.org 4.7) on MODEL."
  (gmacs-test-call 'gmacs-model-category model))

(defun gmacs-test-model-confidence (model)
  "Adapter for `gmacs-model-confidence' (API.org 4.7) on MODEL."
  (gmacs-test-call 'gmacs-model-confidence model))

(defun gmacs-test-json-decode (string)
  "Adapter for `gmacs-json-decode' (API.org 3.3) on STRING."
  (gmacs-test-call 'gmacs-json-decode string))

(defun gmacs-test-json-encode (value)
  "Adapter for `gmacs-json-encode' (API.org 3.3) on VALUE."
  (gmacs-test-call 'gmacs-json-encode value))

(defconst gmacs-test-adapters
  '((gmacs-test-extract                . gmacs-extract)
    (gmacs-test-server-start           . gmacs-server-start)
    (gmacs-test-server-stop            . gmacs-server-stop)
    (gmacs-test-server-http-port       . gmacs-server-http-port)
    (gmacs-test-server-ws-port         . gmacs-server-ws-port)
    (gmacs-test-server-token           . gmacs-server-token)
    (gmacs-test-server-asset-directory . gmacs-server-asset-directory)
    (gmacs-test-server-loopback-peer-p . gmacs-server-loopback-peer-p)
    (gmacs-test-model-text             . gmacs-model-text)
    (gmacs-test-text-normalize         . gmacs-text-normalize)
    (gmacs-test-model-region           . gmacs-model-region)
    (gmacs-test-model-opaque-ranges    . gmacs-model-opaque-ranges)
    (gmacs-test-model-category         . gmacs-model-category)
    (gmacs-test-model-confidence       . gmacs-model-confidence)
    (gmacs-test-json-decode            . gmacs-json-decode)
    (gmacs-test-json-encode            . gmacs-json-encode))
  "Every adapter and the API.org function it stands for.
This alist is the single place a package rename is absorbed.")

;;;; Processes and the server

(defun gmacs-test--emacs-server-process-p (process)
  "Return non-nil when PROCESS belongs to the Emacs server itself.
The daemon's own server socket is named after `server-name', which for a
throwaway test daemon may well start with \"gmacs\"."
  (or (and (boundp 'server-process) (eq process server-process))
      (and (boundp 'server-clients) (memq process server-clients))))

(defun gmacs-test--gmacs-callback-p (value)
  "Return non-nil when VALUE is a symbol whose name starts with \"gmacs\"."
  (and (symbolp value) value
       (string-prefix-p "gmacs" (symbol-name value))))

(defun gmacs-test--gmacs-websocket-listener-p (process)
  "Return non-nil when PROCESS is a `websocket-server' listener Gmacs made.
`websocket-server' passes its keyword plist to `make-network-process', so
the listener's process plist carries the :on-open and friends that the
package supplied (API.org 6.3)."
  (and (eq (process-type process) 'network)
       (ignore-errors (process-contact process :server))
       (seq-some (lambda (key)
                   (gmacs-test--gmacs-callback-p (process-get process key)))
                 '(:on-open :on-message :on-close :on-error))))

(defun gmacs-test--gmacs-websocket-connection-p (process)
  "Return non-nil when PROCESS is a connection accepted by a Gmacs websocket.
The websocket package stores the websocket object under :websocket on the
client process, and the websocket remembers its server listener."
  (let ((ws (process-get process :websocket)))
    (and ws
         (fboundp 'websocket-server-conn)
         (let ((server (ignore-errors (funcall 'websocket-server-conn ws))))
           (and (processp server)
                (gmacs-test--gmacs-websocket-listener-p server))))))

(defun gmacs-test--listener-processes ()
  "Return every live Gmacs listener or connection process.
That is every process whose name starts with \"gmacs\" (the HTTP listener
\"gmacs-http\", its accepted connections, and anything else the package or
these tests create), plus the `websocket-server' listener the package
created and the connections it accepted.  The Emacs server's own processes
are excluded even when `server-name' happens to start with \"gmacs\"."
  (seq-filter
   (lambda (process)
     (and (not (gmacs-test--emacs-server-process-p process))
          (or (string-prefix-p "gmacs" (process-name process))
              (gmacs-test--gmacs-websocket-listener-p process)
              (gmacs-test--gmacs-websocket-connection-p process))))
   (process-list)))

(defun gmacs-test--server-running-p ()
  "Return non-nil when the package reports a running server."
  (and (fboundp 'gmacs-server-running-p)
       (ignore-errors (funcall 'gmacs-server-running-p))))

(defun gmacs-test--call-with-server (fn)
  "Start a Gmacs server, call FN, and always stop the server afterwards.
`user-emacs-directory' is bound to a fresh temporary directory for the
whole run, so the session registry (API.org 10.11) is written there and
never under the real ~/.emacs.d/gmacs.  `browse-url' is neutralised.  A
server that is already running is refused rather than stopped, because it
would belong to the user."
  (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-stop)
  (when (gmacs-test--server-running-p)
    (error "A Gmacs server is already running in this Emacs; refusing to \
start or stop it from the test suite"))
  (let* ((sandbox (file-name-as-directory
                   (make-temp-file "gmacs-test-home-" t)))
         (user-emacs-directory sandbox)
         (browse-url-browser-function #'ignore)
         (browse-url-secondary-browser-function #'ignore))
    (unwind-protect
        (progn
          (gmacs-test-server-start)
          (funcall fn))
      (unwind-protect
          (gmacs-test-server-stop)
        (delete-directory sandbox t)))))

(defmacro gmacs-test-with-server (&rest body)
  "Run BODY with a real Gmacs server started through the adapter.
The server is always stopped in `unwind-protect', and its session registry
is confined to a temporary `user-emacs-directory'."
  (declare (indent 0) (debug t))
  `(gmacs-test--call-with-server (lambda () ,@body)))

;;;; Plain data

(defun gmacs-test--plain-symbol-p (value)
  "Return non-nil when VALUE is a symbol that reads back as itself."
  (and (symbolp value)
       (or (null value)
           (eq value (intern-soft (symbol-name value))))))

(defun gmacs-test--plain-string-p (string depth)
  "Return non-nil when STRING's text properties are all plain data.
DEPTH is the current nesting depth."
  (seq-every-p (lambda (interval)
                 (gmacs-test-plain-data-p (nth 2 interval) (1+ depth)))
               (object-intervals string)))

(defun gmacs-test-plain-data-p (value &optional depth)
  "Return non-nil when VALUE survives `prin1' and `read' unchanged.
Plain data is nil, interned symbols, numbers, strings whose properties
are plain, and conses and vectors of plain data.  Markers, overlays,
buffers, processes, records (so EIEIO objects and cl structs), closures,
byte-code, char-tables, hash tables and uninterned symbols are not.
DEPTH bounds the recursion, which also rejects circular structure."
  (let ((depth (or depth 0)))
    (cond
     ((> depth 100) nil)
     ((numberp value) t)
     ((symbolp value) (gmacs-test--plain-symbol-p value))
     ((stringp value) (gmacs-test--plain-string-p value depth))
     ((proper-list-p value)
      (seq-every-p (lambda (x) (gmacs-test-plain-data-p x (1+ depth)))
                   value))
     ((consp value)
      (and (gmacs-test-plain-data-p (car value) (1+ depth))
           (gmacs-test-plain-data-p (cdr value) (1+ depth))))
     ((and (vectorp value) (not (recordp value)))
      (seq-every-p (lambda (x) (gmacs-test-plain-data-p x (1+ depth)))
                   value))
     (t nil))))

;;;; Privacy

(defun gmacs-test--host-short-name ()
  "Return the short host name of this machine, or nil."
  (let ((name (ignore-errors (system-name))))
    (and (stringp name)
         (car (split-string name "\\." t)))))

(defun gmacs-test-privacy-violations (string)
  "Return the names of the privacy rules STRING breaks, or nil.
Only rule names are returned, never the matching text, so a failure
message cannot itself leak what it found.  Checked: home and volume
paths, macOS temporary folders, this user's login and full name, this
machine's host name, and any e-mail address outside example.invalid,
example.com, example.org or example.net."
  (let ((case-fold-search nil)
        (rules nil)
        (login (ignore-errors (user-login-name)))
        (full (ignore-errors (user-full-name)))
        (host (gmacs-test--host-short-name)))
    (when (string-match-p "/Users/\\|/Volumes/\\|/home/[a-z]" string)
      (push "home-or-volume-path" rules))
    (when (string-match-p "/private/var/folders/\\|/var/folders/" string)
      (push "macos-temp-path" rules))
    (when (and (stringp login) (>= (length login) 4)
               (string-match-p (regexp-quote login) string))
      (push "login-name" rules))
    (when (and (stringp full) (>= (length full) 4)
               (not (equal full "Gmacs Test"))
               (string-match-p (regexp-quote full) string))
      (push "full-name" rules))
    (when (and (stringp host) (>= (length host) 4)
               (not (member (downcase host) '("localhost" "example")))
               (let ((case-fold-search t))
                 (string-match-p (concat "\\b" (regexp-quote host) "\\b")
                                 string)))
      (push "host-name" rules))
    (let ((start 0))
      (while (string-match
              "[A-Za-z0-9._%+-]+@\\([A-Za-z0-9-]+\\(?:\\.[A-Za-z0-9-]+\\)+\\)"
              string start)
        (unless (string-match-p
                 "\\`example\\.\\(invalid\\|com\\|org\\|net\\)\\'"
                 (downcase (match-string 1 string)))
          (cl-pushnew "email-address" rules :test #'equal))
        (setq start (match-end 0))))
    (nreverse rules)))

;;;; Fixtures

(defconst gmacs-test-fixture-keys
  '(:name :major-mode :text :locals :imenu :process-p :point :features
          :run-mode :captured)
  "Every key a fixture plist carries, in canonical order.")

(defconst gmacs-test-categories
  '("chat" "outline" "code" "table" "diff" "chart" "generic")
  "The view-model categories of DESIGN.org D4 and API.org 5.1.")

(defconst gmacs-test-fixture-table
  '(("tabulated-packages" :source "M-x list-packages"
     :categories ("table"))
    ("tabulated-proced"   :source "M-x proced"
     :categories ("table"))
    ("comint-shell"       :source "M-x shell"
     :categories ("chat" "line"))
    ("agent-shell-convo"  :source "an agent-shell session"
     :categories ("chat"))
    ("eat-claude"         :source "eat running claude"
     :categories ("chat" "line"))
    ("org-basic"          :source "a plain .org file"
     :categories ("outline"))
    ("elisp-source"       :source "a .el file"
     :categories ("code"))
    ("python-source"      :source "a .py file"
     :categories ("code"))
    ("magit-status"       :source "magit-status in a test repo"
     :categories ("outline"))
    ("diff-patch"         :source "git diff output"
     :categories ("diff"))
    ("log-plain"          :source "a timestamped log file"
     :categories ("line"))
    ("readme-markdown"    :source "a README.md"
     :categories ("outline"))
    ("json-blob"          :source "a .json file"
     :categories ("code"))
    ("plain-text"         :source "unstructured prose"
     :categories ("generic")))
  "The required v1 corpus of TESTING.org section 4, as data.
Each entry is (FIXTURE :source HOW-CAPTURED :categories ALLOWED), where
ALLOWED lists every category the cascade may yield for that fixture.
\"line\" appears because TESTING.org allows it for the terminal-ish
fixtures, even though it is a node type rather than a D4 category.  The
corpus capture, the per-fixture classification tests and later modules
all read this one table.")

(defun gmacs-test-fixture-allowed-categories (name)
  "Return the categories TESTING.org allows for fixture NAME, or nil."
  (plist-get (cdr (assoc name gmacs-test-fixture-table)) :categories))

(defun gmacs-test-fixture-file (name)
  "Return the absolute name of fixture NAME's .eld file."
  (expand-file-name (concat name ".eld") gmacs-test-fixtures-dir))

(defun gmacs-test-fixture-names ()
  "Return the basenames of every fixture in `gmacs-test-fixtures-dir', sorted."
  (and (file-directory-p gmacs-test-fixtures-dir)
       (sort (mapcar #'file-name-base
                     (directory-files gmacs-test-fixtures-dir nil
                                      "\\`[^.#][^/]*\\.eld\\'"))
             #'string<)))

(defun gmacs-test-fixture-exists-p (name)
  "Return non-nil when fixture NAME exists on disk."
  (file-readable-p (gmacs-test-fixture-file name)))

(defun gmacs-test-read-fixture (name)
  "Read and return fixture NAME's plist, or signal a clear error."
  (let ((file (gmacs-test-fixture-file name)))
    (unless (file-readable-p file)
      (error "Gmacs fixture missing: %s (no %s in %s)"
             name (file-name-nondirectory file)
             (abbreviate-file-name gmacs-test-fixtures-dir)))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file))
      (goto-char (point-min))
      (let ((fixture (read (current-buffer))))
        (unless (and (listp fixture) (stringp (plist-get fixture :text)))
          (error "Gmacs fixture malformed: %s has no :text string" name))
        fixture))))

(defun gmacs-test--markerize-prompt (value)
  "Turn an integer cons VALUE into a cons of markers in the current buffer.
`comint-last-prompt' is a cons of markers in a live buffer and is captured
as a cons of integers."
  (if (and (consp value) (integerp (car value)) (integerp (cdr value)))
      (cons (copy-marker (car value)) (copy-marker (cdr value) t))
    value))

(defun gmacs-test--install-local (var value)
  "Make VAR buffer-local in the current buffer and set it to VALUE."
  (cond
   ((eq var 'buffer-file-name) (setq buffer-file-name value))
   ((eq var 'comint-last-prompt)
    (set (make-local-variable var) (gmacs-test--markerize-prompt value)))
   (t (set (make-local-variable var) value))))

(defun gmacs-test--kill-buffer-quietly (buffer)
  "Kill BUFFER without queries, file hooks or recentf bookkeeping."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (set-buffer-modified-p nil)
      (setq buffer-file-name nil))
    (let ((kill-buffer-hook nil)
          (kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun gmacs-test--replay-fixture (fixture)
  "Replay FIXTURE into the current, empty buffer; return the pipe or nil.
Follows the fixture contract in the Commentary."
  (let ((mode (plist-get fixture :major-mode))
        (text (plist-get fixture :text))
        (index (plist-get fixture :imenu))
        (ran-mode nil)
        (process nil))
    (dolist (feature (plist-get fixture :features))
      (ignore-errors (require feature nil t)))
    (when (and (plist-get fixture :run-mode) mode (fboundp mode))
      ;; Hooks are delayed and never run: the user's prog-mode-hook may
      ;; start language servers, and nothing here may spawn processes.
      (delay-mode-hooks (funcall mode))
      (setq ran-mode t))
    (let ((inhibit-read-only t)
          (create-lockfiles nil))
      (insert text))
    (unless ran-mode
      (setq major-mode mode)
      ;; Keep the captured faces: font-lock-ensure would otherwise strip
      ;; them in a buffer whose mode never set up font-lock.
      (setq-local font-lock-fontified t))
    (dolist (binding (plist-get fixture :locals))
      (gmacs-test--install-local (car binding) (cdr binding)))
    (setq buffer-auto-save-file-name nil)
    (when index
      (set (make-local-variable 'imenu--index-alist) (copy-tree index))
      (unless ran-mode
        (set (make-local-variable 'imenu-create-index-function)
             (lambda () (copy-tree index)))))
    (when (plist-get fixture :process-p)
      (setq process (make-pipe-process :name "gmacs-test-fixture-pipe"
                                       :buffer (current-buffer)
                                       :noquery t
                                       :filter #'ignore
                                       :sentinel #'ignore)))
    (goto-char (max (point-min)
                    (min (point-max) (or (plist-get fixture :point) 1))))
    (set-buffer-modified-p nil)
    process))

(defun gmacs-test--call-with-fixture (name fn)
  "Load fixture NAME into a fresh buffer and call FN with it current.
The buffer and any attached pipe process are always removed afterwards."
  (let* ((fixture (gmacs-test-read-fixture name))
         (buffer (generate-new-buffer
                  (or (plist-get fixture :name) (format "*gmacs-%s*" name))))
         (process nil))
    (unwind-protect
        (with-current-buffer buffer
          (setq process (gmacs-test--replay-fixture fixture))
          (funcall fn))
      (when (processp process)
        (delete-process process))
      (gmacs-test--kill-buffer-quietly buffer))))

(defmacro gmacs-test-with-fixture (name &rest body)
  "Run BODY in a fresh buffer holding fixture NAME.
The fixture's features are required (noerror); its mode is run first when
:run-mode is set and the mode exists, otherwise `major-mode' is just set;
then the propertized text is inserted, :locals are made buffer-local,
:imenu becomes `imenu--index-alist', a no-op pipe process is attached
when :process-p, and point moves to :point.  The buffer and process are
always killed afterwards."
  (declare (indent 1) (debug t))
  `(gmacs-test--call-with-fixture ,name (lambda () ,@body)))

;;;; Models and goldens

(defconst gmacs-test-shape-dropped-keys '(:id :pos :generatedAt :session)
  "Keys `gmacs-test-model-shape' removes before golden comparison.
Ids, positions and timestamps are volatile; the shape is what a golden
pins down.")

(defun gmacs-test--keyword-plist-p (value)
  "Return non-nil when VALUE is a non-empty plist with keyword keys."
  (and (consp value)
       (proper-list-p value)
       (cl-evenp (length value))
       (cl-loop for (key _) on value by #'cddr always (keywordp key))))

(defun gmacs-test-model-shape (model)
  "Return MODEL with every key in `gmacs-test-shape-dropped-keys' removed.
Works recursively through plists, vectors and lists, and never modifies
MODEL.  Use it on both sides of a golden comparison."
  (cond
   ((gmacs-test--keyword-plist-p model)
    (let ((out nil))
      (cl-loop for (key value) on model by #'cddr
               unless (memq key gmacs-test-shape-dropped-keys)
               do (push key out) (push (gmacs-test-model-shape value) out))
      (nreverse out)))
   ((and (vectorp model) (not (recordp model)))
    (vconcat (mapcar #'gmacs-test-model-shape model)))
   ((proper-list-p model)
    (mapcar #'gmacs-test-model-shape model))
   (t model)))

(defun gmacs-test-schema-model (json-or-model)
  "Return JSON-OR-MODEL as a model plist.
A string is parsed as JSON, through `gmacs-json-decode' when the package
provides it and otherwise with `json-parse-string' under the exact
conventions of API.org 3.2-3.3 (plists with keyword keys, vectors,
:null and :false).  Anything else is returned unchanged."
  (if (stringp json-or-model)
      (if (fboundp 'gmacs-json-decode)
          (funcall 'gmacs-json-decode json-or-model)
        (json-parse-string json-or-model
                           :object-type 'plist :array-type 'array
                           :null-object :null :false-object :false))
    json-or-model))

(defun gmacs-test-expected-file (name)
  "Return the absolute name of fixture NAME's golden JSON file."
  (expand-file-name (concat name ".json") gmacs-test-expected-dir))

(defun gmacs-test-expected (name)
  "Return the parsed golden model for fixture NAME, or nil if it has none."
  (let ((file (gmacs-test-expected-file name)))
    (when (file-readable-p file)
      (gmacs-test-schema-model
       (with-temp-buffer
         (let ((coding-system-for-read 'utf-8))
           (insert-file-contents file))
         (buffer-string))))))

;;;; Real configuration snapshot

(defvar gmacs-test--config-snapshot nil
  "Snapshot of the user's real configuration files, see the function.")

(defun gmacs-test--file-stamp (file)
  "Return (EXISTS MTIME SIZE) for FILE, never its contents."
  (let ((attributes (and file (file-attributes file))))
    (list (and attributes t)
          (and attributes
               (format-time-string "%FT%T.%N"
                                   (file-attribute-modification-time
                                    attributes)))
          (and attributes (file-attribute-size attributes)))))

(defun gmacs-test-config-stamps ()
  "Return an alist of (LABEL . STAMP) for the user's real configuration.
Covers `user-init-file', `custom-file' when it is set, and the
~/.emacs.d/gmacs directory.  Only existence, modification time and size
are recorded."
  (let ((stamps nil)
        (gmacs-dir (expand-file-name "gmacs" user-emacs-directory)))
    (push (cons 'user-init-file (gmacs-test--file-stamp user-init-file))
          stamps)
    (when (and custom-file (not (equal custom-file user-init-file)))
      (push (cons 'custom-file (gmacs-test--file-stamp custom-file)) stamps))
    (push (cons 'gmacs-directory (gmacs-test--file-stamp gmacs-dir)) stamps)
    (nreverse stamps)))

(defun gmacs-test-snapshot-config ()
  "Record `gmacs-test-config-stamps' as the suite-start baseline.
Also records the processes and the recentf list as they are now, see
`gmacs-test-snapshot-state'."
  (setq gmacs-test--config-snapshot (gmacs-test-config-stamps))
  (gmacs-test-snapshot-state))

;;;; Processes and recent files the suite must not leave behind
;;
;; TESTING.org section 8 rules 3 to 5.  A test that visits a temporary
;; file with the user's hooks live puts its path on `recentf-list', which
;; the user's Emacs later saves under ~/.emacs.d; a test that runs a major
;; mode with the user's hooks live may start a spell checker or a language
;; server.  Neither carries a gmacs name, so both are looked for by
;; comparing with the state at suite start.

(defvar recentf-list)
(defvar recentf-exclude)
(defvar gmacs-test--process-snapshot nil
  "The processes alive at suite start, see `gmacs-test-snapshot-state'.")

(defvar gmacs-test--recentf-snapshot nil
  "A copy of `recentf-list' at suite start, or the symbol `unbound'.")

(defvar gmacs-test--process-births nil
  "Alist of (PROCESS . TEST-NAME) for processes first seen after a test.
Filled by `gmacs-test-note-new-processes'; only used to name the test in
a failure message.")

(defun gmacs-test-snapshot-state ()
  "Record the live processes and `recentf-list' as the suite-start baseline."
  (setq gmacs-test--process-snapshot (copy-sequence (process-list)))
  (setq gmacs-test--process-births nil)
  (setq gmacs-test--recentf-snapshot
        (if (boundp 'recentf-list) (copy-sequence recentf-list) 'unbound)))

(defun gmacs-test-new-processes ()
  "Return the live processes that were not there at suite start.
The Emacs server's own processes are left out: an emacsclient may connect
while the suite runs, and that is the user, not a test."
  (seq-remove (lambda (process)
                (or (memq process gmacs-test--process-snapshot)
                    (not (process-live-p process))
                    (gmacs-test--emacs-server-process-p process)))
              (process-list)))

(defun gmacs-test-note-new-processes (test-name)
  "Remember TEST-NAME as the origin of every process new since the last call."
  (dolist (process (gmacs-test-new-processes))
    (unless (assq process gmacs-test--process-births)
      (push (cons process test-name) gmacs-test--process-births))))

(defun gmacs-test-describe-new-processes ()
  "Return (NAME COMMAND TEST) for each of `gmacs-test-new-processes'.
TEST is the test after which the process was first seen, when known."
  (mapcar (lambda (process)
            (list (process-name process)
                  (car (ensure-list (ignore-errors (process-command process))))
                  (cdr (assq process gmacs-test--process-births))))
          (gmacs-test-new-processes)))

(defun gmacs-test--under-directory-p (file directory)
  "Return non-nil when FILE names something inside DIRECTORY.
Both are compared as given and with symbolic links resolved, because
the temporary directory is a link on macOS."
  (let ((file (expand-file-name file))
        (directory (file-name-as-directory (expand-file-name directory))))
    (or (string-prefix-p directory file)
        (string-prefix-p (file-truename directory) file)
        (string-prefix-p (file-truename directory)
                         (ignore-errors (file-truename file))))))

(defun gmacs-test-new-recentf-entries ()
  "Return the `recentf-list' entries the suite added.
Those are the entries absent at suite start that name a file under
`temporary-file-directory' or under the test directory, the only places
a test may write."
  (and (boundp 'recentf-list)
       (listp gmacs-test--recentf-snapshot)
       (seq-filter
        (lambda (file)
          (and (stringp file)
               (not (file-remote-p file))
               (not (member file gmacs-test--recentf-snapshot))
               (or (gmacs-test--under-directory-p file temporary-file-directory)
                   (gmacs-test--under-directory-p file gmacs-test-dir))))
        recentf-list)))

(defmacro gmacs-test-without-user-hooks (&rest body)
  "Run BODY so that nothing in it runs the user's mode or file hooks.
Major modes entered inside BODY delay their hooks and never run them,
files visited there run no `find-file-hook', and no file is offered to
recentf.  The user's `text-mode-hook' may start a spell checker and
their `prog-mode-hook' a language server; a test must start neither,
and must not put a temporary file on the list recentf saves under the
real ~/.emacs.d (TESTING.org section 8 rules 3 to 5)."
  (declare (indent 0) (debug t))
  `(let ((delay-mode-hooks t)
         (find-file-hook nil)
         (recentf-exclude (list ".")))
     ,@body))

;;;; Letting the host Emacs finish starting up
;;
;; A configuration commonly defers part of its start-up to a one-shot idle
;; timer.  In a daemon that has only just started, that timer first gets
;; its chance when a test waits: it was seen to load two dozen libraries
;; over ten seconds inside a one-second wait, which made a test with an
;; eight-second bound report the wrong cause and a fontification test
;; measure a thirteen-second stall.  It can also start processes of the
;; user's own, which the leak check would then lay at a test's door.

(defun gmacs-test--pending-one-shot-idle-timers (longest)
  "Return the one-shot idle timers that fire within LONGEST seconds of idleness."
  (seq-filter (lambda (timer)
                (and (timerp timer)
                     (not (timer--repeat-delay timer))
                     (not (timer--triggered timer))
                     (<= (float-time (timer--time timer)) longest)))
              timer-idle-list))

(defun gmacs-test-settle-host (&optional limit longest)
  "Wait, idle, until the host's pending one-shot idle timers have run.
Timers whose idle delay exceeds LONGEST seconds (default 10) are not
waited for, and the whole wait is cut off after LIMIT seconds (default
45).  Stops at once when input arrives: then a person is using this
Emacs, the idle clock starts again, and the input is left for them.
Returns the seconds spent."
  (let* ((start (float-time))
         (deadline (+ start (or limit 45)))
         (longest (or longest 10)))
    (while (and (< (float-time) deadline)
                (gmacs-test--pending-one-shot-idle-timers longest)
                (sit-for 0.25 t)))
    (- (float-time) start)))

;;;; Optional packages a required test needs

(defun gmacs-test-require-library (library)
  "Fail the running test unless LIBRARY is on `load-path'.
TESTING.org forbids skips, so a test that needs a package the machine
lacks must say so by failing.  Guarding its definition with
`locate-library', or letting it pass having asserted nothing, would
report a suite that never ran the test as green."
  (unless (locate-library library)
    (ert-fail (list (format "The %s library is not installed, and this \
test cannot check what it is required to check without it" library)))))

(unless gmacs-test--config-snapshot
  (gmacs-test-snapshot-config))

(provide 'gmacs-test-helper)

;;; gmacs-test-helper.el ends here
