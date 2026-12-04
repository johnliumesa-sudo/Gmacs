;;; gmacs-test-harness.el --- Self-tests of the Gmacs test harness  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Tests of the harness itself.  All but one need no part of the
;; package, so they are green on a worktree with no gmacs*.el at all, and
;; they prove that the machinery the invariants rely on is sound: the
;; adapters fail loudly, model shapes project correctly, fixtures survive
;; a capture and replay round trip, the I1 source readers see through
;; comments and docstrings, listener detection is exact, the privacy
;; scanner fires, the fixture table matches TESTING.org section 4, and the
;; corpus is complete and replays faithfully.  The exception is
;; `gmacs-test-harness-goldens-lose-no-content', which checks the goldens
;; against I2 with the core's own accessors and so FAILS with "Gmacs API
;; missing" until gmacs-core.el lands.
;; The I3 scanner's own tests are `gmacs-test-url-scanner-*' in
;; gmacs-test-invariants.el.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (let ((dir (file-name-directory (macroexp-file-name))))
    (require 'gmacs-test-helper (expand-file-name "gmacs-test-helper" dir))
    (require 'gmacs-test-scan (expand-file-name "gmacs-test-scan" dir))
    (require 'gmacs-test-capture (expand-file-name "gmacs-test-capture" dir))
    (require 'gmacs-test-invariants
             (expand-file-name "gmacs-test-invariants" dir))))

(defvar comint-last-prompt)
(defvar outline-regexp)

;;;; Adapters

(ert-deftest gmacs-test-harness-adapter-fails-loudly ()
  "An unbound API symbol yields exactly \"Gmacs API missing: NAME\"."
  (let ((missing (make-symbol "gmacs-test-unbound-api")))
    (should (equal (error-message-string (should-error (gmacs-test-call missing)))
                   "Gmacs API missing: gmacs-test-unbound-api"))
    (should (equal (error-message-string (should-error (gmacs-test-api missing)))
                   "Gmacs API missing: gmacs-test-unbound-api")))
  (let ((a (make-symbol "gmacs-test-missing-a"))
        (b (make-symbol "gmacs-test-missing-b"))
        (bound (make-symbol "gmacs-test-bound")))
    (fset bound (lambda (x) (* 2 x)))
    (should (equal (error-message-string
                    (should-error (gmacs-test-require-api a bound b)))
                   "Gmacs API missing: gmacs-test-missing-a, gmacs-test-missing-b"))
    (should (eq t (gmacs-test-require-api bound)))
    (should (= 42 (gmacs-test-call bound 21)))))

(ert-deftest gmacs-test-harness-every-adapter-fails-loudly ()
  "Each named adapter reports its own API.org symbol when that is unbound.
The real definition, if the package is loaded, is restored afterwards."
  (dolist (pair gmacs-test-adapters)
    (let ((adapter (car pair))
          (api (cdr pair)))
      (ert-info ((format "%s -> %s" adapter api))
        (should (fboundp adapter))
        (cl-letf (((symbol-function api) nil))
          (should (equal (error-message-string
                          (should-error
                           (apply adapter (make-list (car (func-arity adapter))
                                                     nil))))
                         (format "Gmacs API missing: %s" api))))))))

(ert-deftest gmacs-test-harness-helper-defines-no-package-symbols ()
  "No test file defines a gmacs- symbol outside the gmacs-test- prefixes.
A helper defining `gmacs-model-text' would shadow the real one."
  (dolist (file (directory-files gmacs-test-dir t "\\`[^.#].*\\.el\\'"))
    (dolist (form (gmacs-test-read-forms file))
      (when (and (consp form)
                 (memq (car form) '(defun defmacro defvar defconst defcustom
                                          defalias cl-defun cl-defmacro
                                          defvar-local define-error defsubst)))
        (let* ((target (cadr form))
               (name (symbol-name (if (eq (car-safe target) 'quote)
                                      (cadr target)
                                    target))))
          (ert-info ((format "%s in %s" name (file-name-nondirectory file)))
            (should (or (not (string-prefix-p "gmacs" name))
                        (string-prefix-p "gmacs-test-" name)
                        (string-prefix-p "gmacs-test--" name)
                        (equal name "gmacs-run-tests")
                        ;; `defvar' with no value only declares a variable
                        ;; special in this file; it defines nothing.
                        (and (eq (car form) 'defvar) (null (cddr form)))))))))))

;;;; Package root resolution

(ert-deftest gmacs-test-harness-package-root-resolution ()
  "Default is the worktree; the environment overrides; an explicit setq wins."
  (let ((gmacs-test-package-root nil)
        (gmacs-test--default-package-root nil)
        (process-environment (copy-sequence process-environment)))
    (setenv "GMACS_PACKAGE_ROOT" nil)
    (should (equal (gmacs-test-resolve-package-root) (gmacs-test-worktree-root)))
    (setenv "GMACS_PACKAGE_ROOT" temporary-file-directory)
    (should (equal (gmacs-test-resolve-package-root)
                   (file-name-as-directory
                    (expand-file-name temporary-file-directory))))
    (setq gmacs-test-package-root "/tmp/gmacs-explicit-root")
    (should (equal (gmacs-test-resolve-package-root) "/tmp/gmacs-explicit-root/"))
    (should (equal (gmacs-test-resolve-package-root) "/tmp/gmacs-explicit-root/"))))

;;;; Model shape and goldens

(ert-deftest gmacs-test-harness-model-shape ()
  "The shape drops ids, positions and timestamps everywhere and nothing else."
  (let* ((model (list :schemaVersion 1
                      :session (list :daemon "0" :generatedAt 1764800000)
                      :buffer (list :name "x" :file :null :point 5)
                      :region (list :start 1 :end 9 :bufferEnd 9)
                      :view (list :type "document" :id "r" :pos 1
                                  :children
                                  (vector (list :type "line" :id "r/p1" :pos 1
                                                :spans
                                                (vector (list :type "span"
                                                              :id "r/p1/s1"
                                                              :pos 1 :text "hi"
                                                              :face :null
                                                              :link :null)))))
                      :actions (vector)))
         (copy (copy-tree model t))
         (shape (gmacs-test-model-shape model)))
    (should (equal model copy))
    (should (equal shape
                   (list :schemaVersion 1
                         :buffer (list :name "x" :file :null :point 5)
                         :region (list :start 1 :end 9 :bufferEnd 9)
                         :view (list :type "document"
                                     :children
                                     (vector (list :type "line"
                                                   :spans
                                                   (vector (list :type "span"
                                                                 :text "hi"
                                                                 :face :null
                                                                 :link :null)))))
                         :actions (vector))))
    (should (equal (gmacs-test-model-shape nil) nil))
    (should (equal (gmacs-test-model-shape [1 "a"]) [1 "a"]))))

(ert-deftest gmacs-test-harness-schema-model-parses-json ()
  "Golden JSON parses with API.org 3.3 conventions: plists, vectors, :null."
  (let ((model (gmacs-test-schema-model
                "{\"a\":null,\"b\":false,\"c\":[1,{\"d\":true}],\"e\":{}}")))
    (should (equal model '(:a :null :b :false :c [1 (:d t)] :e nil))))
  (let ((plist '(:type "document")))
    (should (eq plist (gmacs-test-schema-model plist)))))

(ert-deftest gmacs-test-harness-expected-missing-is-nil ()
  "A fixture with no golden yields nil rather than an error."
  (let ((gmacs-test-expected-dir (make-temp-file "gmacs-test-expected-" t)))
    (unwind-protect
        (should-not (gmacs-test-expected "no-such-fixture"))
      (delete-directory gmacs-test-expected-dir t))))

;;;; Fixtures

(defun gmacs-test--make-capture-source ()
  "Return a text-mode buffer exercising every captured feature.
It has faces, a marker-valued property that must be dropped, a plain
property that must be kept, buffer-local cascade
variables, a file name to rewrite and an attached pipe process."
  (let ((buffer (generate-new-buffer "gmacs-test-capture-source")))
    (with-current-buffer buffer
      ;; Hooks delayed: the user's text-mode-hook may start a spell checker.
      (delay-mode-hooks (text-mode))
      ;; `font-lock-face', because `font-lock-ensure' at capture time
      ;; resets plain `face' in a font-locked buffer, exactly as it would
      ;; for a real one.
      (insert (propertize "Heading" 'font-lock-face 'bold
                          'gmacs-test-plain '(1 "two"))
              "\n"
              (propertize "body text" 'font-lock-face '(italic underline)
                          'gmacs-test-marker (copy-marker 1))
              "\nprompt> ")
      (setq-local outline-regexp "Head")
      (setq-local comint-last-prompt (cons (copy-marker 19) (copy-marker 27)))
      (setq buffer-file-name (expand-file-name "notes.txt"
                                               temporary-file-directory))
      (set-buffer-modified-p nil)
      (make-pipe-process :name "gmacs-test-capture-pipe" :buffer buffer
                         :noquery t :filter #'ignore :sentinel #'ignore)
      (goto-char 5))
    buffer))

(ert-deftest gmacs-test-harness-fixture-round-trip ()
  "A captured buffer replays with its text, faces, locals, point and process."
  (let* ((dir (file-name-as-directory (make-temp-file "gmacs-test-fixtures-" t)))
         (gmacs-test-fixtures-dir dir)
         (source (gmacs-test--make-capture-source))
         (replayed-buffer nil)
         (replayed-process nil))
    (unwind-protect
        (let ((file (gmacs-test-capture-fixture "round-trip" source)))
          (should (file-readable-p file))
          (should (equal (gmacs-test-fixture-names) '("round-trip")))
          (let* ((fixture (gmacs-test-read-fixture "round-trip"))
                 (text (plist-get fixture :text)))
            (should (equal (plist-get fixture :name) "gmacs-test-capture-source"))
            (should (eq (plist-get fixture :major-mode) 'text-mode))
            (should (eq (plist-get fixture :run-mode) t))
            (should (eq (plist-get fixture :process-p) t))
            (should (= (plist-get fixture :point) 5))
            (should (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'"
                                    (plist-get fixture :captured)))
            (should (equal (substring-no-properties text)
                           "Heading\nbody text\nprompt> "))
            (should (eq (get-text-property 0 'font-lock-face text) 'bold))
            (should (equal (get-text-property 0 'gmacs-test-plain text) '(1 "two")))
            (should (equal (get-text-property 8 'font-lock-face text)
                           '(italic underline)))
            (should-not (get-text-property 8 'gmacs-test-marker text))
            (should (equal (alist-get 'buffer-file-name
                                      (plist-get fixture :locals))
                           "/tmp/gmacs-fixture/notes.txt"))
            (should (equal (alist-get 'comint-last-prompt
                                      (plist-get fixture :locals))
                           '(19 . 27)))
            (should-not (gmacs-test-privacy-violations
                         (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string)))))
          (gmacs-test-with-fixture "round-trip"
            (setq replayed-buffer (current-buffer))
            (setq replayed-process (get-buffer-process (current-buffer)))
            (should (eq major-mode 'text-mode))
            (should (equal (buffer-substring-no-properties (point-min) (point-max))
                           "Heading\nbody text\nprompt> "))
            (should (eq (get-text-property 1 'font-lock-face) 'bold))
            (should (= (point) 5))
            (should (equal outline-regexp "Head"))
            (should (local-variable-p 'outline-regexp))
            (should (markerp (car comint-last-prompt)))
            (should (= (car comint-last-prompt) 19))
            (should (equal buffer-file-name "/tmp/gmacs-fixture/notes.txt"))
            (should (process-live-p replayed-process))
            (should-not (buffer-modified-p)))
          (should-not (buffer-live-p replayed-buffer))
          (should-not (process-live-p replayed-process))
          (should-not (memq replayed-process (process-list))))
      (let ((process (get-buffer-process source)))
        (when process (delete-process process)))
      (gmacs-test--kill-buffer-quietly source)
      (delete-directory dir t))))

(ert-deftest gmacs-test-harness-fixture-replay-without-mode ()
  "A non-run-mode fixture sets `major-mode' and keeps its captured faces.
Also covers tabulated-list locals and imenu installation."
  (let* ((dir (file-name-as-directory (make-temp-file "gmacs-test-fixtures-" t)))
         (gmacs-test-fixtures-dir dir)
         (fixture (list :name "*gmacs-test-table*"
                        :major-mode 'gmacs-test-imaginary-mode
                        :text (propertize "a 1\nb 2\n" 'face 'bold)
                        :locals '((tabulated-list-format . [("Name" 4 t) ("N" 2 nil)])
                                  (tabulated-list-entries
                                   . ((0 ["a" "1"]) (1 ["b" "2"])))
                                  (buffer-file-name))
                        :imenu '(("a" . 1) ("b" . 5))
                        :process-p nil :point 3 :features '(no-such-feature-x)
                        :run-mode nil :captured "2026-12-03")))
    (unwind-protect
        (progn
          (with-temp-file (gmacs-test-fixture-file "table")
            (insert (gmacs-test-print-fixture fixture)))
          (gmacs-test-with-fixture "table"
            (should (eq major-mode 'gmacs-test-imaginary-mode))
            (should (eq (get-text-property 1 'face) 'bold))
            (should-not (get-buffer-process (current-buffer)))
            (should (equal (symbol-value 'tabulated-list-entries)
                           '((0 ["a" "1"]) (1 ["b" "2"]))))
            (should (equal (symbol-value 'imenu--index-alist)
                           '(("a" . 1) ("b" . 5))))
            (should (= (point) 3))
            (font-lock-ensure)
            (should (eq (get-text-property 1 'face) 'bold))))
      (delete-directory dir t))))

(ert-deftest gmacs-test-harness-missing-fixture-fails-clearly ()
  "Reading a fixture that does not exist names it in the error."
  (let ((gmacs-test-fixtures-dir (make-temp-file "gmacs-test-fixtures-" t)))
    (unwind-protect
        (should (string-match-p
                 "Gmacs fixture missing: nope"
                 (error-message-string
                  (should-error (gmacs-test-with-fixture "nope" t)))))
      (delete-directory gmacs-test-fixtures-dir t))))

(ert-deftest gmacs-test-harness-plain-data ()
  "Only data that reads back equal counts as plain."
  (dolist (ok (list 1 1.5 nil t :k 'sym "s" (propertize "s" 'face 'bold)
                    '(a . b) '(1 2 (3)) [1 "a" (b)]))
    (ert-info ((format "%S" ok)) (should (gmacs-test-plain-data-p ok))))
  (with-temp-buffer
    (dolist (bad (list (point-marker) (make-overlay 1 1) (current-buffer)
                       (make-symbol "u") (make-hash-table)
                       (record 'foo 1) (lambda (x) x)
                       (propertize "s" 'm (point-marker))
                       (list 1 (point-marker))))
      (ert-info ((format "%S" bad)) (should-not (gmacs-test-plain-data-p bad)))))
  (let ((circular (list 1 2)))
    (setcdr (cdr circular) circular)
    (should-not (gmacs-test-plain-data-p circular))))

(ert-deftest gmacs-test-harness-privacy-scanner ()
  "The privacy scanner flags private paths and addresses, not test identity."
  (should (member "home-or-volume-path"
                  (gmacs-test-privacy-violations "x /Users/someone/notes.org")))
  (should (member "home-or-volume-path"
                  (gmacs-test-privacy-violations "/Volumes/Backup/x")))
  (should (member "email-address"
                  (gmacs-test-privacy-violations "mail someone@corp.example.co")))
  (should-not (gmacs-test-privacy-violations
               "Author: Gmacs Test <test@example.invalid> /tmp/gmacs-fixture/a.el"))
  (let ((login (user-login-name)))
    (when (>= (length login) 4)
      (should (member "login-name"
                      (gmacs-test-privacy-violations (concat "x " login " y")))))))

(ert-deftest gmacs-test-harness-capture-refuses-private-content ()
  "Capture writes nothing when the buffer holds a home-directory path."
  (let* ((dir (file-name-as-directory (make-temp-file "gmacs-test-fixtures-" t)))
         (gmacs-test-fixtures-dir dir))
    (unwind-protect
        (with-temp-buffer
          (insert "see /Users/someone/secret.txt")
          (should (string-match-p
                   "privacy rules matched: home-or-volume-path"
                   (error-message-string
                    (should-error (gmacs-test-capture-fixture "leaky")))))
          (should-not (gmacs-test-fixture-names)))
      (delete-directory dir t))))

(ert-deftest gmacs-test-harness-fixtures-well-formed ()
  "Every checked-in fixture is readable, complete and passes the privacy scan."
  (dolist (name (gmacs-test-fixture-names))
    (ert-info ((format "fixture %s" name))
      (let ((fixture (gmacs-test-read-fixture name))
            (raw (with-temp-buffer
                   (insert-file-contents (gmacs-test-fixture-file name))
                   (buffer-string))))
        (dolist (key gmacs-test-fixture-keys)
          (should (plist-member fixture key)))
        (should (stringp (plist-get fixture :name)))
        (should (symbolp (plist-get fixture :major-mode)))
        (should (integerp (plist-get fixture :point)))
        (should (listp (plist-get fixture :locals)))
        (should (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'"
                                (plist-get fixture :captured)))
        (should-not (string-search "#<" raw))
        (should-not (gmacs-test-privacy-violations raw)))))
  (dolist (file (and (file-directory-p gmacs-test-expected-dir)
                     (directory-files gmacs-test-expected-dir t "\\.json\\'")))
    (ert-info ((format "golden %s" (file-name-nondirectory file)))
      (let ((raw (with-temp-buffer (insert-file-contents file) (buffer-string))))
        (should (gmacs-test-schema-model raw))
        (should-not (gmacs-test-privacy-violations raw))))))

(ert-deftest gmacs-test-harness-fixture-table-complete ()
  "The fixture table holds exactly the 14 fixtures of TESTING.org 4."
  (should (equal (sort (mapcar #'car gmacs-test-fixture-table) #'string<)
                 (sort (list "tabulated-packages" "tabulated-proced"
                             "comint-shell" "agent-shell-convo" "eat-claude"
                             "org-basic" "elisp-source" "python-source"
                             "magit-status" "diff-patch" "log-plain"
                             "readme-markdown" "json-blob" "plain-text")
                       #'string<)))
  (dolist (row gmacs-test-fixture-table)
    (ert-info ((car row))
      (should (stringp (plist-get (cdr row) :source)))
      (should (plist-get (cdr row) :categories))
      (dolist (category (plist-get (cdr row) :categories))
        (should (member category (cons "line" gmacs-test-categories))))))
  (should (equal (gmacs-test-fixture-allowed-categories "comint-shell")
                 '("chat" "line")))
  (dolist (row gmacs-test-fixture-table)
    (should (ert-test-boundp
             (intern (concat "gmacs-test-classify-" (car row)))))))

(ert-deftest gmacs-test-harness-corpus-complete ()
  "Every TESTING.org 4 fixture exists, has a golden and replays faithfully.
Replay must give the captured major mode, text, point and process, and
leave no buffer or process behind.  Each golden must be schema version 1
with a category the fixture table allows.  Needs no package."
  (let ((buffers (length (buffer-list)))
        (processes (length (process-list))))
    (dolist (row gmacs-test-fixture-table)
      (let ((name (car row)))
        (ert-info ((format "fixture %s" name))
          (should (gmacs-test-fixture-exists-p name))
          (should (file-readable-p (gmacs-test-expected-file name)))
          (let ((fixture (gmacs-test-read-fixture name))
                (golden (gmacs-test-expected name)))
            (should (equal 1 (plist-get golden :schemaVersion)))
            (should (member (plist-get (plist-get golden :buffer) :category)
                            (gmacs-test-fixture-allowed-categories name)))
            (gmacs-test-with-fixture name
              (should (eq major-mode (plist-get fixture :major-mode)))
              (should (equal (buffer-substring-no-properties (point-min)
                                                             (point-max))
                             (substring-no-properties
                              (plist-get fixture :text))))
              (should (= (point) (plist-get fixture :point)))
              (should (eq (and (get-buffer-process (current-buffer)) t)
                          (and (plist-get fixture :process-p) t)))
              (should (equal (plist-get (plist-get golden :region) :bufferEnd)
                             (point-max))))))))
    (should (= buffers (length (buffer-list))))
    (should (= processes (length (process-list))))))

(ert-deftest gmacs-test-harness-goldens-lose-no-content ()
  "Every golden accounts for all of its fixture's region text (API.org 4.8).
The I2 comparison of `gmacs-test-no-content-loss', applied to the
hand-written golden instead of a live extraction, so a golden that drops
text is caught before it becomes a regression target.  Needs the core
accessors, reached through the adapters."
  (gmacs-test-require-api 'gmacs-model-text 'gmacs-text-normalize
                          'gmacs-model-region 'gmacs-model-opaque-ranges)
  (let ((losses nil)
        (names (seq-filter (lambda (name)
                             (file-readable-p (gmacs-test-expected-file name)))
                           (gmacs-test-fixture-names))))
    (should names)
    (dolist (name names)
      (let ((golden (gmacs-test-expected name)))
        (gmacs-test-with-fixture name
          (let* ((region (gmacs-test-model-region golden))
                 (model-text (gmacs-test-text-normalize
                              (gmacs-test-model-text golden)))
                 (buffer-text (gmacs-test-text-normalize
                               (gmacs-test-region-text-without
                                (plist-get region :start)
                                (plist-get region :end)
                                (gmacs-test-model-opaque-ranges golden)))))
            (unless (equal model-text buffer-text)
              (push (list name (gmacs-test--first-difference
                                model-text buffer-text))
                    losses))))))
    (should-not (nreverse losses))))

;;;; I1 source readers

(ert-deftest gmacs-test-harness-i1-forbidden-symbols ()
  "Forbidden httpd symbols count in code and never in comments or strings."
  (should (equal (gmacs-test-forbidden-symbols-in-forms
                  (gmacs-test-read-forms-from-string
                   "(require 'simple-httpd)\n(setq httpd-host \"x\")"))
                 '(simple-httpd httpd-host)))
  (should (equal (gmacs-test-forbidden-symbols-in-forms
                  (gmacs-test-read-forms-from-string
                   "(defservlet* foo text/plain () (httpd-stop))"))
                 '(defservlet* httpd-stop)))
  (should-not (gmacs-test-forbidden-symbols-in-forms
               (gmacs-test-read-forms-from-string
                (concat ";; never (require 'simple-httpd) or httpd-host\n"
                        "(defun gmacs-x ()\n"
                        "  \"Unlike simple-httpd, ignore `httpd-host'.\"\n"
                        "  (message \"httpd-port\"))")))))

(ert-deftest gmacs-test-harness-i1-listener-call-sites ()
  "The call-site check accepts the mandated forms and rejects deviations."
  (let ((good (gmacs-test-read-forms-from-string
               (concat "(make-network-process :name \"gmacs-http\" :server t"
                       " :host \"127.0.0.1\" :service t)\n"
                       "(websocket-server 0 :host \"127.0.0.1\" :on-open #'f)\n"
                       "(fboundp 'websocket-server)"))))
    (should-not (gmacs-test-listener-call-problems good)))
  (should (gmacs-test-listener-call-problems
           (gmacs-test-read-forms-from-string
            (concat "(make-network-process :name \"gmacs-http\" :server t"
                    " :host gmacs-host :service t)\n"
                    "(websocket-server 0 :host \"127.0.0.1\")"))))
  (should (gmacs-test-listener-call-problems
           (gmacs-test-read-forms-from-string
            (concat "(make-network-process :name \"gmacs-http\" :server t"
                    " :host \"127.0.0.1\" :service t)\n"
                    "(websocket-server 0 :host 'local)"))))
  (should (gmacs-test-listener-call-problems
           (gmacs-test-read-forms-from-string
            (concat "(make-network-process :name \"gmacs-http\" :server t"
                    " :host \"127.0.0.1\" :service t)"))))
  (should (gmacs-test-listener-call-problems
           (gmacs-test-read-forms-from-string
            "(websocket-server 0 :host \"127.0.0.1\")"))))

(ert-deftest gmacs-test-harness-i1-package-requires ()
  "The header reader parses Package-Requires, including multi-line."
  (let ((file (make-temp-file "gmacs-test-header-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";;; x.el --- X  -*- lexical-binding: t; -*-\n"
                    ";; Package-Requires: ((emacs \"29.1\")\n"
                    ";;                    (websocket \"1.12\"))\n"
                    ";;; Code:\n"))
          (should (equal (gmacs-test-package-requires file)
                         '((emacs "29.1") (websocket "1.12")))))
      (delete-file file))))

;;;; Listener detection

(ert-deftest gmacs-test-harness-listener-detection ()
  "Gmacs-named and Gmacs-websocket processes are found; the Emacs server not."
  (should-not (seq-filter #'gmacs-test--emacs-server-process-p
                          (gmacs-test--listener-processes)))
  (let ((plain (make-network-process :name "gmacs-test-detect-plain"
                                     :server t :host "127.0.0.1" :service t
                                     :family 'ipv4 :noquery t))
        (other (make-network-process :name "unrelated-test-listener"
                                     :server t :host "127.0.0.1" :service t
                                     :family 'ipv4 :noquery t
                                     :plist '(:on-open ignore)))
        (ws (make-network-process :name "websocket server on port 0"
                                  :server t :host "127.0.0.1" :service t
                                  :family 'ipv4 :noquery t
                                  :plist '(:on-open gmacs-test--detect-open))))
    (unwind-protect
        (let ((found (gmacs-test--listener-processes)))
          (should (memq plain found))
          (should (memq ws found))
          (should-not (memq other found)))
      (mapc #'delete-process (list plain other ws)))))

(provide 'gmacs-test-harness)

;;; gmacs-test-harness.el ends here
