;;; gmacs-test-invariants.el --- The three build-failing Gmacs invariants  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 3.  These tests are never skipped and never marked
;; :expected-result :failed.  A red invariant blocks every merge.
;;
;;   I1 `gmacs-test-listener-binds-loopback-only'
;;   I2 `gmacs-test-no-content-loss'
;;   I3 `gmacs-test-assets-contain-no-external-urls'
;;
;; Each one that needs the package reaches it only through the adapters
;; in gmacs-test-helper.el, so a module that has not landed makes it FAIL
;; with "Gmacs API missing: ...".  The unit tests of the I3 scanner,
;; `gmacs-test-url-scanner-*', need no package and always run.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (let ((dir (file-name-directory (macroexp-file-name))))
    (require 'gmacs-test-helper (expand-file-name "gmacs-test-helper" dir))
    (require 'gmacs-test-scan (expand-file-name "gmacs-test-scan" dir))))

;; Declared special in this file only, so the I1 test can bind the user's
;; global exactly as their init does.  Nothing here gives it a value.
(defvar httpd-host)

;;;; Sub-check collection

(defun gmacs-test--run-checks (checks)
  "Run every (LABEL . FUNCTION) in CHECKS; fail once listing every failure.
Each function may use `should' or signal.  All checks run even after one
fails, so a single red I1 reports everything that is wrong."
  (let ((failures nil))
    (dolist (check checks)
      (condition-case err
          (funcall (cdr check))
        (error (push (list (car check) err) failures))))
    (when failures
      (ert-fail (cons "Invariant sub-checks failed" (nreverse failures))))))

;;;; I1 — the listener never binds outside loopback

(defun gmacs-test--i1-sources ()
  "Return the package's gmacs*.el files, failing when there are none."
  (or (gmacs-test-package-source-files)
      (error "Gmacs API missing: no gmacs*.el in the package root %s"
             (abbreviate-file-name gmacs-test-package-root))))

(defun gmacs-test--i1-no-httpd-symbols ()
  "Check (a): no gmacs*.el mentions simple-httpd or its symbols."
  (let ((hits nil))
    (dolist (file (gmacs-test--i1-sources))
      (let ((found (gmacs-test-forbidden-symbols-in-forms
                    (gmacs-test-read-forms file))))
        (when found
          (push (cons (file-name-nondirectory file) found) hits))))
    (should-not hits)))

(defun gmacs-test--i1-literal-hosts ()
  "Check (b): both listener call sites pass the literal \"127.0.0.1\"."
  (let ((forms (apply #'append
                      (mapcar #'gmacs-test-read-forms (gmacs-test--i1-sources)))))
    (should-not (gmacs-test-listener-call-problems forms))))

(defun gmacs-test--i1-package-requires ()
  "Check (c): gmacs.el's Package-Requires is exactly API.org 2's list."
  (let ((file (gmacs-test-package-file "gmacs.el")))
    (unless (file-readable-p file)
      (error "Gmacs API missing: gmacs.el (no package header to check)"))
    (let ((requires (gmacs-test-package-requires file)))
      (should (equal requires '((emacs "29.1") (websocket "1.12"))))
      (should-not (assq 'simple-httpd requires))
      (should (assq 'websocket requires)))))

(defun gmacs-test--peer-verdict (remote)
  "Return `gmacs-server-loopback-peer-p' on a process whose peer is REMOTE.
REMOTE is what `process-contact' reports for :remote; the symbol `signal'
makes `process-contact' signal instead.  A real, inert pipe process stands
in for the connection; it and its buffer are always deleted."
  (let* ((buffer (generate-new-buffer " *gmacs-test-peer-stub*"))
         (process (make-pipe-process :name "gmacs-test-peer-stub"
                                     :buffer buffer :noquery t
                                     :filter #'ignore :sentinel #'ignore))
         (real (symbol-function 'process-contact)))
    (unwind-protect
        (cl-letf (((symbol-function 'process-contact)
                   (lambda (proc &optional key no-block)
                     (if (and (eq proc process) (eq key :remote))
                         (if (eq remote 'signal)
                             (error "Stubbed process-contact failure")
                           remote)
                       (funcall real proc key no-block)))))
          (gmacs-test-server-loopback-peer-p process))
      (delete-process process)
      (kill-buffer buffer))))

(defun gmacs-test--i1-peer-predicate ()
  "Check (d): the accept-time peer check fails closed."
  (gmacs-test-require-api 'gmacs-server-loopback-peer-p)
  (should (eq t (gmacs-test--peer-verdict [127 0 0 1 54321])))
  (should (eq t (gmacs-test--peer-verdict [0 0 0 0 0 0 0 1 54321])))
  (dolist (remote '([10 0 0 5 54321] [192 168 0 99 80] [100 95 201 9 443]
                    [0 0 0 0 80] [127 0 0 2 80] [127 1 0 1 80]
                    [0 0 0 0 0 65535 32512 1 80] [0 0 0 0 0 0 0 2 80]
                    nil "127.0.0.1" t (127 0 0 1 80) [] signal))
    (ert-info ((format "remote %S" remote))
      (should-not (gmacs-test--peer-verdict remote))))
  (should-not (gmacs-test-server-loopback-peer-p nil))
  (should-not (gmacs-test-server-loopback-peer-p "not a process")))

(defun gmacs-test--http-listener ()
  "Return the live Gmacs HTTP listener, failing unless there is exactly one."
  (let ((found (seq-filter (lambda (p)
                             (and (equal (process-name p) "gmacs-http")
                                  (process-live-p p)))
                           (process-list))))
    (should (= 1 (length found)))
    (car found)))

(defun gmacs-test--ws-listener ()
  "Return the live Gmacs websocket listener, failing unless there is one."
  (let ((found (seq-filter (lambda (p)
                             (and (gmacs-test--gmacs-websocket-listener-p p)
                                  (process-live-p p)))
                           (process-list))))
    (should (= 1 (length found)))
    (car found)))

(defun gmacs-test--connect-status (host port)
  "Try a TCP connection to HOST:PORT; return `open', `refused' or `timeout'.
The probe process is always deleted.  Used only against this machine's
own interfaces; no packet leaves the host."
  (let ((process (condition-case nil
                     (make-network-process :name "gmacs-test-probe"
                                           :host host :service port
                                           :family 'ipv4 :nowait t
                                           :noquery t :coding 'binary
                                           :filter #'ignore
                                           :sentinel #'ignore)
                   (file-error nil)))
        (deadline (+ (float-time) 2.0))
        (status nil))
    (if (null process)
        'refused
      (unwind-protect
          (progn
            (while (and (eq (process-status process) 'connect)
                        (< (float-time) deadline))
              (accept-process-output nil 0.05))
            (setq status (process-status process))
            (cond ((eq status 'open) 'open)
                  ((eq status 'connect) 'timeout)
                  (t 'refused)))
        (delete-process process)))))

(defun gmacs-test--non-loopback-ipv4-addresses ()
  "Return this machine's non-loopback IPv4 addresses as strings."
  (let ((addresses nil))
    (dolist (entry (ignore-errors (network-interface-list nil 'ipv4)))
      (let ((v (cdr entry)))
        (when (and (vectorp v) (= (length v) 5) (/= (aref v 0) 127))
          (cl-pushnew (format "%d.%d.%d.%d"
                              (aref v 0) (aref v 1) (aref v 2) (aref v 3))
                      addresses :test #'equal))))
    (nreverse addresses)))

(defun gmacs-test--i1-live-bind ()
  "Check (e) and the real sockets: loopback bind, refusal, httpd-host intact."
  (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-stop
                          'gmacs-server-http-port 'gmacs-server-ws-port)
  (let ((was-bound (boundp 'httpd-host))
        (was-value (and (boundp 'httpd-host) (symbol-value 'httpd-host)))
        (had-simple-httpd (featurep 'simple-httpd)))
    ;; Exactly what the user's init does, around the whole lifecycle.
    (let ((httpd-host "0.0.0.0"))
      (gmacs-test-with-server
        (let* ((http-port (gmacs-test-server-http-port))
               (ws-port (gmacs-test-server-ws-port))
               (http (gmacs-test--http-listener))
               (ws (gmacs-test--ws-listener)))
          (should (and (integerp http-port) (> http-port 0)))
          (should (and (integerp ws-port) (> ws-port 0)))
          (should (equal (process-contact http :local)
                         (vector 127 0 0 1 http-port)))
          (should (equal (process-contact ws :local)
                         (vector 127 0 0 1 ws-port)))
          ;; Positive control: the probe can reach a loopback listener,
          ;; so a `refused' below means something.
          (should (eq 'open (gmacs-test--connect-status "127.0.0.1" http-port)))
          (dolist (address (gmacs-test--non-loopback-ipv4-addresses))
            (dolist (port (list http-port ws-port))
              (ert-info ((format "connect via non-loopback interface, port %d"
                                 port))
                (should-not (eq 'open (gmacs-test--connect-status
                                       address port))))))))
      (should (equal httpd-host "0.0.0.0")))
    (should (eq was-bound (boundp 'httpd-host)))
    (when was-bound
      (should (equal was-value (symbol-value 'httpd-host))))
    (unless had-simple-httpd
      (should-not (featurep 'simple-httpd)))
    (should-not (seq-filter (lambda (p) (equal (process-name p) "gmacs-http"))
                            (process-list)))
    (should-not (seq-filter #'gmacs-test--gmacs-websocket-listener-p
                            (process-list)))))

(ert-deftest gmacs-test-listener-binds-loopback-only ()
  "I1: Gmacs binds both listeners to 127.0.0.1 and never to anything else.
Inspects the real sockets of a server started while `httpd-host' is
\"0.0.0.0\", and checks the sources exactly as API.org 2, 6.2 and 6.3
say: no simple-httpd symbol, the literal :host at both call sites, the
exact Package-Requires, a fail-closed peer predicate, and `httpd-host'
never written.  Never skipped."
  (gmacs-test--run-checks
   (list (cons "(a) no simple-httpd symbols" #'gmacs-test--i1-no-httpd-symbols)
         (cons "(b) literal :host \"127.0.0.1\"" #'gmacs-test--i1-literal-hosts)
         (cons "(c) Package-Requires" #'gmacs-test--i1-package-requires)
         (cons "(d) loopback peer predicate" #'gmacs-test--i1-peer-predicate)
         (cons "(e) live bind and httpd-host" #'gmacs-test--i1-live-bind))))

;;;; I2 — the procedural layer never loses content

(defun gmacs-test--merge-ranges (ranges start end)
  "Return RANGES clamped to START..END, sorted and merged, as (S . E) conses.
RANGES is a sequence of (:start N :end N) plists."
  (let ((pairs (sort (delq nil
                           (mapcar (lambda (r)
                                     (let ((s (max start (plist-get r :start)))
                                           (e (min end (plist-get r :end))))
                                       (and (< s e) (cons s e))))
                                   (append ranges nil)))
                     (lambda (a b) (< (car a) (car b)))))
        (merged nil))
    (dolist (pair pairs)
      (if (and merged (<= (car pair) (cdar merged)))
          (setcdr (car merged) (max (cdr pair) (cdar merged)))
        (push (cons (car pair) (cdr pair)) merged)))
    (nreverse merged)))

(defun gmacs-test-region-text-without (start end opaque)
  "Return the current buffer's text from START to END minus OPAQUE ranges.
OPAQUE is the vector of (:start N :end N) from `gmacs-model-opaque-ranges'.
The surviving pieces are joined by a newline, which normalisation turns
into the single space an html node's sibling separator also becomes."
  (let ((pos start)
        (pieces nil))
    (dolist (range (gmacs-test--merge-ranges opaque start end))
      (push (buffer-substring-no-properties pos (car range)) pieces)
      (setq pos (cdr range)))
    (push (buffer-substring-no-properties pos end) pieces)
    (mapconcat #'identity (nreverse pieces) "\n")))

(defun gmacs-test--first-difference (a b)
  "Return a short description of where strings A and B first differ."
  (let ((i (or (compare-strings a nil nil b nil nil) 0)))
    (setq i (if (eq i t) (min (length a) (length b)) (1- (abs i))))
    (list :index i :length-model (length a) :length-buffer (length b)
          :model (substring a (max 0 (- i 30)) (min (length a) (+ i 50)))
          :buffer (substring b (max 0 (- i 30)) (min (length b) (+ i 50))))))

(defun gmacs-test-content-loss (name)
  "Return nil when fixture NAME loses no content, else a description.
Implements API.org 4.8: normalised `gmacs-model-text' must equal the
normalised text of the model's region with its opaque ranges removed."
  (gmacs-test-with-fixture name
    (let* ((model (gmacs-test-extract (current-buffer)))
           (region (gmacs-test-model-region model))
           (start (plist-get region :start))
           (end (plist-get region :end)))
      (unless (and (integerp start) (integerp end) (<= start end))
        (error "Model region for %s is malformed: %S" name region))
      (let ((model-text (gmacs-test-text-normalize
                         (gmacs-test-model-text model)))
            (buffer-text (gmacs-test-text-normalize
                          (gmacs-test-region-text-without
                           start end (gmacs-test-model-opaque-ranges model)))))
        (unless (equal model-text buffer-text)
          (list name
                :category (gmacs-test-model-category model)
                :difference (gmacs-test--first-difference
                             model-text buffer-text)))))))

(ert-deftest gmacs-test-no-content-loss ()
  "I2: for every fixture, the view model accounts for all region text.
The formatter may misclassify; it may never silently drop content.  An
empty corpus is a failure, never a vacuous pass."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-text
                          'gmacs-text-normalize 'gmacs-model-region
                          'gmacs-model-opaque-ranges 'gmacs-model-category)
  (let ((names (gmacs-test-fixture-names))
        (losses nil))
    (unless names
      (ert-fail (list "Fixture corpus is empty: I2 cannot pass vacuously"
                      :directory (abbreviate-file-name gmacs-test-fixtures-dir))))
    (dolist (name names)
      (ert-info ((format "fixture %s" name))
        (let ((loss (gmacs-test-content-loss name)))
          (when loss (push loss losses)))))
    (should-not (nreverse losses))))

;;;; I3 — shipped assets contain zero external URLs

(defun gmacs-test-asset-directories ()
  "Return the existing asset directories to scan, without duplicates.
Both the package's own answer, `gmacs-server-asset-directory', when it is
bound, and <package root>/assets, so neither can hide the other."
  (let ((dirs (list (gmacs-test-package-file "assets/"))))
    (when (fboundp 'gmacs-server-asset-directory)
      (let ((dir (ignore-errors (gmacs-test-server-asset-directory))))
        (when (stringp dir) (push dir dirs))))
    (seq-uniq (seq-filter #'file-directory-p
                          (mapcar (lambda (d)
                                    (file-name-as-directory (file-truename d)))
                                  dirs)))))

(ert-deftest gmacs-test-assets-contain-no-external-urls ()
  "I3: no shipped .html, .css or .js references anything off this machine.
Comments are stripped per language first; see `gmacs-test-scan-stripped'
for every rule.  A missing asset directory, or one with nothing to scan,
is a failure."
  (let ((dirs (gmacs-test-asset-directories)))
    (unless dirs
      (ert-fail (list "Gmacs API missing: no assets/ directory"
                      :package-root (abbreviate-file-name
                                     gmacs-test-package-root))))
    (let ((files (apply #'append (mapcar #'gmacs-test-asset-files dirs))))
      (unless files
        (ert-fail (list "No .html, .css or .js files to scan" :dirs dirs)))
      (should-not (apply #'append
                         (mapcar #'gmacs-test-scan-asset-file files))))))

;;;; Unit tests of the I3 scanner (no package needed)

(defun gmacs-test--rules (src type)
  "Return the sorted, distinct rule symbols the scanner reports for SRC."
  (sort (seq-uniq (mapcar (lambda (v) (plist-get v :rule))
                          (gmacs-test-scan-asset-source src type)))
        (lambda (a b) (string< (symbol-name a) (symbol-name b)))))

(ert-deftest gmacs-test-url-scanner-flags-http-in-every-language ()
  "The scanner reports a bare http(s) URL in HTML, CSS and JS code."
  (should (memq 'http-url (gmacs-test--rules
                           "<p>see https://example.com</p>" 'html)))
  (should (memq 'http-url (gmacs-test--rules
                           "a { background: red; } /* ok */ b { x: 'http://x' }"
                           'css)))
  (should (memq 'http-url (gmacs-test--rules
                           "var u = 'https://example.com/a';" 'js)))
  (should (memq 'absolute-url (gmacs-test--rules
                               "var u = 'ftp://example.com/a';" 'js))))

(ert-deftest gmacs-test-url-scanner-ignores-comments ()
  "URLs inside comments of the right language are not violations."
  (should-not (gmacs-test--rules "<!-- https://example.com -->\n<p>x</p>" 'html))
  (should-not (gmacs-test--rules "/* see https://example.com */\na{}" 'css))
  (should-not (gmacs-test--rules
               "// https://example.com\n/* http://x\n */ var a = 1;" 'js))
  (should-not (gmacs-test--rules
               "<script>// https://example.com\nvar a = 1;</script>" 'html))
  (should-not (gmacs-test--rules
               "<style>/* @import url(https://x); */</style>" 'html)))

(ert-deftest gmacs-test-url-scanner-respects-string-boundaries ()
  "Comment markers inside strings are not comments, so URLs after them count."
  (should (memq 'http-url (gmacs-test--rules
                           "var s = \"//\"; var u = \"https://example.com\";" 'js)))
  (should (memq 'http-url (gmacs-test--rules
                           "var s = '/*'; var u = 'https://e.com'; var t = '*/';"
                           'js)))
  (should (memq 'http-url (gmacs-test--rules
                           "var t = `a // ${'b'} https://e.com`;" 'js)))
  ;; A regex literal containing slashes is neither a comment nor a URL.
  (should-not (gmacs-test--rules
               "var r = /\\/\\//g; var x = 'a'.replace(r, '/');" 'js))
  (should (memq 'http-url (gmacs-test--rules
                           "var r = /a\\/\\//g; var u = 'http://e.com';" 'js)))
  ;; Division is not mistaken for a regex.
  (should-not (gmacs-test--rules "var a = b / c; var d = e / f;" 'js))
  (should-not (gmacs-test--rules "a { content: '/* not a comment'; }" 'css))
  (should (memq 'http-url (gmacs-test--rules
                           "a { content: '/*'; background: url(http://x/y); }"
                           'css))))

(ert-deftest gmacs-test-url-scanner-css-rules ()
  "Off-origin @import and url() are flagged; data: and relative are not."
  (should (memq 'css-import-absolute
                (gmacs-test--rules "@import url(//cdn.example.com/a.css);" 'css)))
  (should (memq 'css-import-absolute
                (gmacs-test--rules "@import \"//cdn.example.com/a.css\";" 'css)))
  (should (memq 'css-url-absolute
                (gmacs-test--rules
                 "@font-face { src: url('//fonts.example.com/f.woff2'); }" 'css)))
  (should-not (gmacs-test--rules
               "@import url(\"local.css\"); a { background: url(data:image/png;base64,AAAA); }"
               'css))
  (should-not (gmacs-test--rules "a { background: url(img/x.svg); }" 'css)))

(ert-deftest gmacs-test-url-scanner-html-rules ()
  "Absolute stylesheet links and resource attributes are flagged."
  (should (memq 'html-stylesheet-absolute
                (gmacs-test--rules
                 "<link rel=\"stylesheet\" href=\"//cdn.example.com/x.css\">" 'html)))
  (should (memq 'html-attribute-absolute
                (gmacs-test--rules "<script src=\"//cdn.example.com/x.js\"></script>"
                                   'html)))
  (should (memq 'html-attribute-absolute
                (gmacs-test--rules "<img src=\"ftp://example.com/x.png\">" 'html)))
  (should-not (gmacs-test--rules
               (concat "<link rel=\"stylesheet\" href=\"gmacs.css\">"
                       "<script src=\"gmacs.js\" defer></script>"
                       "<script id=\"gmacs-bootstrap\" type=\"application/json\">"
                       "__GMACS_BOOTSTRAP__</script>"
                       "<html data-gmacs-theme=\"auto\"><img src=\"data:image/png;base64,AA\">")
               'html)))

(ert-deftest gmacs-test-url-scanner-js-request-rules ()
  "Network calls with non-relative literal URLs are flagged."
  (should (memq 'request-absolute
                (gmacs-test--rules "fetch('//example.com/x')" 'js)))
  (should (memq 'request-absolute
                (gmacs-test--rules "new EventSource(\"//example.com/s\")" 'js)))
  (should (memq 'request-absolute
                (gmacs-test--rules "import('//example.com/m.js')" 'js)))
  (should (memq 'xhr-absolute
                (gmacs-test--rules
                 "var x = new XMLHttpRequest(); x.open('GET', '//example.com/a');"
                 'js)))
  (should (memq 'module-import-absolute
                (gmacs-test--rules "import x from '//example.com/m.js';" 'js)))
  (should (memq 'remote-websocket
                (gmacs-test--rules "new WebSocket('wss://example.com/')" 'js)))
  (should (memq 'remote-websocket
                (gmacs-test--rules "new WebSocket('ws://example.com:80/')" 'js)))
  (should (memq 'remote-websocket
                (gmacs-test--rules "var u = 'ws://evil.example/';" 'js)))
  (should-not (gmacs-test--rules "fetch('data.json'); import('./m.js');" 'js)))

(ert-deftest gmacs-test-url-scanner-allows-local-websocket ()
  "A WebSocket to 127.0.0.1, localhost or location.host is permitted."
  (should-not (gmacs-test--rules
               "new WebSocket('ws://127.0.0.1:' + boot.wsPort + '/');" 'js))
  (should-not (gmacs-test--rules
               "new WebSocket(`ws://127.0.0.1:${boot.wsPort}/`);" 'js))
  (should-not (gmacs-test--rules
               "new WebSocket(\"ws://localhost:\" + port);" 'js))
  (should-not (gmacs-test--rules
               "new WebSocket(`ws://${location.host}/ws`);" 'js))
  (should-not (gmacs-test--rules
               "new WebSocket('ws://' + location.host + '/ws');" 'js))
  (should (memq 'remote-websocket
                (gmacs-test--rules
                 "new WebSocket('ws://127.0.0.1.evil.example/');" 'js))))

(ert-deftest gmacs-test-url-scanner-reports-lines ()
  "Violations carry the 1-based line, which comment blanking preserves."
  (let ((v (gmacs-test-scan-asset-source
            "/* one\n two */\nvar a = 1;\nvar u = 'https://e.com';\n" 'js)))
    (should (= 1 (length v)))
    (should (= 4 (plist-get (car v) :line)))))

;;;; The browser client's gesture contract (API.org 8.8), read from gmacs.js
;;
;; gmacs.js has no JavaScript test runner: these tests read the shipped
;; source, and where a gesture names an Emacs command they run that command
;; through the same elisp entry point the protocol uses.

(defun gmacs-test-js--source ()
  "Return the shipped gmacs.js with its comments blanked."
  (let ((file (gmacs-test-package-file "assets/gmacs.js")))
    (unless (file-readable-p file)
      (error "Gmacs API missing: assets/gmacs.js"))
    (gmacs-test-strip-comments
     (with-temp-buffer
       (insert-file-contents file)
       (buffer-string))
     'js)))

(defun gmacs-test-js--function (name)
  "Return the text of the top-level function NAME in gmacs.js.
Functions in that file are declared at two spaces of indentation and
closed by a brace at the same indentation."
  (let ((src (gmacs-test-js--source)))
    (unless (string-match (format "^  function %s(" (regexp-quote name)) src)
      (error "gmacs.js has no function %s" name))
    (let* ((beg (match-beginning 0))
           (end (string-match "^  }$" src beg)))
      (unless end (error "gmacs.js function %s is not closed" name))
      (substring src beg end))))

(defun gmacs-test-js--constant (name)
  "Return the literal that gmacs.js assigns to the constant NAME, a string.
A quoted literal is returned without its quotes."
  (let ((src (gmacs-test-js--source)))
    (unless (string-match
             (format "^  var %s = \\(?:'\\([^'\n]*\\)'\\|\\([0-9]+\\)\\);"
                     (regexp-quote name))
             src)
      (error "gmacs.js has no literal constant %s" name))
    (or (match-string 1 src) (match-string 2 src))))

(ert-deftest gmacs-test-js-invokes-only-interactive-commands ()
  "Every command gmacs.js names in an `invoke' is an interactive command.
`gmacs-actions-invoke' refuses anything that is not `commandp', so a plain
function there, as `insert' once was for the chat composer, silently drops
the gesture."
  (gmacs-test-require-api 'gmacs-actions-invoke)
  (let ((src (gmacs-test-js--source))
        (start 0)
        (names (list (gmacs-test-js--constant "COMPOSER_INSERT_COMMAND")))
        (bad nil))
    (while (string-match
            "\\(?:invokeCommand(\\|command: \\)'\\([^'\n]+\\)'" src start)
      (push (match-string 1 src) names)
      (setq start (match-end 0)))
    ;; The scan must have found the gestures it exists to check.
    (should (member "save-buffer" names))
    (should (member "gmacs-follow-link" names))
    (dolist (name (seq-uniq names))
      (let ((symbol (intern-soft name)))
        (unless (and symbol (commandp symbol))
          (push name bad))))
    (should-not bad)))

(ert-deftest gmacs-test-js-composer-text-reaches-the-end-of-the-buffer ()
  "The composer's `invoke' inserts its text at the end of the buffer.
The command and the position are read from gmacs.js and the arguments
take the same road as on the wire: JSON, then `gmacs-actions-invoke'.
Point is parked at the top first, because the browser's idea of where
the buffer ends is only as new as its last full model."
  (gmacs-test-require-api 'gmacs-actions-invoke)
  (let* ((command (gmacs-test-js--constant "COMPOSER_INSERT_COMMAND"))
         (position (gmacs-test-js--constant "BUFFER_END_POSITION"))
         (text "hello \\ there, Caps\nsecond line\twith a tab")
         (wire (json-serialize
                (vector (string-to-number position)
                        (string-to-number position)
                        text)))
         (args (json-parse-string wire :array-type 'array))
         (buffer (generate-new-buffer " *gmacs-test-composer*")))
    (should (integerp (aref args 0)))
    (should (= (aref args 0) (string-to-number position)))
    (should (commandp (intern-soft command)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "earlier output\nprompt> ")
            (goto-char (point-min)))
          (let ((result (gmacs-test-call 'gmacs-actions-invoke
                                         buffer command args nil)))
            (should (plist-member result :ok))
            (should-not (plist-member result :error)))
          (with-current-buffer buffer
            (should (equal (concat "earlier output\nprompt> " text)
                           (buffer-string)))
            (should (= (point) (point-max)))))
      (kill-buffer buffer))))

(ert-deftest gmacs-test-js-composer-does-not-call-insert ()
  "The composer sends its text with the interactive insert command."
  (let ((body (gmacs-test-js--function "sendComposer")))
    (should-not (string-match-p "invokeCommand('insert'" body))
    (should (string-match-p "command: COMPOSER_INSERT_COMMAND" body))
    (should (string-match-p "BUFFER_END_POSITION, BUFFER_END_POSITION, text"
                            body))))

(ert-deftest gmacs-test-js-destructive-keystroke-asks-first ()
  "A keystroke bound to a destructive action opens the confirmation first.
API.org 8.8: a destructive action never sends its message directly.  The
`key' message is built in exactly one place, `sendKey', and that place
looks the keys up among the model's destructive actions and goes through
`confirmThen' when confirmation is on."
  (let ((src (gmacs-test-js--source))
        (send-key (gmacs-test-js--function "sendKey"))
        (lookup (gmacs-test-js--function "destructiveActionForKeys"))
        (count 0)
        (start 0))
    (while (string-match "type: 'key'" src start)
      (setq count (1+ count)
            start (match-end 0)))
    (should (= 1 count))
    (should (string-match-p "type: 'key'" send-key))
    (should (string-match-p "destructiveActionForKeys(keys)" send-key))
    (should (string-match-p "confirmEnabled()" send-key))
    (should (string-match-p "confirmThen(" send-key))
    (should (string-match-p "action\\.destructive !== true" lookup))
    (should (string-match-p "action\\.binding" lookup))))

(ert-deftest gmacs-test-js-never-sends-a-remembered-point ()
  "No gesture sends the point of the last full model back as its `pos'.
A patch carries ops only (API.org 7.3), so after one the page's copy of
point is of unknown age, and `invoke' moves point to `pos' before the
command runs: Save used to drag point back to where it was at attach."
  (let ((src (gmacs-test-js--source)))
    (should-not (string-match-p "buffer\\.point *: *null" src))
    (should-not (string-match-p "return state\\.model\\.buffer\\.point" src))
    (should (string-match-p "invokeCommand('save-buffer', \\[\\], null," src))))

(ert-deftest gmacs-test-js-patch-marks-buffer-metadata-stale ()
  "After a patch the status bar stops presenting the old point as current,
and the modified and read-only flags are refreshed from the listing."
  (let ((on-patch (gmacs-test-js--function "onPatch"))
        (on-model (gmacs-test-js--function "onModel"))
        (on-buffers (gmacs-test-js--function "onBuffers"))
        (sync (gmacs-test-js--function "syncActiveBufferMeta"))
        (refresh (gmacs-test-js--function "scheduleBufferRefresh"))
        (status (gmacs-test-js--function "renderStatusBar")))
    (should (string-match-p "state\\.metaStale = true" on-patch))
    (should (string-match-p "scheduleBufferRefresh()" on-patch))
    (should (string-match-p "state\\.metaStale = false" on-model))
    (should (string-match-p "type: 'list-buffers'" refresh))
    (should (string-match-p "syncActiveBufferMeta()" on-buffers))
    (should (string-match-p "held\\.modified = b\\.modified" sync))
    (should (string-match-p "held\\.readOnly = b\\.readOnly" sync))
    (should (string-match-p "buffer && region && !state\\.metaStale" status))))

(ert-deftest gmacs-test-js-export-panel-offers-outline-formats-to-org-only ()
  "The export panel offers outline formats only where the daemon has some.
`gmacs-export-formats' answers the empty list for an outline outside
`org-mode', so the panel must not fall through to the outline formats for
a Magit or `outline-mode' buffer."
  (gmacs-test-require-api 'gmacs-export-formats)
  (let ((body (gmacs-test-js--function "openExport")))
    (should (string-match-p
             (concat "if (category === 'outline') {[ \n]*"
                     "if (ORG_EXPORT_MODES\\[str(buffer\\.majorMode)\\] === true) {")
             body))
    (should-not (string-match-p "=== 'org-mode') {" body)))
  ;; What the panel mirrors.
  (with-temp-buffer
    (delay-mode-hooks (outline-mode))
    (should-not (gmacs-test-call 'gmacs-export-formats "outline")))
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (should (= 3 (length (gmacs-test-call 'gmacs-export-formats "outline"))))))

(ert-deftest gmacs-test-js-every-typed-key-goes-through-the-confirming-sender ()
  "A key typed in the view reaches Emacs only through `sendKey', unmarked.
`sendKey' skips the destructive lookup for OPTIONS.literal, which exists
for composer text typed into a terminal.  The keyboard path, `pushKey',
must never pass it, or C-c C-d would again end a session unasked, and
nothing outside `sendComposer' may pass it either."
  (let ((src (gmacs-test-js--source))
        (push-key (gmacs-test-js--function "pushKey"))
        (composer (gmacs-test-js--function "sendComposer"))
        (start 0)
        (calls 0)
        (literal 0)
        (composer-literal 0))
    (while (string-match "sendKey(\\(?:sequence\\|pending\\), keyPosition())"
                         push-key start)
      (setq calls (1+ calls)
            start (match-end 0)))
    ;; The completed sequence and the timed-out prefix.
    (should (= 2 calls))
    (should-not (string-match-p "literal" push-key))
    (should-not (string-match-p "send(" push-key))
    (setq start 0)
    (while (string-match "literal: true" src start)
      (setq literal (1+ literal)
            start (match-end 0)))
    (setq start 0)
    (while (string-match "literal: true" composer start)
      (setq composer-literal (1+ composer-literal)
            start (match-end 0)))
    (should (> composer-literal 0))
    (should (= literal composer-literal))))

(ert-deftest gmacs-test-js-destructive-keystroke-has-a-binding-to-match ()
  "The model gives the page what the keystroke check needs.
The page compares the typed keys with each destructive action's binding,
so the action for C-c C-d in a comint buffer must arrive with both its
`:destructive' verdict and that binding."
  (gmacs-test-require-api 'gmacs-actions-for-buffer)
  (require 'comint)
  (let ((buffer (generate-new-buffer " *gmacs-test-comint-keys*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer (delay-mode-hooks (comint-mode)))
          (let ((found nil))
            (seq-doseq (action (gmacs-test-call 'gmacs-actions-for-buffer buffer))
              (when (equal (plist-get action :id) "comint-send-eof")
                (setq found action)))
            (should found)
            (should (eq t (plist-get found :destructive)))
            (should (equal "C-c C-d" (plist-get found :binding)))))
      (kill-buffer buffer))))

(ert-deftest gmacs-test-js-returning-to-the-page-refreshes-the-listing ()
  "Coming back to the page asks for the buffer listing again.
A save made in Emacs itself changes no node, so no patch follows it; the
listing is then the only message that can clear \"Unsaved changes\"."
  (let ((src (gmacs-test-js--source))
        (refresh (gmacs-test-js--function "refreshBuffersOnReturn")))
    (should (string-match-p "type: 'list-buffers'" refresh))
    (should (string-match-p "state\\.authenticated" refresh))
    (should (string-match-p
             "addEventListener('focus', function () { refreshBuffersOnReturn(); })"
             src))
    (should (string-match-p
             "if (!document\\.hidden) { refreshBuffersOnReturn(); }" src))))

(provide 'gmacs-test-invariants)

;;; gmacs-test-invariants.el ends here
