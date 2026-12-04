;;; gmacs-test-scan.el --- Static source and asset scanners for Gmacs invariants  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Pure scanners used by the invariants I1 and I3 and unit-tested by the
;; harness self-tests.  They need no part of the package, so they run, and
;; are proven, even before any module has landed.  This file defines no
;; tests.
;;
;; I1 (API.org 2, 6.2, 6.3): `gmacs-test-read-forms' reads an elisp file
;; with the Lisp reader, which discards comments, and the walkers below
;; look only at symbols and call forms, which ignores docstrings and
;; string literals.  So "outside comments and docstrings" is exact rather
;; than a regexp approximation.
;;
;; I3 (TESTING.org 3, API.org 8.7, 11.15): `gmacs-test-strip-comments'
;; blanks comments per language while preserving every newline, so line
;; numbers survive; `gmacs-test-scan-asset-source' then reports every
;; external reference left.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'lisp-mnt)

;;;; Elisp source (I1)

(defconst gmacs-test-forbidden-httpd-symbols
  '(simple-httpd httpd-host httpd-port httpd-start httpd-stop
                 httpd-running-p defservlet defservlet*)
  "Symbols no Gmacs source may mention outside comments and docstrings.
API.org 2: no `require' of simple-httpd, no reference to its globals or
entry points, and no `defservlet'.  The user's init sets `httpd-host' to
\"0.0.0.0\" globally, so any of these is a route to a public listener.")

(defun gmacs-test-read-forms (file)
  "Return every top-level form in the elisp FILE, in order.
The Lisp reader drops comments.  A file that cannot be read signals."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (goto-char (point-min))
    (let ((forms nil))
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun gmacs-test-read-forms-from-string (string)
  "Return every top-level form in the elisp source STRING, in order."
  (with-temp-buffer
    (insert string)
    (goto-char (point-min))
    (let ((forms nil))
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun gmacs-test--walk (form fn &optional depth)
  "Call FN on FORM and on every cons, vector element and atom inside it.
DEPTH bounds the recursion."
  (let ((depth (or depth 0)))
    (when (< depth 400)
      (funcall fn form)
      (cond
       ((consp form)
        (let ((tail form))
          (while (consp tail)
            (gmacs-test--walk (car tail) fn (1+ depth))
            (setq tail (cdr tail)))
          (when tail
            (gmacs-test--walk tail fn (1+ depth)))))
       ((or (vectorp form) (recordp form))
        (dotimes (i (length form))
          (gmacs-test--walk (aref form i) fn (1+ depth))))))))

(defun gmacs-test-forbidden-symbols-in-forms (forms)
  "Return the forbidden httpd symbols mentioned anywhere in FORMS.
Strings are never inspected, so docstrings and messages do not count;
comments never reach here because the reader dropped them."
  (let ((found nil))
    (gmacs-test--walk forms
                      (lambda (x)
                        (when (and (symbolp x)
                                   (memq x gmacs-test-forbidden-httpd-symbols))
                          (cl-pushnew x found))))
    (nreverse found)))

(defun gmacs-test-calls-in-forms (forms head)
  "Return every list in FORMS whose car is the symbol HEAD."
  (let ((calls nil))
    (gmacs-test--walk forms
                      (lambda (x)
                        (when (and (consp x) (eq (car x) head))
                          (push x calls))))
    (nreverse calls)))

(defun gmacs-test--keyword-value (args key)
  "Return (VALUE) for keyword KEY in the call argument list ARGS, or nil.
Scans pairwise from the first keyword, so a leading positional argument
is tolerated."
  (let ((tail (seq-drop-while (lambda (x) (not (keywordp x))) args))
        (found nil))
    (while (and tail (not found))
      (if (eq (car tail) key)
          (setq found (list (cadr tail)))
        (setq tail (cddr tail))))
    found))

(defun gmacs-test-listener-call-problems (forms)
  "Return a list of problems with the listener call sites in FORMS.
API.org 6.2 and 6.3 require the literal string \"127.0.0.1\" as :host at
both call sites: every `make-network-process' with :server, at least one
of which is named \"gmacs-http\", and every `websocket-server' call, of
which there must be at least one.  An empty result means compliant."
  (let ((problems nil)
        (servers (seq-filter
                  (lambda (call)
                    (car (gmacs-test--keyword-value (cdr call) :server)))
                  (gmacs-test-calls-in-forms forms 'make-network-process)))
        (websockets (seq-filter
                     (lambda (call) (cdr call))
                     (gmacs-test-calls-in-forms forms 'websocket-server))))
    (unless (seq-some (lambda (call)
                        (equal (gmacs-test--keyword-value (cdr call) :name)
                               '("gmacs-http")))
                      servers)
      (push "no make-network-process server call named \"gmacs-http\"" problems))
    (dolist (call servers)
      (let ((host (gmacs-test--keyword-value (cdr call) :host)))
        (unless (equal host '("127.0.0.1"))
          (push (format "make-network-process server with :host %S, not the literal \"127.0.0.1\""
                        (car host))
                problems))))
    (unless websockets
      (push "no websocket-server call" problems))
    (dolist (call websockets)
      (let ((host (gmacs-test--keyword-value (cddr call) :host)))
        (unless (equal host '("127.0.0.1"))
          (push (format "websocket-server with :host %S, not the literal \"127.0.0.1\""
                        (car host))
                problems))))
    (nreverse problems)))

(defun gmacs-test-package-requires (file)
  "Return the parsed Package-Requires header of the elisp FILE, or nil."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (let ((lines (lm-header-multiline "package-requires")))
      (and lines
           (car (read-from-string (mapconcat #'identity lines " ")))))))

;;;; Comment stripping (I3)

(defun gmacs-test--blank (out start end)
  "Overwrite OUT from START to END with spaces, keeping newlines."
  (cl-loop for i from start below (min end (length out))
           unless (eq (aref out i) ?\n)
           do (aset out i ?\s)))

(defun gmacs-test--skip-quoted (src i)
  "Return the index just past the string literal in SRC opening at I.
Handles backslash escapes.  An unterminated literal ends at a newline."
  (let ((quote (aref src i))
        (n (length src))
        (j (1+ i))
        (done nil))
    (while (and (< j n) (not done))
      (let ((c (aref src j)))
        (cond ((eq c ?\\) (setq j (+ j 2)))
              ((eq c quote) (setq j (1+ j) done t))
              ((eq c ?\n) (setq done t))
              (t (setq j (1+ j))))))
    (min j n)))

(defun gmacs-test--skip-template (src i)
  "Return the index just past the JS template literal in SRC opening at I.
Nested ${...} expressions are skipped with their own strings and braces."
  (let ((n (length src))
        (j (1+ i))
        (done nil))
    (while (and (< j n) (not done))
      (let ((c (aref src j)))
        (cond
         ((eq c ?\\) (setq j (+ j 2)))
         ((eq c ?`) (setq j (1+ j) done t))
         ((and (eq c ?$) (< (1+ j) n) (eq (aref src (1+ j)) ?{))
          (let ((depth 1))
            (setq j (+ j 2))
            (while (and (< j n) (> depth 0))
              (let ((d (aref src j)))
                (cond ((memq d '(?\" ?\')) (setq j (gmacs-test--skip-quoted src j)))
                      ((eq d ?`) (setq j (gmacs-test--skip-template src j)))
                      ((eq d ?{) (setq depth (1+ depth) j (1+ j)))
                      ((eq d ?}) (setq depth (1- depth) j (1+ j)))
                      (t (setq j (1+ j))))))))
         (t (setq j (1+ j))))))
    (min j n)))

(defconst gmacs-test--js-regex-keywords
  '("return" "typeof" "instanceof" "in" "of" "new" "delete" "void" "throw"
    "case" "do" "else" "yield" "await")
  "JS keywords after which a slash begins a regular expression literal.")

(defun gmacs-test--js-regex-start-p (out i)
  "Return non-nil when the slash at I in OUT begins a regex literal.
OUT is the source with earlier comments already blanked.  The decision is
the usual heuristic on the previous significant token."
  (let ((j (1- i)))
    (while (and (>= j 0) (memq (aref out j) '(?\s ?\t ?\n ?\r)))
      (setq j (1- j)))
    (if (< j 0)
        t
      (let ((c (aref out j)))
        (cond
         ((or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))
              (and (>= c ?0) (<= c ?9)) (memq c '(?_ ?$)))
          (let ((end (1+ j)))
            (while (and (>= j 0)
                        (let ((d (aref out j)))
                          (or (and (>= d ?a) (<= d ?z)) (and (>= d ?A) (<= d ?Z))
                              (and (>= d ?0) (<= d ?9)) (memq d '(?_ ?$)))))
              (setq j (1- j)))
            (member (substring out (1+ j) end) gmacs-test--js-regex-keywords)))
         ((memq c '(?\) ?\] ?\" ?\' ?`)) nil)
         (t t))))))

(defun gmacs-test--skip-regex (src i)
  "Return the index just past the JS regex literal in SRC opening at I.
Returns (1+ I) when no closing slash occurs before the end of the line,
in which case the slash was division after all."
  (let ((n (length src))
        (j (1+ i))
        (in-class nil)
        (end nil))
    (while (and (< j n) (not end))
      (let ((c (aref src j)))
        (cond ((eq c ?\n) (setq end 'abort))
              ((eq c ?\\) (setq j (+ j 2)))
              ((eq c ?\[) (setq in-class t j (1+ j)))
              ((eq c ?\]) (setq in-class nil j (1+ j)))
              ((and (eq c ?/) (not in-class)) (setq end (1+ j)))
              (t (setq j (1+ j))))))
    (if (integerp end)
        (progn
          (while (and (< end n)
                      (let ((c (aref src end))) (and (>= c ?a) (<= c ?z))))
            (setq end (1+ end)))
          end)
      (1+ i))))

(defun gmacs-test-strip-js-comments (src)
  "Return SRC with every JavaScript comment blanked, newlines kept.
String, template and regex literals are recognised, so \"//\" inside them
is not mistaken for a comment."
  (let ((out (copy-sequence src))
        (n (length src))
        (i 0))
    (while (< i n)
      (let ((c (aref src i))
            (next (and (< (1+ i) n) (aref src (1+ i)))))
        (cond
         ((memq c '(?\" ?\')) (setq i (gmacs-test--skip-quoted src i)))
         ((eq c ?`) (setq i (gmacs-test--skip-template src i)))
         ((and (eq c ?/) (eq next ?/))
          (let ((eol (or (string-search "\n" src i) n)))
            (gmacs-test--blank out i eol)
            (setq i eol)))
         ((and (eq c ?/) (eq next ?*))
          (let* ((close (string-search "*/" src (+ i 2)))
                 (end (if close (+ close 2) n)))
            (gmacs-test--blank out i end)
            (setq i end)))
         ((and (eq c ?/) (gmacs-test--js-regex-start-p out i))
          (setq i (gmacs-test--skip-regex src i)))
         (t (setq i (1+ i))))))
    out))

(defun gmacs-test-strip-css-comments (src)
  "Return SRC with every CSS /* */ comment blanked, newlines kept.
Quoted strings are recognised.  CSS has no // comments."
  (let ((out (copy-sequence src))
        (n (length src))
        (i 0))
    (while (< i n)
      (let ((c (aref src i))
            (next (and (< (1+ i) n) (aref src (1+ i)))))
        (cond
         ((memq c '(?\" ?\')) (setq i (gmacs-test--skip-quoted src i)))
         ((and (eq c ?/) (eq next ?*))
          (let* ((close (string-search "*/" src (+ i 2)))
                 (end (if close (+ close 2) n)))
            (gmacs-test--blank out i end)
            (setq i end)))
         (t (setq i (1+ i))))))
    out))

(defun gmacs-test-strip-html-comments (src)
  "Return SRC with HTML comments blanked, newlines kept.
The bodies of <script> and <style> elements are not HTML: they are
stripped as JavaScript and CSS respectively, and an <!-- inside them is
left alone."
  (let ((out (copy-sequence src))
        (n (length src))
        (i 0)
        (case-fold-search t))
    (while (and (< i n)
                (string-match "<!--\\|<\\(script\\|style\\)\\b" src i))
      (let ((start (match-beginning 0))
            (element (and (match-beginning 1) (downcase (match-string 1 src)))))
        (if (null element)
            (let* ((close (string-search "-->" src (+ start 4)))
                   (end (if close (+ close 3) n)))
              (gmacs-test--blank out start end)
              (setq i end))
          (let* ((open-end (or (string-search ">" src start) n))
                 (body-start (min n (1+ open-end)))
                 (close (and (string-match (concat "</" element "\\b")
                                           src body-start)
                             (match-beginning 0)))
                 (body-end (or close n))
                 (body (substring src body-start body-end))
                 (stripped (if (equal element "script")
                               (gmacs-test-strip-js-comments body)
                             (gmacs-test-strip-css-comments body))))
            (dotimes (k (length stripped))
              (aset out (+ body-start k) (aref stripped k)))
            (setq i (max (1+ start) body-end))))))
    out))

(defun gmacs-test-strip-comments (src type)
  "Return SRC with comments blanked according to TYPE.
TYPE is one of the symbols `html', `css' or `js'."
  (pcase type
    ('html (gmacs-test-strip-html-comments src))
    ('css (gmacs-test-strip-css-comments src))
    ('js (gmacs-test-strip-js-comments src))
    (_ (error "Unknown asset type: %S" type))))

;;;; External-reference rules (I3)

(defconst gmacs-test--absolute-start
  "\\(?://\\|[A-Za-z][A-Za-z0-9+.-]*:\\)"
  "Regexp for the start of a URL that is not relative to the page.
Either protocol-relative \"//\" or a scheme followed by a colon.")

(defun gmacs-test--local-websocket-rest-p (rest)
  "Return non-nil when REST, the text after \"ws://\", names this machine.
Allowed: 127.0.0.1 or localhost followed by a port, path or the end of the
literal, or a host built from location.host / location.hostname."
  (let ((case-fold-search nil))
    (or (string-match-p
         "\\`\\(?:127\\.0\\.0\\.1\\|localhost\\)\\(?:[:/'\"`]\\|\\'\\)" rest)
        (string-match-p
         "\\`\\${\\(?:window\\.\\)?location\\.host\\(?:name\\)?}" rest)
        (string-match-p
         "\\`['\"]\\s-*\\+\\s-*\\(?:window\\.\\)?location\\.host\\(?:name\\)?\\b"
         rest))))

(defun gmacs-test--line-at (string pos)
  "Return the 1-based line number of POS in STRING."
  (1+ (cl-count ?\n string :end pos)))

(defun gmacs-test--line-text (string pos)
  "Return the trimmed line of STRING containing POS, at most 120 chars."
  (let* ((bol (let ((p (and (> pos 0)
                            (string-search "\n" (reverse
                                                 (substring string 0 pos))))))
                (if p (- pos p) 0)))
         (eol (or (string-search "\n" string pos) (length string)))
         (line (string-trim (substring string bol eol))))
    (if (> (length line) 120) (concat (substring line 0 117) "...") line)))

(defun gmacs-test--violation (stripped pos rule)
  "Return a violation plist for RULE at POS in STRIPPED."
  (list :rule rule
        :line (gmacs-test--line-at stripped pos)
        :text (gmacs-test--line-text stripped pos)))

(defun gmacs-test--scan-regexp (stripped regexp rule &optional predicate)
  "Return violations of RULE for every match of REGEXP in STRIPPED.
When PREDICATE is given it is called with the match data set and the
match counts only when it returns non-nil."
  (let ((case-fold-search t)
        (start 0)
        (found nil))
    (while (string-match regexp stripped start)
      (let ((pos (match-beginning 0))
            (end (match-end 0)))
        (when (or (null predicate) (funcall predicate))
          (push (gmacs-test--violation stripped pos rule) found))
        (setq start (max end (1+ pos)))))
    (nreverse found)))

(defun gmacs-test-scan-stripped (stripped)
  "Return every external-reference violation in the comment-free STRIPPED.
Rules, each reported with its line:
  `http-url'               any http:// or https://
  `absolute-url'           any other SCHEME:// except a local ws://
  `remote-websocket'       wss://, or ws:// to anything but this machine
  `css-import-absolute'    @import url(...) or @import \"...\" off-origin
  `css-url-absolute'       url(...) with an absolute or // target
  `html-stylesheet-absolute' <link rel=stylesheet> with an absolute href
  `html-attribute-absolute' src/href/action/... with an absolute target
  `request-absolute'       fetch( / new WebSocket( / new EventSource( /
                           import( / importScripts( / sendBeacon( /
                           new Worker( with an absolute literal URL
  `xhr-absolute'           XMLHttpRequest .open(METHOD, absolute URL)
  `module-import-absolute' import ... from \"//...\" and the like"
  (let ((case-fold-search t)
        (absolute gmacs-test--absolute-start))
    (append
     (gmacs-test--scan-regexp stripped "\\bhttps?://" 'http-url)
     (gmacs-test--scan-regexp
      stripped "\\b\\([A-Za-z][A-Za-z0-9+.-]*\\)://" 'absolute-url
      (lambda ()
        (not (member (downcase (match-string 1 stripped))
                     '("http" "https" "ws" "wss")))))
     (gmacs-test--scan-regexp
      stripped "\\b\\(wss?\\)://" 'remote-websocket
      (lambda ()
        (or (equal (downcase (match-string 1 stripped)) "wss")
            (not (gmacs-test--local-websocket-rest-p
                  (substring stripped (match-end 0)
                             (min (length stripped) (+ (match-end 0) 64))))))))
     (gmacs-test--scan-regexp
      stripped
      (concat "@import\\s-+\\(?:url(\\s-*\\)?['\"]?\\s-*" absolute)
      'css-import-absolute
      (lambda () (not (string-match-p "data:\\'" (match-string 0 stripped)))))
     (gmacs-test--scan-regexp
      stripped (concat "\\burl(\\s-*['\"]?\\s-*" absolute) 'css-url-absolute
      (lambda () (not (string-match-p "data:\\'" (match-string 0 stripped)))))
     (gmacs-test--scan-regexp
      stripped "<link\\b[^>]*>" 'html-stylesheet-absolute
      (lambda ()
        (let ((tag (match-string 0 stripped)))
          (and (string-match-p "\\brel\\s-*=\\s-*['\"]?[^'\">]*stylesheet" tag)
               (string-match-p
                "\\bhref\\s-*=\\s-*['\"]?\\s-*\\(?://\\|[A-Za-z][A-Za-z0-9+.-]*://\\)"
                tag)))))
     (gmacs-test--scan-regexp
      stripped
      (concat "\\b\\(?:src\\|href\\|action\\|formaction\\|poster\\|srcset\\|data\\)"
              "\\s-*=\\s-*['\"]?\\s-*\\(?://\\|[A-Za-z][A-Za-z0-9+.-]*://\\)")
      'html-attribute-absolute)
     (gmacs-test--scan-regexp
      stripped
      (concat "\\(\\bfetch\\|\\bnew\\s-+\\(?:WebSocket\\|EventSource\\|Worker\\|SharedWorker\\)"
              "\\|\\bimport\\|\\bimportScripts\\|\\bsendBeacon\\)"
              "\\s-*(\\s-*[`'\"]\\(" absolute "\\)")
      'request-absolute
      (lambda ()
        (let ((callee (match-string 1 stripped))
              (rest (substring stripped (match-beginning 2)
                               (min (length stripped)
                                    (+ (match-beginning 2) 80)))))
          (not (and (string-match-p "WebSocket" callee)
                    (string-match-p "\\`ws://" rest)
                    (gmacs-test--local-websocket-rest-p (substring rest 5)))))))
     (gmacs-test--scan-regexp
      stripped
      (concat "\\.open\\s-*(\\s-*[`'\"][A-Za-z]+[`'\"]\\s-*,\\s-*[`'\"]"
              absolute)
      'xhr-absolute)
     (gmacs-test--scan-regexp
      stripped
      (concat "\\(?:\\bfrom\\|\\bimport\\)\\s-*[`'\"]" absolute)
      'module-import-absolute))))

(defun gmacs-test-scan-asset-source (src type)
  "Return the external-reference violations in asset source SRC of TYPE.
TYPE is `html', `css' or `js'.  Comments are stripped first, so a URL in
a comment is ignored; see `gmacs-test-scan-stripped' for the rules."
  (gmacs-test-scan-stripped (gmacs-test-strip-comments src type)))

(defun gmacs-test-asset-type (file)
  "Return the asset type symbol for FILE's extension, or nil."
  (let ((ext (downcase (or (file-name-extension file) ""))))
    (cond ((member ext '("html" "htm")) 'html)
          ((equal ext "css") 'css)
          ((member ext '("js" "mjs")) 'js))))

(defun gmacs-test-asset-files (directory)
  "Return every .html, .css and .js file under DIRECTORY, recursively."
  (and (file-directory-p directory)
       (sort (directory-files-recursively
              directory "\\.\\(?:html?\\|css\\|m?js\\)\\'")
             #'string<)))

(defun gmacs-test-scan-asset-file (file)
  "Return FILE's violations, each plist extended with :file."
  (let ((src (with-temp-buffer
               (let ((coding-system-for-read 'utf-8))
                 (insert-file-contents file))
               (buffer-string))))
    (mapcar (lambda (v) (append (list :file (file-name-nondirectory file)) v))
            (gmacs-test-scan-asset-source src (gmacs-test-asset-type file)))))

(provide 'gmacs-test-scan)

;;; gmacs-test-scan.el ends here
