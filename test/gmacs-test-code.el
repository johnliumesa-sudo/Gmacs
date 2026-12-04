;;; gmacs-test-code.el --- Tests for the Gmacs code extractor, face map and Save  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 7, row feat/code: face-to-span mapping; Save marks
;; the buffer unmodified; highlighting present.  The module under test is
;; gmacs-code.el (API.org 10.9), together with the closed face map of
;; API.org 8.6 (`gmacs-face-class', in gmacs-core.el) that every span's
;; :face is drawn from.
;;
;; The face oracle is independent of the package.  `gmacs-test-code--face-table'
;; is a verbatim copy of the API.org 8.6 table, and
;; `gmacs-test-code--expected-class-at' reads the `face' and
;; `font-lock-face' text properties straight off the buffer.  Every
;; character of every span is checked against that oracle, so a span whose
;; class is wrong, missing, or invented fails, whatever the package's own
;; `gmacs-faces-at' believes.  Test buffers carry no face overlays.
;;
;; The merge rule checked is API.org 10.2's "one span per maximal run of
;; identical face": two adjacent spans on the same line never carry the
;; same :face and :link, so a comment delimiter and the comment body (two
;; Emacs faces, one class) become one span.
;;
;; Save is tested three ways: `gmacs-code-save-buffer' directly, and the
;; browser's #gmacs-save-button gesture, which API.org 8.8 maps to
;; `invoke' "save-buffer", driven through `gmacs-protocol-handle' and
;; compared with running `save-buffer' directly on an identical twin
;; buffer (TESTING.org section 5, command mapping).  The protocol tests
;; use a fake client: `gmacs-server-send' is stubbed to capture each
;; message after a round trip through `gmacs-json-encode' and
;; `gmacs-json-decode', so what is asserted is the wire form.  No listener
;; is started, and the protocol's per-client state table is bound fresh
;; so the fake client does not outlive the test.  A Save of a buffer with
;; no file must refuse without ever reaching the filename prompt, which
;; in a frameless daemon would block Emacs instead of returning an error.
;;
;; Every file these tests write lives in a fresh directory under
;; `temporary-file-directory' that is deleted afterwards; backups, lock
;; files, auto-save and the user's save hooks are disabled, and the
;; filename prompt is stubbed so that a Save that tries to invent a file
;; name is detected instead of hanging the daemon.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

(defvar gmacs-command-filter-functions)
(defvar read-file-name-function)
(defvar font-lock-fontified)
(defvar gmacs--protocol-state)

;;;; The API.org 8.6 oracle

(defconst gmacs-test-code--face-table
  '((font-lock-keyword-face            . "gmacs-face--keyword")
    (font-lock-string-face             . "gmacs-face--string")
    (font-lock-comment-face            . "gmacs-face--comment")
    (font-lock-comment-delimiter-face  . "gmacs-face--comment")
    (font-lock-doc-face                . "gmacs-face--doc")
    (font-lock-doc-markup-face         . "gmacs-face--doc")
    (font-lock-function-name-face      . "gmacs-face--function")
    (font-lock-function-call-face      . "gmacs-face--function")
    (font-lock-variable-name-face      . "gmacs-face--variable")
    (font-lock-variable-use-face       . "gmacs-face--variable")
    (font-lock-type-face               . "gmacs-face--type")
    (font-lock-constant-face           . "gmacs-face--constant")
    (font-lock-builtin-face            . "gmacs-face--builtin")
    (font-lock-preprocessor-face       . "gmacs-face--preprocessor")
    (font-lock-negation-char-face      . "gmacs-face--negation")
    (font-lock-number-face             . "gmacs-face--number")
    (font-lock-operator-face           . "gmacs-face--punctuation")
    (font-lock-punctuation-face        . "gmacs-face--punctuation")
    (font-lock-bracket-face            . "gmacs-face--punctuation")
    (font-lock-delimiter-face          . "gmacs-face--punctuation")
    (font-lock-property-name-face      . "gmacs-face--property")
    (font-lock-property-use-face       . "gmacs-face--property")
    (font-lock-warning-face            . "gmacs-face--warning")
    (warning                           . "gmacs-face--warning")
    (error                             . "gmacs-face--error")
    (compilation-error                 . "gmacs-face--error")
    (success                           . "gmacs-face--success")
    (compilation-info                  . "gmacs-face--success")
    (bold                              . "gmacs-face--bold")
    (italic                            . "gmacs-face--italic")
    (underline                         . "gmacs-face--underline")
    (link                              . "gmacs-face--link")
    (button                            . "gmacs-face--link")
    (highlight                         . "gmacs-face--highlight")
    (region                            . "gmacs-face--highlight")
    (match                             . "gmacs-face--highlight")
    (shadow                            . "gmacs-face--muted")
    (diff-added                        . "gmacs-face--added")
    (diff-refine-added                 . "gmacs-face--added")
    (diff-removed                      . "gmacs-face--removed")
    (diff-refine-removed               . "gmacs-face--removed")
    (diff-hunk-header                  . "gmacs-face--diff-header")
    (diff-header                       . "gmacs-face--diff-header")
    (diff-file-header                  . "gmacs-face--diff-header")
    (org-level-1                       . "gmacs-face--heading-1")
    (org-level-2                       . "gmacs-face--heading-2")
    (org-level-3                       . "gmacs-face--heading-3")
    (org-level-4                       . "gmacs-face--heading-4")
    (org-level-5                       . "gmacs-face--heading-5")
    (org-level-6                       . "gmacs-face--heading-6")
    (org-level-7                       . "gmacs-face--heading-7")
    (org-level-8                       . "gmacs-face--heading-8")
    (magit-section-heading             . "gmacs-face--heading-2")
    (magit-branch-local                . "gmacs-face--branch")
    (magit-branch-remote               . "gmacs-face--branch")
    (magit-hash                        . "gmacs-face--hash"))
  "Verbatim copy of the API.org 8.6 face-to-class table.
This is the test's own oracle: it is deliberately not read from the
package, so a package table that drifts from the contract fails.")

(defconst gmacs-test-code--unmapped-faces
  '(default fixed-pitch variable-pitch mode-line fringe cursor
            font-lock-escape-face font-lock-regexp-grouping-backslash
            font-lock-regexp-grouping-construct font-lock-misc-punctuation-face
            compilation-warning diff-context diff-indicator-added
            org-block org-level-9 magit-section-highlight
            gmacs-test-code-no-such-face)
  "Faces absent from the API.org 8.6 table, which must all map to nil.
Several are near-misses on purpose: a punctuation-like face, a
compilation face, a diff face and a ninth org level that the closed
table does not list.")

(defun gmacs-test-code--expected-class (face)
  "Return the API.org 8.6 class for the face value FACE, or nil.
FACE is a face symbol, a face-name string, an anonymous face plist, or
a possibly improper list of those; for a list the first element that
maps wins."
  (cond
   ((null face) nil)
   ((symbolp face) (cdr (assq face gmacs-test-code--face-table)))
   ((stringp face) (let ((symbol (intern-soft face)))
                     (and symbol (gmacs-test-code--expected-class symbol))))
   ((and (consp face) (keywordp (car face))) nil)
   ((consp face)
    (let ((rest face) (found nil))
      (while (and (consp rest) (not found))
        (setq found (gmacs-test-code--expected-class (car rest)))
        (setq rest (cdr rest)))
      (or found (and rest (gmacs-test-code--expected-class rest)))))
   (t nil)))

(defun gmacs-test-code--expected-class-at (pos)
  "Return the class the character at POS must carry, per API.org 8.6 and 10.2.
The `face' text property is consulted first, then `font-lock-face'."
  (or (gmacs-test-code--expected-class (get-text-property pos 'face))
      (gmacs-test-code--expected-class (get-text-property pos 'font-lock-face))))

;;;; View-model walking

(defun gmacs-test-code--nodes (root type)
  "Return every node of TYPE under ROOT, in document order."
  (let ((found nil))
    (gmacs-test-call 'gmacs-node-walk root
                     (lambda (node _depth)
                       (when (equal (plist-get node :type) type)
                         (push node found))))
    (nreverse found)))

(defun gmacs-test-code--spans (node)
  "Return NODE's :spans as a list."
  (append (plist-get node :spans) nil))

(defun gmacs-test-code--nullable (value)
  "Return VALUE, or nil when it is `:null'."
  (if (eq value :null) nil value))

(defun gmacs-test-code--span-end (span)
  "Return the buffer position just after SPAN's text."
  (+ (plist-get span :pos) (length (plist-get span :text))))

(defun gmacs-test-code--span-at (spans pos)
  "Return the span among SPANS whose text covers buffer position POS."
  (seq-find (lambda (span)
              (and (<= (plist-get span :pos) pos)
                   (< pos (gmacs-test-code--span-end span))))
            spans))

(defun gmacs-test-code--model-modified (model)
  "Return MODEL's :buffer :modified field, as it would go on the wire."
  (plist-get (plist-get model :buffer) :modified))

(defun gmacs-test-code--span-problems (node)
  "Return a list of descriptions of everything wrong with code NODE's spans.
NODE must describe the current buffer.  Checked: span shape (API.org
4.2), span ids (4.5), plain text (3.5), exact contiguous coverage
starting at NODE's :pos (10.2), no span crossing a line boundary
(10.9 \"per-line spans\"), the maximal-run merge rule (10.2), and the
class of every character against the API.org 8.6 oracle.  At most ten
problems are reported."
  (let ((problems nil)
        (node-id (plist-get node :id))
        (expected-pos (plist-get node :pos))
        (previous nil))
    (unless (equal "code" (plist-get node :type))
      (push (format "node %S has type %S, not \"code\"" node-id
                    (plist-get node :type))
            problems))
    (unless (vectorp (plist-get node :spans))
      (push (format "node %S :spans is not a vector" node-id) problems))
    (dolist (span (gmacs-test-code--spans node))
      (let* ((pos (plist-get span :pos))
             (text (plist-get span :text))
             (face (plist-get span :face))
             (link (plist-get span :link)))
        (cond
         ((not (and (equal "span" (plist-get span :type))
                    (integerp pos) (stringp text) (> (length text) 0)))
          (push (format "malformed span %S" span) problems))
         (t
          (let ((end (+ pos (length text))))
            (unless (equal (plist-get span :id)
                           (gmacs-test-call 'gmacs-make-id node-id
                                            (format "s%d" pos)))
              (push (format "span at %d has id %S" pos (plist-get span :id))
                    problems))
            (unless (or (stringp face) (eq face :null))
              (push (format "span at %d has :face %S" pos face) problems))
            (unless (or (stringp link) (eq link :null))
              (push (format "span at %d has :link %S" pos link) problems))
            (unless (eql pos expected-pos)
              (push (format "span at %d, expected one at %S (gap or overlap)"
                            pos expected-pos)
                    problems))
            (unless (and (<= (point-min) pos) (<= end (point-max))
                         (equal text (buffer-substring-no-properties pos end)))
              (push (format "span at %d text %S is not the buffer text there"
                            pos text)
                    problems))
            (unless (equal-including-properties
                     text (substring-no-properties text))
              (push (format "span at %d text carries properties" pos) problems))
            (let ((newline (string-search "\n" text)))
              (when (and newline (< newline (1- (length text))))
                (push (format "span at %d crosses a line boundary: %S" pos text)
                      problems)))
            (when (and previous
                       (not (string-suffix-p "\n" (plist-get previous :text)))
                       (not (string-prefix-p "\n" text))
                       (equal (plist-get previous :face) face)
                       (equal (plist-get previous :link) link))
              (push (format "spans at %d and %d share face %S on one line but \
were not merged" (plist-get previous :pos) pos face)
                    problems))
            (when (and (<= (point-min) pos) (<= end (point-max)))
              (let ((c pos) (bad nil))
                (while (and (< c end) (not bad))
                  (let ((want (gmacs-test-code--expected-class-at c)))
                    (unless (equal want (gmacs-test-code--nullable face))
                      (setq bad (format "char %d %S: expected class %S, span \
at %d has %S" c (buffer-substring-no-properties c (1+ c)) want pos face))))
                  (setq c (1+ c)))
                (when bad (push bad problems))))
            (setq expected-pos end)
            (setq previous span))))))
    (seq-take (nreverse problems) 10)))

(defun gmacs-test-code--whole-region ()
  "Return a region plist covering the whole current buffer."
  (list :start (point-min) :end (point-max) :bufferEnd (point-max)))

;;;; Fixture checks

(defun gmacs-test-code--language-ok-p (expected language)
  "Return non-nil when LANGUAGE satisfies EXPECTED.
EXPECTED is either the exact string or a predicate on LANGUAGE."
  (if (functionp expected)
      (funcall expected language)
    (equal expected language)))

(defun gmacs-test-code--check-fixture (name expected-language min-classes)
  "Assert the code extractor's model of fixture NAME is right.
EXPECTED-LANGUAGE is the language string, or a predicate on it.
MIN-CLASSES is the least number of distinct face classes the model must
show for highlighting to count as present."
  (gmacs-test-require-api 'gmacs-code-extract 'gmacs-code-language
                          'gmacs-extract 'gmacs-node-walk 'gmacs-make-id
                          'gmacs-model-text 'gmacs-text-normalize)
  (gmacs-test-with-fixture name
    (let* ((buffer (current-buffer))
           (region (gmacs-test-code--whole-region))
           (model (gmacs-test-extract buffer region))
           (codes (gmacs-test-code--nodes (plist-get model :view) "code"))
           (language (gmacs-test-call 'gmacs-code-language buffer))
           (spans (apply #'append (mapcar #'gmacs-test-code--spans codes)))
           (faced (seq-filter (lambda (span)
                                (gmacs-test-code--nullable
                                 (plist-get span :face)))
                              spans))
           (classes (seq-uniq (mapcar (lambda (span) (plist-get span :face))
                                      faced)))
           (oracle-classes
            (let ((seen nil))
              (dotimes (i (- (point-max) (point-min)))
                (let ((class (gmacs-test-code--expected-class-at
                              (+ (point-min) i))))
                  (when class (cl-pushnew class seen :test #'equal))))
              seen)))
      ;; Classification: the code extractor claims, at its confidence.
      (should (equal "code" (gmacs-test-model-category model)))
      (should (equal "gmacs-extractor-code"
                     (plist-get (plist-get model :buffer) :extractor)))
      (should (= 0.85 (gmacs-test-model-confidence model)))
      ;; Language: correct for the fixture and carried by every code node.
      (should (gmacs-test-code--language-ok-p expected-language language))
      (should codes)
      (dolist (code codes)
        (should (equal language (plist-get code :language))))
      ;; Face-to-span mapping, merge rule and coverage, node by node.
      (dolist (code codes)
        (should (equal nil (gmacs-test-code--span-problems code))))
      ;; No content lost: the spans account for the whole region.
      (should (equal (gmacs-test-text-normalize
                      (buffer-substring-no-properties (point-min) (point-max)))
                     (gmacs-test-text-normalize
                      (gmacs-test-model-text model))))
      ;; Highlighting present: the fixture has faces, and so does the model.
      (should (>= (length oracle-classes) min-classes))
      (should (>= (length classes) min-classes))
      (should (>= (/ (float (length faced)) (max 1 (length spans))) 0.1))
      ;; The nil trap (API.org 3.3): on the wire a face is a string or null.
      (let ((wire (gmacs-test-json-decode (gmacs-test-json-encode model)))
            (bad nil))
        (dolist (code (gmacs-test-code--nodes (plist-get wire :view) "code"))
          (dolist (span (gmacs-test-code--spans code))
            (let ((face (plist-get span :face)))
              (unless (or (stringp face) (eq face :null))
                (push face bad)))))
        (should (equal nil bad))))))

;;;; Face map units (API.org 8.6)

(ert-deftest gmacs-test-code-face-class-complete-table ()
  "Every face in the API.org 8.6 table maps to exactly its class.
Each face is checked as a symbol, as a face-name string, and as the sole
element of a list, the three shapes `gmacs-face-class' accepts."
  (gmacs-test-require-api 'gmacs-face-class)
  (let ((wrong nil))
    (dolist (row gmacs-test-code--face-table)
      (let ((face (car row)) (class (cdr row)))
        (dolist (shape (list face (symbol-name face) (list face)))
          (let ((got (gmacs-test-call 'gmacs-face-class shape)))
            (unless (equal class got)
              (push (list shape :expected class :got got) wrong))))))
    (should (equal nil wrong))))

(ert-deftest gmacs-test-code-face-class-unmapped-is-nil ()
  "Faces outside the closed API.org 8.6 table map to nil, never a guess."
  (gmacs-test-require-api 'gmacs-face-class)
  (let ((wrong nil))
    (dolist (face gmacs-test-code--unmapped-faces)
      (let ((got (gmacs-test-call 'gmacs-face-class face)))
        (when got (push (cons face got) wrong))))
    (should (equal nil wrong)))
  (should-not (gmacs-test-call 'gmacs-face-class nil))
  (should-not (gmacs-test-call 'gmacs-face-class '(:foreground "red")))
  (should-not (gmacs-test-call 'gmacs-face-class "gmacs-test-code-no-such-face"))
  (should-not (gmacs-test-call 'gmacs-face-class '(default mode-line))))

(ert-deftest gmacs-test-code-face-class-list-first-mapped-wins ()
  "For a list of faces the first element that maps decides the class.
Unmapped leading elements are skipped; a later mapped element never
overrides an earlier one."
  (gmacs-test-require-api 'gmacs-face-class)
  (should (equal "gmacs-face--string"
                 (gmacs-test-call 'gmacs-face-class
                                  '(default font-lock-string-face
                                            font-lock-keyword-face))))
  (should (equal "gmacs-face--keyword"
                 (gmacs-test-call 'gmacs-face-class
                                  '(font-lock-keyword-face
                                    font-lock-string-face))))
  (should (equal "gmacs-face--type"
                 (gmacs-test-call 'gmacs-face-class
                                  '((:weight bold) gmacs-test-code-no-such-face
                                    "font-lock-type-face")))))

;;;; Registration, probe and language (API.org 5.4, 10.9)

(ert-deftest gmacs-test-code-extractor-registered ()
  "The code extractor is registered as API.org 5.4 assigns it.
Name `gmacs-extractor-code', priority 60, category \"code\", callable
probe and extract functions, and a human label for the override picker."
  (gmacs-test-require-api 'gmacs-extractor-get 'gmacs-code-probe
                          'gmacs-code-extract)
  (let ((registration (gmacs-test-call 'gmacs-extractor-get
                                       'gmacs-extractor-code)))
    (should registration)
    (should (eql 60 (plist-get registration :priority)))
    (should (equal "code" (plist-get registration :category)))
    (should (functionp (plist-get registration :probe)))
    (should (functionp (plist-get registration :extract)))
    (should (stringp (plist-get registration :label)))
    (should (> (length (string-trim (plist-get registration :label))) 0))))

(ert-deftest gmacs-test-code-probe-claims-prog-modes-only ()
  "`gmacs-code-probe' answers 0.85 for prog-mode buffers and nil otherwise.
The selection that results for an emacs-lisp buffer is the code
extractor."
  (gmacs-test-require-api 'gmacs-code-probe 'gmacs-select-extractor)
  (dolist (case '((emacs-lisp-mode . 0.85) (python-mode . 0.85)
                  (js-json-mode . 0.85) (text-mode . nil)
                  (fundamental-mode . nil) (special-mode . nil)))
    (with-temp-buffer
      (delay-mode-hooks (funcall (car case)))
      (let ((inhibit-read-only t))
        (insert "x\n"))
      (let ((claim (gmacs-test-call 'gmacs-code-probe (current-buffer))))
        (if (cdr case)
            (should (and (numberp claim) (= (cdr case) claim)))
          (should (equal (list (car case) nil) (list (car case) claim)))))))
  (with-temp-buffer
    (delay-mode-hooks (emacs-lisp-mode))
    (insert "(defun f () 1)\n")
    (should (eq 'gmacs-extractor-code
                (plist-get (gmacs-test-call 'gmacs-select-extractor
                                            (current-buffer))
                           :name)))))

(ert-deftest gmacs-test-code-language-from-major-mode ()
  "`gmacs-code-language' strips -ts-mode/-mode and applies the fixed map.
API.org 10.9: emacs-lisp -> elisp, sh -> shell, js -> javascript,
c++ -> cpp; unmapped names pass through stripped and lowercase; the
tree-sitter suffix is removed whole, never leaving \"-ts\".  The
language is that of BUFFER, so it is asked from a different current
buffer whose own mode would give another answer."
  (gmacs-test-require-api 'gmacs-code-language)
  (let ((wrong nil))
    (dolist (case '((emacs-lisp-mode . "elisp")
                    (sh-mode         . "shell")
                    (js-mode         . "javascript")
                    (js-ts-mode      . "javascript")
                    (c++-mode        . "cpp")
                    (c++-ts-mode     . "cpp")
                    (python-mode     . "python")
                    (python-ts-mode  . "python")
                    (rust-ts-mode    . "rust")
                    (ruby-mode       . "ruby")
                    (GmacsTestLang-mode . "gmacstestlang")))
      (let ((target (generate-new-buffer " *gmacs-test-code-lang*")))
        (unwind-protect
            (progn
              (with-current-buffer target (setq major-mode (car case)))
              (with-temp-buffer
                (setq major-mode 'gmacs-test-code-other-mode)
                (let ((got (gmacs-test-call 'gmacs-code-language target)))
                  (unless (equal (cdr case) got)
                    (push (list (car case) :expected (cdr case) :got got)
                          wrong)))))
          (gmacs-test--kill-buffer-quietly target))))
    (should (equal nil wrong))))

;;;; The code node over a synthetic buffer (API.org 10.9, 8.6)

(defun gmacs-test-code--insert-face-corpus ()
  "Fill the current buffer with one token per face of the 8.6 table.
Return an alist of (TOKEN-POS . EXPECTED-CLASS) for those tokens, plus
the merge and nil cases this file's tests look up by text."
  (let ((expect nil) (i 0))
    (dolist (row gmacs-test-code--face-table)
      (push (cons (point) (cdr row)) expect)
      (insert (propertize (format "t%d" i) 'face (car row)) " x\n")
      (setq i (1+ i)))
    ;; Two Emacs faces, one class: must become one span.
    (insert (propertize ";; " 'face 'font-lock-comment-delimiter-face)
            (propertize "merged" 'face 'font-lock-comment-face) "\n")
    ;; Plain, unmapped and anonymous faces all map to nil: one nil span.
    (insert "aa" (propertize "bb" 'face 'default)
            (propertize "cc" 'face '(:foreground "red")) "dd\n")
    ;; Two different classes side by side: never merged.
    (insert (propertize "kw" 'face 'font-lock-keyword-face)
            (propertize "st" 'face 'font-lock-string-face) "\n")
    ;; A list face, first mapped element wins; font-lock-face is honoured.
    (insert (propertize "lst" 'face '(gmacs-test-code-no-such-face
                                      font-lock-type-face
                                      font-lock-keyword-face))
            " "
            (propertize "flf" 'font-lock-face 'font-lock-constant-face)
            "\n")
    (nreverse expect)))

(defun gmacs-test-code--find (string)
  "Return the buffer position of the first occurrence of STRING."
  (save-excursion
    (goto-char (point-min))
    (and (search-forward string nil t) (match-beginning 0))))

(ert-deftest gmacs-test-code-node-maps-every-face ()
  "`gmacs-code-node' gives each run of text the 8.6 class of its face.
A buffer holds one token per table face, unmapped faces, a list face, a
`font-lock-face' property, and two adjacent faces sharing one class.
The node must be a \"code\" node with id r/pBEG, language \"elisp\", and
spans that cover the buffer exactly with the right class on every
character and same-class runs merged."
  (gmacs-test-require-api 'gmacs-code-node 'gmacs-node-walk 'gmacs-make-id
                          'gmacs-pos-key)
  (with-temp-buffer
    (delay-mode-hooks (emacs-lisp-mode))
    ;; The faces below are the test's input; nothing may refontify them.
    (setq-local font-lock-fontified t)
    (let* ((expect (gmacs-test-code--insert-face-corpus))
           (node (gmacs-test-call 'gmacs-code-node (current-buffer)
                                  (point-min) (point-max) "r"))
           (spans (gmacs-test-code--spans node)))
      (should (equal "code" (plist-get node :type)))
      (should (equal (gmacs-test-call 'gmacs-make-id "r"
                                      (gmacs-test-call 'gmacs-pos-key
                                                       (point-min)))
                     (plist-get node :id)))
      (should (eql (point-min) (plist-get node :pos)))
      (should (equal "elisp" (plist-get node :language)))
      (should (equal nil (gmacs-test-code--span-problems node)))
      (should spans)
      (should (eql (point-max)
                   (gmacs-test-code--span-end (car (last spans)))))
      ;; Each table face, by token.
      (let ((wrong nil))
        (dolist (entry expect)
          (let ((span (gmacs-test-code--span-at spans (car entry))))
            (unless (and span (eql (car entry) (plist-get span :pos))
                         (equal (cdr entry) (plist-get span :face)))
              (push (list (car entry) :expected (cdr entry)
                          :got (and span (plist-get span :face)))
                    wrong))))
        (should (equal nil wrong)))
      ;; Delimiter + comment body: one span, comment class.
      (let ((span (gmacs-test-code--span-at spans (gmacs-test-code--find ";; "))))
        (should (equal "gmacs-face--comment" (plist-get span :face)))
        (should (string-prefix-p ";; merged" (plist-get span :text))))
      ;; Plain + default + anonymous + plain: one unstyled span.
      (let ((span (gmacs-test-code--span-at spans (gmacs-test-code--find "aabb"))))
        (should (eq :null (plist-get span :face)))
        (should (string-prefix-p "aabbccdd" (plist-get span :text))))
      ;; Different classes stay apart.
      (let ((kw (gmacs-test-code--span-at spans (gmacs-test-code--find "kwst")))
            (st (gmacs-test-code--span-at spans (1+ (1+ (gmacs-test-code--find
                                                         "kwst"))))))
        (should (equal "kw" (plist-get kw :text)))
        (should (equal "gmacs-face--keyword" (plist-get kw :face)))
        (should (equal "gmacs-face--string" (plist-get st :face)))
        (should (string-prefix-p "st" (plist-get st :text))))
      ;; A list face, and a font-lock-face property.
      (should (equal "gmacs-face--type"
                     (plist-get (gmacs-test-code--span-at
                                 spans (gmacs-test-code--find "lst"))
                                :face)))
      (should (equal "gmacs-face--constant"
                     (plist-get (gmacs-test-code--span-at
                                 spans (gmacs-test-code--find "flf"))
                                :face))))))

(ert-deftest gmacs-test-code-node-covers-exactly-its-range ()
  "`gmacs-code-node' describes BUFFER from BEG to END and nothing else.
BEG and END both fall mid-line, and the call is made from a different
current buffer, so a node that reads the current buffer, the whole
buffer or whole lines is caught: its :pos, id, language, first and last
span and concatenated text are all pinned to BEG..END of BUFFER."
  (gmacs-test-require-api 'gmacs-code-node 'gmacs-node-walk 'gmacs-make-id
                          'gmacs-pos-key)
  (let ((target (generate-new-buffer " *gmacs-test-code-range*")))
    (unwind-protect
        (let (beg end node spans)
          (with-current-buffer target
            (delay-mode-hooks (emacs-lisp-mode))
            (setq-local font-lock-fontified t)
            (gmacs-test-code--insert-face-corpus)
            (setq beg (gmacs-test-code--find "merged"))
            (setq end (+ 3 (gmacs-test-code--find "aabbccdd"))))
          (with-temp-buffer
            (insert (propertize "other buffer, other text\n"
                                'face 'font-lock-warning-face))
            (setq node (gmacs-test-call 'gmacs-code-node target beg end "r")))
          (setq spans (gmacs-test-code--spans node))
          (with-current-buffer target
            (should (equal "code" (plist-get node :type)))
            (should (eql beg (plist-get node :pos)))
            (should (equal (gmacs-test-call 'gmacs-make-id "r"
                                            (gmacs-test-call 'gmacs-pos-key beg))
                           (plist-get node :id)))
            (should (equal "elisp" (plist-get node :language)))
            (should (equal nil (gmacs-test-code--span-problems node)))
            (should spans)
            (should (eql beg (plist-get (car spans) :pos)))
            (should (eql end (gmacs-test-code--span-end (car (last spans)))))
            (should (equal (buffer-substring-no-properties beg end)
                           (mapconcat (lambda (s) (plist-get s :text))
                                      spans "")))
            ;; The range starts inside the comment, after its delimiter.
            (should (equal "gmacs-face--comment" (plist-get (car spans) :face)))
            (should (string-prefix-p "merged" (plist-get (car spans) :text)))
            ;; It ends inside the unstyled run "aabbccdd", after "aab".
            (should (equal "aab" (plist-get (car (last spans)) :text)))
            (should (eq :null (plist-get (car (last spans)) :face)))))
      (gmacs-test--kill-buffer-quietly target))))

;;;; Live highlighting through gmacs-extract (API.org 5.7, 10.9)

(defun gmacs-test-code--call-with-live-buffer (mode text fn)
  "Call FN in a fresh MODE buffer holding TEXT with `font-lock-mode' on.
The buffer is named without a leading space so font-lock agrees to run,
is never displayed, and is always killed afterwards."
  (let ((buffer (generate-new-buffer "*gmacs-test-code-live*")))
    (unwind-protect
        (with-current-buffer buffer
          (delay-mode-hooks (funcall mode))
          (insert text)
          (font-lock-mode 1)
          (set-buffer-modified-p nil)
          (goto-char (point-min))
          (funcall fn))
      (gmacs-test--kill-buffer-quietly buffer))))

(defun gmacs-test-code--check-live (mode text language expectations merged)
  "Extract a live MODE buffer holding TEXT and check its highlighting.
LANGUAGE is the expected :language.  EXPECTATIONS is a list of
\(SUBSTRING . CLASS): the span covering SUBSTRING's first occurrence
must carry CLASS and contain all of SUBSTRING.  MERGED is a
\(DELIMITER . BODY) pair whose comment-delimiter and comment faces must
end up in one span."
  (gmacs-test-require-api 'gmacs-code-extract 'gmacs-extract
                          'gmacs-node-walk 'gmacs-make-id)
  (gmacs-test-code--call-with-live-buffer
   mode text
   (lambda ()
     (should font-lock-mode)
     (goto-char 3)
     (let* ((model (gmacs-test-extract (current-buffer)
                                       (gmacs-test-code--whole-region)))
            (codes (gmacs-test-code--nodes (plist-get model :view) "code"))
            (spans (apply #'append (mapcar #'gmacs-test-code--spans codes))))
       ;; Extraction reads; it does not edit or move point (API.org 5.3).
       (should (eql 3 (point)))
       (should-not (buffer-modified-p))
       (should (equal "code" (gmacs-test-model-category model)))
       (should (equal "gmacs-extractor-code"
                      (plist-get (plist-get model :buffer) :extractor)))
       (should (= 0.85 (gmacs-test-model-confidence model)))
       (should codes)
       (dolist (code codes)
         (should (equal language (plist-get code :language)))
         (should (equal nil (gmacs-test-code--span-problems code))))
       (let ((wrong nil))
         (dolist (entry expectations)
           (let* ((pos (gmacs-test-code--find (car entry)))
                  (span (and pos (gmacs-test-code--span-at spans pos))))
             (unless (and span
                          (equal (cdr entry) (plist-get span :face))
                          (<= (+ pos (length (car entry)))
                              (gmacs-test-code--span-end span)))
               (push (list (car entry) :expected (cdr entry)
                           :got (and span (list (plist-get span :face)
                                                (plist-get span :text))))
                     wrong))))
         (should (equal nil wrong)))
       (let* ((pos (gmacs-test-code--find (car merged)))
              (span (gmacs-test-code--span-at spans pos)))
         (should (equal "gmacs-face--comment" (plist-get span :face)))
         (should (string-prefix-p (concat (car merged) (cdr merged))
                                  (plist-get span :text)))))
     ;; A region that starts and ends mid-line: the code extractor
     ;; describes exactly that region (API.org 5.3, 5.6), not the buffer.
     (let* ((start 3)
            (end (- (point-max) 4))
            (model (gmacs-test-extract (current-buffer)
                                       (list :start start :end end
                                             :bufferEnd (point-max))))
            (codes (gmacs-test-code--nodes (plist-get model :view) "code"))
            (spans (apply #'append (mapcar #'gmacs-test-code--spans codes))))
       (should (equal "gmacs-extractor-code"
                      (plist-get (plist-get model :buffer) :extractor)))
       (should codes)
       (dolist (code codes)
         (should (equal nil (gmacs-test-code--span-problems code))))
       (should (eql start (plist-get (car spans) :pos)))
       (should (eql end (gmacs-test-code--span-end (car (last spans)))))
       (should (equal (buffer-substring-no-properties start end)
                      (mapconcat (lambda (s) (plist-get s :text)) spans
                                 "")))))))

(ert-deftest gmacs-test-code-extract-elisp-highlighting ()
  "A live emacs-lisp buffer is fontified and its faces reach the spans.
`gmacs-extract' must run font-lock over the region and the code
extractor must carry keyword, function, doc, comment and string classes
on exactly the tokens Emacs 31's emacs-lisp font-lock faces."
  (gmacs-test-code--check-live
   'emacs-lisp-mode
   "(defun gmacs-test-fn (x)\n  \"Doc.\"\n  ;; comment\n  (let ((s \"str\")) s))\n"
   "elisp"
   '(("defun" . "gmacs-face--keyword")
     ("gmacs-test-fn" . "gmacs-face--function")
     ("\"Doc.\"" . "gmacs-face--doc")
     ("let" . "gmacs-face--keyword")
     ("\"str\"" . "gmacs-face--string")
     ("(x)" . :null))
   '(";; " . "comment")))

(ert-deftest gmacs-test-code-extract-python-highlighting ()
  "A live python buffer is fontified and its faces reach the spans.
Keyword, function name, docstring, comment and string are each carried
as their API.org 8.6 class, and plain code stays unstyled."
  (gmacs-test-code--check-live
   'python-mode
   "def fn(x):\n    \"\"\"Doc.\"\"\"\n    # comment\n    return \"str\"\n"
   "python"
   '(("def" . "gmacs-face--keyword")
     ("fn" . "gmacs-face--function")
     ("\"\"\"Doc.\"\"\"" . "gmacs-face--doc")
     ("return" . "gmacs-face--keyword")
     ("\"str\"" . "gmacs-face--string")
     ("(x):" . :null))
   '("# " . "comment")))

;;;; The fixture corpus (TESTING.org 4)

(ert-deftest gmacs-test-code-fixture-elisp-source ()
  "The elisp-source fixture extracts as elisp code with exact face spans."
  (gmacs-test-code--check-fixture "elisp-source" "elisp" 3))

(ert-deftest gmacs-test-code-fixture-python-source ()
  "The python-source fixture extracts as python code with exact face spans."
  (gmacs-test-code--check-fixture "python-source" "python" 3))

(ert-deftest gmacs-test-code-fixture-json-blob ()
  "The json-blob fixture extracts as JSON code with exact face spans.
The language is whatever `gmacs-code-language' derives from the
fixture's mode, and must name JSON."
  (gmacs-test-code--check-fixture
   "json-blob"
   (lambda (language)
     (and (stringp language) (string-match-p "json" language)))
   1))

;;;; Save (API.org 10.9, 8.8)

(defvar gmacs-test-code--buffers nil
  "Buffers the current Save sandbox created and will kill.")

(defvar gmacs-test-code--prompts nil
  "Filename prompts attempted inside the current Save sandbox, newest first.")

(defconst gmacs-test-code--original
  "(defun gmacs-test-saved ()\n  \"A file the code tests save.\"\n  42)\n"
  "Initial on-disk content of every file the Save tests visit.")

(defconst gmacs-test-code--edit ";; edited through Gmacs\n"
  "Text the Save tests append before saving.")

(defun gmacs-test-code--call-in-sandbox (invent fn)
  "Call FN with a fresh temporary directory; clean everything up afterwards.
Backups, lock files, auto-save, the user's save hooks and the command
filter are neutralised, and `default-directory' is the sandbox.  The
filename prompt is recorded in `gmacs-test-code--prompts'; with INVENT
non-nil it answers with a name inside the sandbox, so a Save that
should have refused instead writes a file there, where it is detected;
otherwise it signals, as a frameless daemon with nobody at the
minibuffer would."
  (let* ((dir (file-name-as-directory (make-temp-file "gmacs-test-code-" t)))
         (gmacs-test-code--buffers nil)
         (gmacs-test-code--prompts nil)
         (default-directory dir)
         (make-backup-files nil)
         (create-lockfiles nil)
         (auto-save-default nil)
         (require-final-newline nil)
         (before-save-hook nil)
         (after-save-hook nil)
         (write-file-functions nil)
         (find-file-hook nil)
         (gmacs-command-filter-functions nil)
         (read-file-name-function
          (lambda (prompt &rest _)
            (push prompt gmacs-test-code--prompts)
            (if invent
                (expand-file-name "invented-by-gmacs.el" dir)
              (error "Gmacs test: nobody is at the minibuffer")))))
    (unwind-protect
        (funcall fn dir)
      (mapc #'gmacs-test--kill-buffer-quietly gmacs-test-code--buffers)
      (delete-directory dir t))))

(defun gmacs-test-code--file-text (file)
  "Return the text of FILE on disk."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (buffer-string)))

(defun gmacs-test-code--visit (file)
  "Write `gmacs-test-code--original' to FILE and return a buffer visiting it.
The buffer is in `emacs-lisp-mode' with its hooks suppressed, unmodified,
and registered for cleanup."
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region gmacs-test-code--original nil file nil 'silent))
  (let ((buffer (generate-new-buffer
                 (concat "gmacs-test-code-" (file-name-nondirectory file)))))
    (push buffer gmacs-test-code--buffers)
    (with-current-buffer buffer
      (delay-mode-hooks (emacs-lisp-mode))
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file t))
      (setq buffer-file-truename (abbreviate-file-name (file-truename file)))
      (setq buffer-auto-save-file-name nil)
      (setq-local require-final-newline nil)
      (set-buffer-modified-p nil)
      (goto-char (point-min)))
    buffer))

(defun gmacs-test-code--scratch ()
  "Return a modified `emacs-lisp-mode' buffer that visits no file."
  (let ((buffer (generate-new-buffer "gmacs-test-code-unsaved")))
    (push buffer gmacs-test-code--buffers)
    (with-current-buffer buffer
      (delay-mode-hooks (emacs-lisp-mode))
      (setq buffer-auto-save-file-name nil)
      (insert gmacs-test-code--original gmacs-test-code--edit))
    buffer))

(defun gmacs-test-code--edit (buffer)
  "Append `gmacs-test-code--edit' to BUFFER and leave point at 4."
  (with-current-buffer buffer
    (goto-char (point-max))
    (insert gmacs-test-code--edit)
    (goto-char 4)))

(defun gmacs-test-code--sandbox-files (dir)
  "Return the names of the entries in DIR."
  (directory-files dir nil directory-files-no-dot-files-regexp))

(ert-deftest gmacs-test-code-save-buffer-marks-unmodified ()
  "`gmacs-code-save-buffer' writes the file and clears the modified flag.
The result is (:ok (:file PATH :modified :false)), the file on disk holds
the edited text, the buffer is unmodified, and the model, which said
modified true before, now says false."
  (gmacs-test-require-api 'gmacs-code-save-buffer 'gmacs-extract
                          'gmacs-result-ok-p 'gmacs-result-value)
  (gmacs-test-code--call-in-sandbox
   t
   (lambda (dir)
     (let* ((file (expand-file-name "saved.el" dir))
            (buffer (gmacs-test-code--visit file)))
       (gmacs-test-code--edit buffer)
       (should (buffer-modified-p buffer))
       (should (eq t (gmacs-test-code--model-modified
                      (gmacs-test-extract buffer))))
       (let ((result (gmacs-test-call 'gmacs-code-save-buffer buffer)))
         (should (gmacs-test-call 'gmacs-result-ok-p result))
         (let ((value (gmacs-test-call 'gmacs-result-value result)))
           (should (equal (buffer-file-name buffer) (plist-get value :file)))
           (should (eq :false (plist-get value :modified)))))
       (should-not (buffer-modified-p buffer))
       (should (equal (concat gmacs-test-code--original gmacs-test-code--edit)
                      (gmacs-test-code--file-text file)))
       (should (eq :false (gmacs-test-code--model-modified
                           (gmacs-test-extract buffer))))
       (should (equal '("saved.el") (gmacs-test-code--sandbox-files dir)))
       (should (equal nil gmacs-test-code--prompts))))))

(ert-deftest gmacs-test-code-save-buffer-without-file-refuses ()
  "Saving a buffer that visits no file is \"command-failed\" and writes nothing.
API.org 10.9: Gmacs never invents a filename.  The filename prompt is
stubbed to answer with a name in the sandbox, so a Save that falls
through to `save-buffer''s prompt is caught writing a file."
  (gmacs-test-require-api 'gmacs-code-save-buffer 'gmacs-result-ok-p
                          'gmacs-result-error)
  (gmacs-test-code--call-in-sandbox
   t
   (lambda (dir)
     (let* ((buffer (gmacs-test-code--scratch))
            (result (gmacs-test-call 'gmacs-code-save-buffer buffer)))
       (should-not (gmacs-test-call 'gmacs-result-ok-p result))
       (let ((err (gmacs-test-call 'gmacs-result-error result)))
         (should (equal "command-failed" (plist-get err :code)))
         (should (stringp (plist-get err :message))))
       (should (buffer-modified-p buffer))
       (should-not (buffer-file-name buffer))
       (should (equal nil (gmacs-test-code--sandbox-files dir)))
       (should (equal nil gmacs-test-code--prompts))))))

;;;; Save through the protocol (TESTING.org 5, command mapping)

(defconst gmacs-test-code--token
  "0000000000000000000000000000000000000000000000000000000000c0de00"
  "The session token the stubbed `gmacs-server-token-valid-p' accepts.")

(defun gmacs-test-code--call-with-protocol (fn)
  "Call FN with a fake client and a function returning the messages sent.
FN receives CLIENT and SENT; (funcall SENT) is every message sent so
far, oldest first, each as it decodes from the wire.  The server's
socket-facing functions are stubbed: no listener exists, no render is
scheduled, and the client is detached afterwards."
  (gmacs-test-require-api 'gmacs-protocol-handle 'gmacs-server-send
                          'gmacs-server-token-valid-p 'gmacs-server-clients
                          'gmacs-server-close-client
                          'gmacs-json-encode 'gmacs-json-decode)
  (let ((sent nil)
        ;; gmacs-protocol.el mirrors per-client state into a global table
        ;; keyed by the client; a detach does not remove the entry, so the
        ;; fake client would otherwise outlive the test, authenticated.
        (gmacs--protocol-state (make-hash-table :test 'eq))
        (client (list :ws nil :id "c-gmacs-test-code" :buffer nil :model nil
                      :advanced nil :opened (float-time))))
    (cl-letf (((symbol-function 'gmacs-server-send)
               (lambda (_client plist)
                 (push (gmacs-test-json-decode (gmacs-test-json-encode plist))
                       sent)
                 t))
              ((symbol-function 'gmacs-server-token-valid-p)
               (lambda (string) (and (equal string gmacs-test-code--token) t)))
              ((symbol-function 'gmacs-server-clients) (lambda () nil))
              ((symbol-function 'gmacs-server-close-client)
               (lambda (&rest _) t)))
      (unwind-protect
          (progn
            (gmacs-test-call 'gmacs-protocol-handle client
                             (list :type "hello" :token gmacs-test-code--token
                                   :schemaVersion 1 :client "gmacs-test"
                                   :seq 1))
            (should (seq-find (lambda (m) (equal "ready" (plist-get m :type)))
                              sent))
            (funcall fn client (lambda () (reverse sent))))
        (ignore-errors
          (gmacs-test-call 'gmacs-protocol-handle client
                           (list :type "detach")))))))

(defun gmacs-test-code--replies (messages seq &optional type)
  "Return the MESSAGES echoing SEQ, optionally only those of TYPE."
  (seq-filter (lambda (message)
                (and (eql seq (plist-get message :seq))
                     (or (null type) (equal type (plist-get message :type)))))
              messages))

(defun gmacs-test-code--invoke-save (client buffer seq)
  "Send CLIENT's `invoke' of \"save-buffer\" on BUFFER with SEQ.
This is exactly what API.org 8.8 says #gmacs-save-button sends: no
arguments, so the command runs interactively, and a null pos."
  (gmacs-test-call 'gmacs-protocol-handle client
                   (list :type "invoke" :command "save-buffer" :args []
                         :pos :null :buffer (buffer-name buffer) :seq seq)))

(ert-deftest gmacs-test-code-save-via-protocol-matches-direct ()
  "The Save gesture over the protocol equals running `save-buffer' directly.
Two identical file buffers get the same edit; one is saved by an
`invoke' of \"save-buffer\" through `gmacs-protocol-handle', the other
by calling `save-buffer'.  Text, point, modified flag and the file on
disk must agree, the request must get a patch or model and no error,
and both the buffer listing and a fresh model must report the buffer
unmodified."
  (gmacs-test-require-api 'gmacs-extract)
  (gmacs-test-code--call-in-sandbox
   t
   (lambda (dir)
     (let* ((file-a (expand-file-name "via-gesture.el" dir))
            (file-b (expand-file-name "direct.el" dir))
            (gesture (gmacs-test-code--visit file-a))
            (direct (gmacs-test-code--visit file-b))
            (expected (concat gmacs-test-code--original gmacs-test-code--edit)))
       (gmacs-test-code--edit gesture)
       (gmacs-test-code--edit direct)
       (should (buffer-modified-p gesture))
       (gmacs-test-code--call-with-protocol
        (lambda (client sent)
          (gmacs-test-call 'gmacs-protocol-handle client
                           (list :type "attach" :buffer (buffer-name gesture)
                                 :seq 2))
          (should (gmacs-test-code--replies (funcall sent) 2 "model"))
          (gmacs-test-code--invoke-save client gesture 3)
          (with-current-buffer direct (save-buffer))
          (let ((replies (gmacs-test-code--replies (funcall sent) 3)))
            (should (equal nil (gmacs-test-code--replies (funcall sent) 3
                                                         "error")))
            (should (seq-find (lambda (m)
                                (member (plist-get m :type) '("patch" "model")))
                              replies))
            (dolist (reply (gmacs-test-code--replies (funcall sent) 3 "model"))
              (should (eq :false (gmacs-test-code--model-modified
                                  (plist-get reply :model))))))
          (gmacs-test-call 'gmacs-protocol-handle client
                           (list :type "list-buffers" :seq 4))
          (let* ((listing (car (gmacs-test-code--replies (funcall sent) 4
                                                         "buffers")))
                 (entry (seq-find (lambda (e)
                                    (equal (buffer-name gesture)
                                           (plist-get e :name)))
                                  (plist-get listing :buffers))))
            (should entry)
            (should (eq :false (plist-get entry :modified))))))
       (should-not (buffer-modified-p gesture))
       (should-not (buffer-modified-p direct))
       (should (equal (with-current-buffer direct (buffer-string))
                      (with-current-buffer gesture (buffer-string))))
       (should (eql (with-current-buffer direct (point))
                    (with-current-buffer gesture (point))))
       (should (equal expected (gmacs-test-code--file-text file-a)))
       (should (equal (gmacs-test-code--file-text file-b)
                      (gmacs-test-code--file-text file-a)))
       (should (eq :false (gmacs-test-code--model-modified
                           (gmacs-test-extract gesture))))
       (should (equal nil gmacs-test-code--prompts))))))

(ert-deftest gmacs-test-code-save-via-protocol-without-file-errors ()
  "The Save gesture on a buffer with no file is one \"command-failed\" error.
Nothing is written, the buffer stays modified and visits no file, and
the error is not fatal: the connection survives (API.org 9.4, 10.9).

No filename prompt may be attempted.  The sandbox's stub makes a prompt
signal, so a Save that falls through to `save-buffer''s \"File to save
in:\" would still come back as a command-failed error here; in a real
daemon with no frame that prompt blocks Emacs indefinitely instead, and
the browser gets no error at all.  Asserting on the recorded prompts is
what tells the documented refusal of API.org 10.9 apart from that hang."
  (gmacs-test-code--call-in-sandbox
   nil
   (lambda (dir)
     (let ((buffer (gmacs-test-code--scratch)))
       (gmacs-test-code--call-with-protocol
        (lambda (client sent)
          (gmacs-test-code--invoke-save client buffer 3)
          (let ((errors (gmacs-test-code--replies (funcall sent) 3 "error")))
            (should (eql 1 (length errors)))
            (should (equal "command-failed" (plist-get (car errors) :code)))
            (should (stringp (plist-get (car errors) :message)))
            (should (eq :false (plist-get (car errors) :fatal))))))
       (should (buffer-modified-p buffer))
       (should-not (buffer-file-name buffer))
       (should (equal nil (gmacs-test-code--sandbox-files dir)))
       (should (equal nil gmacs-test-code--prompts))))))

(provide 'gmacs-test-code)

;;; gmacs-test-code.el ends here
