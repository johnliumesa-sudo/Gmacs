;;; gmacs-test-procedural.el --- Classification tests over the Gmacs fixture corpus  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 4: per-fixture classification and the coverage
;; metric.
;;
;; One test per row of `gmacs-test-fixture-table' is generated at load
;; time, named gmacs-test-classify-FIXTURE.  Each asserts that the fixture
;; exists and that `gmacs-extract' classifies it into one of the categories
;; the table allows.  A missing fixture is a failure, not a skip: the
;; corpus is required.
;;
;; `gmacs-test-classification-coverage' asserts that at least
;; `gmacs-test-coverage-threshold' of the corpus classifies better than
;; "generic" with confidence above 0.5.  The threshold is a ratchet.
;;
;; The rest of the file is API.org 10.5, the procedural cascade, tested
;; on minimal synthetic buffers built here (no fixture needed):
;;
;; - each of the seven steps in isolation: it claims the buffer shape it
;;   exists for with its documented category and confidence, it declines
;;   a buffer without that shape, it never writes to the buffer or moves
;;   point, and the view it returns accounts for every character of the
;;   region (I2 at step level);
;; - first match wins in the documented order, proven on buffers that two
;;   adjacent steps would both claim, and by rebinding
;;   `gmacs-procedural-steps' to recording stubs;
;; - windowing: a 200,000-line buffer extracts in bounded time and only
;;   the default region (or an explicit one) is modelled; every step
;;   models only a sub-region it is given, and step 6 judges the shape of
;;   the window rather than of the whole buffer;
;; - `font-lock-ensure' is bounded by `gmacs-fontify-timeout' (two values,
;;   so a hard-coded bound fails) and only sees the region; imenu is
;;   bounded by `gmacs-imenu-timeout' (likewise two values), cached
;;   per buffer and modification tick, and a slow index makes the cascade
;;   fall through instead of hanging;
;; - `gmacs-extract' never signals; the override variables beat priority;
;;   the procedural extractor is registered at priority 0 and always
;;   claims;
;; - I2 over the whole corpus with the procedural extractor forced, and
;;   golden comparison for every expected/*.json whose extractor exists.
;;
;; Every package function is reached through `gmacs-test-call', so a
;; module that has not landed makes these tests FAIL with "Gmacs API
;; missing: ..." rather than error obscurely.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

;; Package options (defcustom in gmacs-settings.el) and mode variables
;; this file let-binds or sets buffer-locally.  Declared special here so
;; the bindings are dynamic; nothing here gives them a global value.
(defvar gmacs-render-span)
(defvar gmacs-render-margin)
(defvar gmacs-fontify-timeout)
(defvar gmacs-imenu-timeout)
(defvar gmacs-extractor-overrides)
(defvar gmacs-buffer-extractor)
(defvar comint-prompt-regexp)
(defvar comint-last-prompt)
(defvar tabulated-list-format)
(defvar tabulated-list-entries)
(defvar tabulated-list-padding)
(defvar tabulated-list-sort-key)
(defvar imenu-create-index-function)
(defvar imenu--index-alist)
(defvar outline-regexp)
(declare-function tabulated-list-init-header "tabulated-list")
(declare-function tabulated-list-print "tabulated-list")

(defvar gmacs-test-coverage-threshold 0.6
  "Minimum fraction of fixtures that must classify better than \"generic\".
A fixture counts when its category is not \"generic\" and its confidence
is above 0.5.  TESTING.org section 4: this is a ratchet.  It may be raised
when the cascade improves; lowering it requires explicit sign-off recorded
in the pull request.")

(defun gmacs-test-fixture-classification (name)
  "Return (CATEGORY . CONFIDENCE) from extracting fixture NAME."
  (gmacs-test-with-fixture name
    (let ((model (gmacs-test-extract (current-buffer))))
      (cons (gmacs-test-model-category model)
            (gmacs-test-model-confidence model)))))

(defun gmacs-test-check-classification (name)
  "Assert fixture NAME classifies into a category its table row allows."
  (let ((allowed (gmacs-test-fixture-allowed-categories name)))
    (should allowed)
    (gmacs-test-require-api 'gmacs-extract 'gmacs-model-category
                            'gmacs-model-confidence)
    (unless (gmacs-test-fixture-exists-p name)
      (ert-fail (list "Required fixture not captured yet"
                      :fixture name
                      :source (plist-get (cdr (assoc name gmacs-test-fixture-table))
                                         :source))))
    (let ((result (gmacs-test-fixture-classification name)))
      (ert-info ((format "%s classified as %S with confidence %S; allowed %S"
                         name (car result) (cdr result) allowed))
        (should (member (car result) allowed))))))

(defun gmacs-test--define-classification-tests ()
  "Define gmacs-test-classify-FIXTURE for every row of the fixture table."
  (dolist (row gmacs-test-fixture-table)
    (let* ((fixture (car row))
           (name (intern (concat "gmacs-test-classify-" fixture))))
      (ert-set-test
       name
       (make-ert-test
        :name name
        :documentation
        (format "Fixture %s (%s) classifies as one of %S.  TESTING.org 4."
                fixture (plist-get (cdr row) :source)
                (plist-get (cdr row) :categories))
        :body (lambda () (gmacs-test-check-classification fixture))))
      (push (cons 'ert-deftest name) current-load-list))))

(gmacs-test--define-classification-tests)

(ert-deftest gmacs-test-classification-coverage ()
  "At least `gmacs-test-coverage-threshold' of fixtures beat \"generic\".
Counted over every fixture in the corpus; an empty corpus fails."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-category
                          'gmacs-model-confidence)
  (let ((names (gmacs-test-fixture-names))
        (good 0)
        (report nil))
    (unless names
      (ert-fail (list "Fixture corpus is empty: coverage is undefined"
                      :directory (abbreviate-file-name gmacs-test-fixtures-dir))))
    (dolist (name names)
      (let* ((result (gmacs-test-fixture-classification name))
             (counts (and (not (equal (car result) "generic"))
                          (numberp (cdr result))
                          (> (cdr result) 0.5))))
        (when counts (setq good (1+ good)))
        (push (list name (car result) (cdr result)) report)))
    (let ((fraction (/ (float good) (length names))))
      (ert-info ((format "coverage %d/%d = %.2f, threshold %.2f; %S"
                         good (length names) fraction
                         gmacs-test-coverage-threshold (nreverse report)))
        (should (>= fraction gmacs-test-coverage-threshold))))))

;;;; API.org 10.5 -- local helpers

(defconst gmacs-test-procedural--step-names
  '(gmacs-procedural-step-tabulated
    gmacs-procedural-step-comint
    gmacs-procedural-step-imenu
    gmacs-procedural-step-outline
    gmacs-procedural-step-prog
    gmacs-procedural-step-regexp
    gmacs-procedural-step-generic)
  "The seven cascade steps of API.org 10.5, in the documented order.")

(defconst gmacs-test-procedural--extractor 'gmacs-extractor-procedural
  "The registered name of the priority-0 extractor (API.org 5.4).")

(defun gmacs-test-procedural--dispose (buffer)
  "Kill BUFFER with its processes and its imenu cache entry, quietly."
  (when (buffer-live-p buffer)
    (when (fboundp 'gmacs-procedural-clear-cache)
      (ignore-errors (funcall 'gmacs-procedural-clear-cache buffer)))
    (dolist (process (process-list))
      (when (eq (process-buffer process) buffer)
        (delete-process process)))
    (with-current-buffer buffer
      (set-buffer-modified-p nil))
    (let ((kill-buffer-hook nil)
          (kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun gmacs-test-procedural--call-with-buffer (fn)
  "Call FN in a fresh fundamental-mode buffer that is always killed."
  (let ((buffer (generate-new-buffer "*gmacs-test-procedural*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq buffer-undo-list t)
          (funcall fn))
      (gmacs-test-procedural--dispose buffer))))

(defmacro gmacs-test-procedural--with-buffer (&rest body)
  "Run BODY in a fresh scratch buffer, killed afterwards with its processes."
  (declare (indent 0) (debug t))
  `(gmacs-test-procedural--call-with-buffer (lambda () ,@body)))

(defun gmacs-test-procedural--call-quietly (fn)
  "Call FN with `display-warning' silenced.
Gmacs logs at warn and error level through `display-warning'; a test that
provokes that on purpose must not leave a *Warnings* buffer behind.  A
Gmacs log buffer that FN created is killed afterwards."
  (let ((log-existed (get-buffer " *gmacs-log*"))
        (warnings-existed (get-buffer "*Warnings*")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          (funcall fn))
      (let ((kill-buffer-hook nil)
            (kill-buffer-query-functions nil))
        (unless log-existed
          (when (get-buffer " *gmacs-log*")
            (kill-buffer " *gmacs-log*")))
        (unless warnings-existed
          (when (get-buffer "*Warnings*")
            (kill-buffer "*Warnings*")))))))

(defmacro gmacs-test-procedural--quietly (&rest body)
  "Run BODY with Gmacs warnings silenced; see the function."
  (declare (indent 0) (debug t))
  `(gmacs-test-procedural--call-quietly (lambda () ,@body)))

(defun gmacs-test-procedural--call-with-extractor (name args fn)
  "Register the test extractor NAME with ARGS, call FN, then unregister it."
  (unwind-protect
      (progn
        (apply #'gmacs-test-call 'gmacs-register-extractor name args)
        (funcall fn))
    (when (fboundp 'gmacs-unregister-extractor)
      (funcall 'gmacs-unregister-extractor name))))

(defmacro gmacs-test-procedural--with-extractor (name args &rest body)
  "Run BODY with extractor NAME registered from the plist ARGS."
  (declare (indent 2) (debug t))
  `(gmacs-test-procedural--call-with-extractor ,name ,args
                                              (lambda () ,@body)))

(defun gmacs-test-procedural--whole-region ()
  "Return a region plist covering the whole current buffer."
  (list :start (point-min) :end (point-max) :bufferEnd (point-max)))

(defun gmacs-test-procedural--approx= (value expected)
  "Return non-nil when VALUE is a number within 1e-6 of EXPECTED."
  (and (numberp value) (< (abs (- value expected)) 1e-6)))

(defun gmacs-test-procedural--elapsed (fn)
  "Call FN; return (SECONDS . VALUE).
Garbage is collected first, so a collection owed to an earlier test (the
200,000-line buffer, say) is not billed to FN's time budget.  Then a
short wait runs every timer already due.  A one-shot idle timer from the
user's init (a deferred package loader) falls due while the corpus
fixtures load magit; it runs at the first wait anywhere afterwards,
holds the thread for tens of seconds, and no `with-timeout' can preempt
a running timer.  Without this wait it ran inside FN's first wait and
made a correct extraction look 30s slow."
  (garbage-collect)
  (sleep-for 0.05)
  (let* ((start (float-time))
         (value (funcall fn)))
    (cons (- (float-time) start) value)))

(defun gmacs-test-procedural--stall (seconds)
  "Hold the thread for up to SECONDS, in short waits.
Stands in for a slow index or a slow `font-lock-ensure'.  Each slice is
a fresh wait, so a `with-timeout' timer that falls due runs within one
slice; one long `sleep-for' was seen to sleep through a due timer for
seconds when another timer fell due at the same moment."
  (let ((deadline (+ (float-time) seconds)))
    (while (< (float-time) deadline)
      (sleep-for 0.02))))

(defun gmacs-test-procedural--timed-stall (durations seconds)
  "Stall for up to SECONDS; push the time really stalled onto DURATIONS.
DURATIONS is a one-element vector holding a list.  The time is recorded
in an `unwind-protect', so it is the time until a `with-timeout' threw
out of the stall, which is what a timeout bound is about."
  (let ((start (float-time)))
    (unwind-protect
        (gmacs-test-procedural--stall seconds)
      (push (- (float-time) start) (aref durations 0)))))

(defun gmacs-test-procedural--check-stalls (durations timeout)
  "Assert the stalls in DURATIONS were cut off by a TIMEOUT-second bound.
DURATIONS is a one-element vector holding a list of seconds.  At least
one stall ran for about TIMEOUT, so the bound honoured the variable
rather than a hard-coded value, and all of them together took no more
than TIMEOUT plus scheduling slack."
  (let ((stalls (aref durations 0)))
    (ert-info ((format "timeout %.2fs; stalls %S" timeout stalls))
      (should stalls)
      (should (>= (apply #'max stalls) (- timeout 0.05)))
      (should (<= (apply #'+ stalls) (+ timeout 0.4))))))

(defun gmacs-test-procedural--run-step (step &optional region)
  "Call STEP on the current buffer over REGION and return its result.
REGION defaults to the whole buffer.  Asserts API.org 5.3: an extract
function does not change the buffer text and leaves point where it was."
  (let ((region (or region (gmacs-test-procedural--whole-region)))
        (tick (buffer-chars-modified-tick))
        (text-before (buffer-substring-no-properties (point-min) (point-max)))
        (point (point))
        (buffer (current-buffer)))
    (prog1 (gmacs-test-call step buffer region)
      (should (eq buffer (current-buffer)))
      (should (= tick (buffer-chars-modified-tick)))
      (should (equal text-before
                     (buffer-substring-no-properties (point-min) (point-max))))
      (should (= point (point))))))

(defun gmacs-test-procedural--nodes (view type)
  "Return every node of TYPE at or under VIEW, in document order."
  (let ((found nil))
    (gmacs-test-call 'gmacs-node-walk view
                     (lambda (node _depth)
                       (when (equal (plist-get node :type) type)
                         (push node found))))
    (nreverse found)))

(defun gmacs-test-procedural--node-text (node)
  "Return `gmacs-node-text' of NODE."
  (gmacs-test-call 'gmacs-node-text node))

(defun gmacs-test-procedural--section-titles (view)
  "Return the :title of every section under VIEW, in document order."
  (mapcar (lambda (node) (plist-get node :title))
          (gmacs-test-procedural--nodes view "section")))

(defun gmacs-test-procedural--section (view title-regexp)
  "Return the first section under VIEW whose title matches TITLE-REGEXP."
  (seq-find (lambda (node)
              (string-match-p title-regexp (or (plist-get node :title) "")))
            (gmacs-test-procedural--nodes view "section")))

(defun gmacs-test-procedural--difference (model buffer)
  "Describe where the normalised strings MODEL and BUFFER first differ."
  (let ((i (compare-strings model nil nil buffer nil nil)))
    (setq i (if (eq i t) (min (length model) (length buffer)) (1- (abs i))))
    (list :index i :model-length (length model) :buffer-length (length buffer)
          :model (substring model (max 0 (- i 30)) (min (length model) (+ i 50)))
          :buffer (substring buffer (max 0 (- i 30))
                             (min (length buffer) (+ i 50))))))

(defun gmacs-test-procedural--view-loss (view start end)
  "Return nil when VIEW accounts for the buffer text START..END.
The comparison is API.org 4.8: `gmacs-node-text' against the region,
both through `gmacs-text-normalize'.  Otherwise describe the difference."
  (let ((model (gmacs-test-text-normalize
                (gmacs-test-procedural--node-text view)))
        (buffer (gmacs-test-text-normalize
                 (buffer-substring-no-properties start end))))
    (unless (equal model buffer)
      (gmacs-test-procedural--difference model buffer))))

(defun gmacs-test-procedural--region-text (start end opaque)
  "Return buffer text START..END without the OPAQUE (:start :end) ranges."
  (let ((pairs (sort (delq nil
                           (mapcar (lambda (range)
                                     (let ((s (max start (plist-get range :start)))
                                           (e (min end (plist-get range :end))))
                                       (and (< s e) (cons s e))))
                                   (append opaque nil)))
                     (lambda (a b) (< (car a) (car b)))))
        (pos start)
        (pieces nil))
    (dolist (pair pairs)
      (when (> (car pair) pos)
        (push (buffer-substring-no-properties pos (car pair)) pieces))
      (setq pos (max pos (cdr pair))))
    (push (buffer-substring-no-properties pos end) pieces)
    (mapconcat #'identity (nreverse pieces) "\n")))

(defun gmacs-test-procedural--model-loss (model)
  "Return nil when MODEL accounts for its whole region (I2), else why."
  (let* ((region (gmacs-test-model-region model))
         (start (plist-get region :start))
         (end (plist-get region :end)))
    (if (not (and (integerp start) (integerp end) (<= start end)))
        (list :malformed-region region)
      (let ((model-text (gmacs-test-text-normalize
                         (gmacs-test-model-text model)))
            (buffer-text (gmacs-test-text-normalize
                          (gmacs-test-procedural--region-text
                           start end (gmacs-test-model-opaque-ranges model)))))
        (unless (equal model-text buffer-text)
          (gmacs-test-procedural--difference model-text buffer-text))))))

(defun gmacs-test-procedural--check-result (result categories confidence
                                                   &optional region)
  "Assert RESULT is a well-formed step result; return its view.
Its :category must be a member of CATEGORIES, its :confidence must be
CONFIDENCE, its :view the root document node \"r\", and the view must
account for every character of REGION (default the whole buffer)."
  (let ((region (or region (gmacs-test-procedural--whole-region))))
    (should (consp result))
    (let ((view (plist-get result :view)))
      (ert-info ((format "category %S confidence %S"
                         (plist-get result :category)
                         (plist-get result :confidence)))
        (should (member (plist-get result :category) categories))
        (should (gmacs-test-procedural--approx=
                 (plist-get result :confidence) confidence)))
      (should (equal "document" (plist-get view :type)))
      (should (equal "r" (plist-get view :id)))
      (should-not (gmacs-test-procedural--view-loss
                   view (plist-get region :start) (plist-get region :end)))
      view)))

(defun gmacs-test-procedural--line-start (text)
  "Return the start of the line where the first match of TEXT begins.
Field-blind (`pos-bol'), so comint prompt fields cannot move it."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (goto-char (match-beginning 0))
    (pos-bol)))

(defun gmacs-test-procedural--heading-index ()
  "Return an imenu index of every line that begins with \"=\" markers."
  (let ((index nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^=+ \\(.+\\)$" nil t)
        (push (cons (match-string-no-properties 1) (match-beginning 0))
              index)))
    (nreverse index)))

(defun gmacs-test-procedural--extraction (category confidence text)
  "Return an extraction result of CATEGORY and CONFIDENCE holding TEXT."
  (let ((line (gmacs-test-call 'gmacs-make-id "r" (gmacs-test-call
                                                    'gmacs-pos-key 1))))
    (gmacs-test-call
     'gmacs-extraction
     :view (gmacs-test-call
            'gmacs-node-document
            :id "r" :pos 1
            :children (vector
                       (gmacs-test-call
                        'gmacs-node-line :id line :pos 1
                        :spans (vector (gmacs-test-call
                                        'gmacs-span :id (concat line "/s1")
                                        :pos 1 :text text)))))
     :category category
     :confidence confidence)))

;;;; Synthetic buffers, one per cascade step

(defconst gmacs-test-procedural--table-cells
  '(("alpha" "120" "2026-01-05")
    ("beta" "7" "2025-11-30")
    ("gamma" "3400" "2024-02-29"))
  "The display cells `gmacs-test-procedural--setup-tabulated' prints.")

(defun gmacs-test-procedural--setup-tabulated ()
  "Make the current buffer a printed `tabulated-list-mode' table.
Three columns: a text Name, a numeric Size, an ISO date.  The second
row's Name is a button cell, as `list-packages' uses."
  (require 'tabulated-list)
  (delay-mode-hooks (tabulated-list-mode))
  (setq tabulated-list-format
        [("Name" 12 t) ("Size" 8 t :right-align t) ("Modified" 12 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (setq tabulated-list-entries
        (list (list "alpha" (vector "alpha" "120" "2026-01-05"))
              (list "beta" (vector (list "beta" 'action #'ignore)
                                   "7" "2025-11-30"))
              (list "gamma" (vector "gamma" "3400" "2024-02-29"))))
  (tabulated-list-init-header)
  (tabulated-list-print)
  (goto-char (point-min)))

(defun gmacs-test-procedural--insert-comint (kind text)
  "Insert TEXT as a comint KIND: `prompt', `input' or `output'."
  (insert (pcase kind
            ('prompt (propertize text 'font-lock-face 'comint-highlight-prompt
                                 'field 'output 'rear-nonsticky t))
            ('output (propertize text 'field 'output))
            (_ text))))

(defun gmacs-test-procedural--setup-comint ()
  "Make the current buffer a comint session with a live pipe process.
Two commands have run and a fresh prompt waits.  Returns the process,
which `gmacs-test-procedural--dispose' deletes."
  (require 'comint)
  (delay-mode-hooks (comint-mode))
  (setq-local comint-prompt-regexp "^\\$ ")
  (let ((inhibit-read-only t))
    (dolist (piece '((prompt . "$ ") (input . "ls\n")
                     (output . "README.md  notes.txt\n")
                     (prompt . "$ ") (input . "echo hi\n")
                     (output . "hi\n")))
      (gmacs-test-procedural--insert-comint (car piece) (cdr piece)))
    (let ((start (point)))
      (gmacs-test-procedural--insert-comint 'prompt "$ ")
      (setq-local comint-last-prompt
                  (cons (copy-marker start) (copy-marker (point) t)))))
  (let ((process (make-pipe-process :name "gmacs-test-procedural-pipe"
                                    :buffer (current-buffer)
                                    :noquery t
                                    :filter #'ignore
                                    :sentinel #'ignore)))
    (set-marker (process-mark process) (point-max))
    process))

(defun gmacs-test-procedural--setup-imenu ()
  "Fill the current buffer with three headings indexed only by imenu.
No heading syntax matches any outline regexp; only the index knows."
  (insert "Alpha\nfirst body\nBeta\nsecond body\nGamma\nthird body\n")
  (let ((index (mapcar (lambda (title)
                         (cons title (gmacs-test-procedural--line-start
                                      (concat title "\n"))))
                       '("Alpha" "Beta" "Gamma"))))
    (setq-local imenu-create-index-function
                (lambda () (copy-tree index))))
  (goto-char (point-min)))

(defun gmacs-test-procedural--setup-outline ()
  "Fill the current buffer with outline headings and no imenu index."
  (insert "= Intro\nbody one\n= Usage\nbody two\n== Details\nmore text\n")
  (setq-local outline-regexp "=+ ")
  (setq-local imenu-create-index-function #'ignore)
  (goto-char (point-min)))

(defconst gmacs-test-procedural--c-source
  "int main(void)\n{\n  return 0;\n}\n"
  "A tiny program for the prog-mode step.")

(defun gmacs-test-procedural--setup-prog (&optional text)
  "Put the current buffer in `prog-mode' holding TEXT, with no imenu index."
  (delay-mode-hooks (prog-mode))
  (insert (or text gmacs-test-procedural--c-source))
  (setq-local imenu-create-index-function #'ignore)
  (goto-char (point-min)))

(defconst gmacs-test-procedural--shapes
  '((diff . "diff --git a/core.el b/core.el
index 3b18e51..a9c2f04 100644
--- a/core.el
+++ b/core.el
@@ -1,3 +1,3 @@
 (defun gmacs-answer ()
-  41)
+  42)
 ;;; end
")
    (markdown . "# Project title

Some introductory prose.

```elisp
(message \"hello\")
```

## Usage

More prose here.
")
    (json . "{
  \"name\": \"gmacs\",
  \"version\": [0, 1, 0],
  \"enabled\": true,
  \"owner\": null
}
")
    (xml . "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<library>
  <book id=\"1\">Emacs Lisp</book>
  <book id=\"2\">Org</book>
</library>
")
    (log . "2026-12-03 10:00:01 INFO server started on port 8080
2026-12-03 10:00:02 WARN slow request took 1200ms
2026-12-03 10:00:05 ERROR connection reset by peer
2026-12-03 10:00:09 INFO shutting down
")
    (prose . "It was a bright cold day in April, and the clocks were striking
thirteen.  Winston Smith, his chin nuzzled into his breast in an effort
to escape the vile wind, slipped quickly through the glass doors.
"))
  "One sample text per shape `gmacs-procedural-detect-shape' names.")

(defun gmacs-test-procedural--shape-text (shape)
  "Return the sample text for SHAPE."
  (cdr (assq shape gmacs-test-procedural--shapes)))

(defun gmacs-test-procedural--setup-shape (shape)
  "Fill the current fundamental-mode buffer with SHAPE's sample text."
  (insert (gmacs-test-procedural--shape-text shape))
  (setq-local imenu-create-index-function #'ignore)
  (goto-char (point-min)))

;;;; API.org 5.4 and 5.5: registration, the floor and overrides

(ert-deftest gmacs-test-procedural-registered-at-priority-zero ()
  "The procedural extractor is registered at priority 0, and alone there.
API.org 5.4 reserves 0 and below for it; `gmacs-extractors' sorts it
last, so it can only ever be the floor."
  (gmacs-test-require-api 'gmacs-extractor-get 'gmacs-extractors
                          'gmacs-procedural-probe 'gmacs-procedural-extract)
  (let ((registration (gmacs-test-call 'gmacs-extractor-get
                                       gmacs-test-procedural--extractor))
        (all (gmacs-test-call 'gmacs-extractors)))
    (should registration)
    (should (eql 0 (plist-get registration :priority)))
    (should (member (plist-get registration :category) gmacs-test-categories))
    (should (stringp (plist-get registration :label)))
    (should (functionp (plist-get registration :probe)))
    (should (functionp (plist-get registration :extract)))
    (should (eq gmacs-test-procedural--extractor
                (plist-get (car (last all)) :name)))
    (should-not (seq-filter
                 (lambda (other)
                   (and (<= (plist-get other :priority) 0)
                        (not (eq (plist-get other :name)
                                 gmacs-test-procedural--extractor))))
                 all))))

(ert-deftest gmacs-test-procedural-probe-always-claims-at-0.10 ()
  "`gmacs-procedural-probe' returns 0.10 for every kind of buffer.
Checked directly and through the registered :probe, on an empty buffer,
prose, a narrowed read-only buffer, a table, a program and a comint
session (API.org 5.5 step 4, 10.5)."
  (gmacs-test-require-api 'gmacs-procedural-probe 'gmacs-extractor-get)
  (let ((probe (plist-get (gmacs-test-call 'gmacs-extractor-get
                                           gmacs-test-procedural--extractor)
                          :probe))
        (setups
         (list (cons "empty" #'ignore)
               (cons "prose" (lambda ()
                               (gmacs-test-procedural--setup-shape 'prose)))
               (cons "narrowed read-only"
                     (lambda ()
                       (gmacs-test-procedural--setup-shape 'prose)
                       (narrow-to-region 5 20)
                       (setq buffer-read-only t)))
               (cons "table" #'gmacs-test-procedural--setup-tabulated)
               (cons "program" #'gmacs-test-procedural--setup-prog)
               (cons "comint" #'gmacs-test-procedural--setup-comint))))
    (should (functionp probe))
    (dolist (setup setups)
      (ert-info ((format "buffer: %s" (car setup)))
        (gmacs-test-procedural--with-buffer
          (funcall (cdr setup))
          (should (gmacs-test-procedural--approx=
                   (gmacs-test-call 'gmacs-procedural-probe (current-buffer))
                   0.10))
          (should (gmacs-test-procedural--approx=
                   (funcall probe (current-buffer)) 0.10)))))))

(ert-deftest gmacs-test-procedural-floor-claims-when-nothing-else-does ()
  "A buffer no other probe claims resolves to the procedural extractor.
A declining extractor is registered above it to show that a nil probe
falls through to the floor rather than to nothing (API.org 5.5 step 4)."
  (gmacs-test-require-api 'gmacs-select-extractor 'gmacs-extract
                          'gmacs-model-extractor 'gmacs-procedural-extract
                          'gmacs-register-extractor)
  (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--declines
      (list :probe #'ignore
            :extract (lambda (_buffer _region) (error "Must never run"))
            :priority 121 :category "generic" :label "Declines (test)")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-shape 'prose)
      (should (eq gmacs-test-procedural--extractor
                  (plist-get (gmacs-test-call 'gmacs-select-extractor
                                              (current-buffer))
                             :name)))
      (let ((model (gmacs-test-extract (current-buffer))))
        (should (equal (symbol-name gmacs-test-procedural--extractor)
                       (gmacs-test-call 'gmacs-model-extractor model)))
        (should-not (gmacs-test-procedural--model-loss model))))))

(defun gmacs-test-procedural--greedy-args (counter)
  "Return registration args for a priority-121 extractor that claims all.
COUNTER is a one-element vector incremented on every probe call."
  (list :probe (lambda (_buffer) (cl-incf (aref counter 0)) t)
        :extract (lambda (_buffer _region)
                   (gmacs-test-procedural--extraction "table" 0.99 "greedy"))
        :priority 121 :category "table" :label "Greedy (test)"))

(defun gmacs-test-procedural--selected (buffer)
  "Return the name of the extractor `gmacs-select-extractor' picks for BUFFER."
  (plist-get (gmacs-test-call 'gmacs-select-extractor buffer) :name))

(ert-deftest gmacs-test-procedural-buffer-override-beats-priority ()
  "`gmacs-buffer-extractor' forces the procedural extractor over priority.
A priority-121 extractor that claims everything wins normally; with the
buffer-local override set, the procedural extractor runs instead and no
probe runs at all, the winner's included (API.org 5.5 step 1)."
  (gmacs-test-require-api 'gmacs-select-extractor 'gmacs-extract
                          'gmacs-model-extractor 'gmacs-procedural-extract
                          'gmacs-register-extractor)
  (let ((probes (vector 0)))
    (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--greedy
        (gmacs-test-procedural--greedy-args probes)
      (gmacs-test-procedural--with-buffer
        (gmacs-test-procedural--setup-shape 'prose)
        (should (eq 'gmacs-test-procedural--greedy
                    (gmacs-test-procedural--selected (current-buffer))))
        (should (> (aref probes 0) 0))
        (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
        (aset probes 0 0)
        (should (eq gmacs-test-procedural--extractor
                    (gmacs-test-procedural--selected (current-buffer))))
        (let ((model (gmacs-test-extract (current-buffer))))
          (should (equal (symbol-name gmacs-test-procedural--extractor)
                         (gmacs-test-call 'gmacs-model-extractor model)))
          (should-not (string-match-p "greedy" (gmacs-test-model-text model))))
        (should (= 0 (aref probes 0)))))))

(ert-deftest gmacs-test-procedural-customize-override-beats-priority ()
  "`gmacs-extractor-overrides' forces the procedural extractor.
Both key forms of API.org 5.5 step 2 are checked: a major-mode symbol
matched with `derived-mode-p', and a buffer-name regexp.  An entry naming
an unregistered extractor is ignored, not an error."
  (gmacs-test-require-api 'gmacs-select-extractor 'gmacs-procedural-extract
                          'gmacs-register-extractor)
  (let ((probes (vector 0)))
    (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--greedy
        (gmacs-test-procedural--greedy-args probes)
      (gmacs-test-procedural--with-buffer
        (gmacs-test-procedural--setup-shape 'prose)
        (let ((gmacs-extractor-overrides
               (list (cons 'fundamental-mode gmacs-test-procedural--extractor))))
          (should (eq gmacs-test-procedural--extractor
                      (gmacs-test-procedural--selected (current-buffer)))))
        (let ((gmacs-extractor-overrides
               (list (cons "\\`\\*gmacs-test-procedural"
                           gmacs-test-procedural--extractor))))
          (should (eq gmacs-test-procedural--extractor
                      (gmacs-test-procedural--selected (current-buffer)))))
        (let ((gmacs-extractor-overrides
               (list (cons "no-buffer-is-called-this"
                           gmacs-test-procedural--extractor))))
          (should (eq 'gmacs-test-procedural--greedy
                      (gmacs-test-procedural--selected (current-buffer)))))
        (gmacs-test-procedural--quietly
          (let ((gmacs-extractor-overrides
                 '((fundamental-mode . gmacs-test-procedural--not-registered))))
            (should (eq 'gmacs-test-procedural--greedy
                        (gmacs-test-procedural--selected
                         (current-buffer))))))))))

(defun gmacs-test-procedural--lowly-args (counter)
  "Return registration args for a priority-1 extractor that never claims.
COUNTER is a one-element vector incremented on every extract call.  Its
model holds the single line \"lowly\", so it is recognisable."
  (list :probe #'ignore
        :extract (lambda (_buffer _region)
                   (cl-incf (aref counter 0))
                   (gmacs-test-procedural--extraction "outline" 0.5 "lowly"))
        :priority 1 :category "outline" :label "Lowly (test)"))

(ert-deftest gmacs-test-procedural-overrides-beat-priority-in-core ()
  "Both override variables beat a higher-priority claimant (API.org 5.5).
Independent of the cascade: a priority-1 extractor whose probe declines
is forced over a priority-121 extractor that claims everything, first by
`gmacs-buffer-extractor' (no probe runs), then by each key form of
`gmacs-extractor-overrides'.  The forced extractor's :extract really
runs, and an override key that does not match leaves priority in charge."
  (gmacs-test-require-api 'gmacs-select-extractor 'gmacs-extract
                          'gmacs-register-extractor 'gmacs-model-extractor
                          'gmacs-make-id 'gmacs-pos-key 'gmacs-extraction
                          'gmacs-node-document 'gmacs-node-line 'gmacs-span)
  (let ((probes (vector 0))
        (extracts (vector 0)))
    (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--greedy
        (gmacs-test-procedural--greedy-args probes)
      (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--lowly
          (gmacs-test-procedural--lowly-args extracts)
        (gmacs-test-procedural--with-buffer
          (gmacs-test-procedural--setup-shape 'prose)
          (should (eq 'gmacs-test-procedural--greedy
                      (gmacs-test-procedural--selected (current-buffer))))
          (setq-local gmacs-buffer-extractor 'gmacs-test-procedural--lowly)
          (aset probes 0 0)
          (should (eq 'gmacs-test-procedural--lowly
                      (gmacs-test-procedural--selected (current-buffer))))
          (let ((model (gmacs-test-extract (current-buffer))))
            (should (equal "gmacs-test-procedural--lowly"
                           (gmacs-test-call 'gmacs-model-extractor model)))
            (should (equal "lowly" (gmacs-test-model-text model)))
            (should (= 1 (aref extracts 0))))
          (should (= 0 (aref probes 0)))
          (kill-local-variable 'gmacs-buffer-extractor)
          (dolist (key (list 'fundamental-mode "\\`\\*gmacs-test-procedural"))
            (ert-info ((format "override key %S" key))
              (let ((gmacs-extractor-overrides
                     (list (cons key 'gmacs-test-procedural--lowly))))
                (should (eq 'gmacs-test-procedural--lowly
                            (gmacs-test-procedural--selected
                             (current-buffer)))))))
          (let ((gmacs-extractor-overrides
                 (list (cons 'prog-mode 'gmacs-test-procedural--lowly))))
            (should (eq 'gmacs-test-procedural--greedy
                        (gmacs-test-procedural--selected
                         (current-buffer))))))))))

(ert-deftest gmacs-test-procedural-buffer-override-beats-customize ()
  "The buffer-local override is consulted before the customize alist.
With the alist forcing the procedural extractor and the buffer-local
variable forcing another, the buffer-local one wins (API.org 5.5)."
  (gmacs-test-require-api 'gmacs-select-extractor 'gmacs-procedural-extract
                          'gmacs-register-extractor)
  (let ((probes (vector 0)))
    (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--greedy
        (gmacs-test-procedural--greedy-args probes)
      (gmacs-test-procedural--with-buffer
        (gmacs-test-procedural--setup-shape 'prose)
        (setq-local gmacs-buffer-extractor 'gmacs-test-procedural--greedy)
        (let ((gmacs-extractor-overrides
               (list (cons 'fundamental-mode gmacs-test-procedural--extractor))))
          (aset probes 0 0)
          (should (eq 'gmacs-test-procedural--greedy
                      (gmacs-test-procedural--selected (current-buffer))))
          (should (= 0 (aref probes 0))))))))

(defun gmacs-test-procedural--extract-or-fail (buffer &optional region)
  "Return `gmacs-extract' of BUFFER over REGION; a signal fails the test."
  (condition-case err
      (gmacs-test-extract buffer region)
    (error (ert-fail (list "gmacs-extract signalled" err)))))

(defun gmacs-test-procedural--check-fallback (model text-regexp)
  "Assert MODEL is the generic error model of API.org 5.7.
Its category is \"generic\", its view holds exactly one line node, and
its text matches TEXT-REGEXP."
  (should (equal "generic" (gmacs-test-model-category model)))
  (let* ((view (gmacs-test-call 'gmacs-model-view model))
         (lines (gmacs-test-procedural--nodes view "line")))
    (should (= 1 (length lines)))
    (should (string-match-p text-regexp (gmacs-test-model-text model)))))

(ert-deftest gmacs-test-procedural-extract-never-signals ()
  "`gmacs-extract' never signals (API.org 5.7, 9.1).
An extractor that signals yields a generic model whose single line node
carries the error text; one that returns garbage yields a generic model
too.  Neither the cascade nor any fixture is needed: this is the floor
under every extractor, the procedural one included."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-register-extractor
                          'gmacs-model-text 'gmacs-model-view
                          'gmacs-node-walk)
  (gmacs-test-procedural--quietly
    (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--broken
        (list :probe #'ignore
              :extract (lambda (_buffer _region)
                         (error "Deliberate test breakage 4242"))
              :priority 121 :category "generic" :label "Broken (test)")
      (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--garbage
          (list :probe #'ignore
                :extract (lambda (_buffer _region) "not an extraction")
                :priority 121 :category "generic" :label "Garbage (test)")
        (gmacs-test-procedural--with-buffer
          (insert "ordinary text\n")
          (setq-local gmacs-buffer-extractor 'gmacs-test-procedural--broken)
          (gmacs-test-procedural--check-fallback
           (gmacs-test-procedural--extract-or-fail (current-buffer))
           "Deliberate test breakage 4242")
          (setq-local gmacs-buffer-extractor 'gmacs-test-procedural--garbage)
          (let ((model (gmacs-test-procedural--extract-or-fail
                        (current-buffer))))
            (gmacs-test-procedural--check-fallback model "\\S-")
            (should-not (string-match-p "ordinary text"
                                        (gmacs-test-model-text model)))))))))

(ert-deftest gmacs-test-procedural-broken-step-never-signals ()
  "A cascade step that signals never escapes `gmacs-extract'.
`gmacs-procedural-steps' is rebound so a step that signals runs first,
ahead of the real seven, on an outline buffer.  The broken step must
really run, and `gmacs-extract' must return rather than signal (API.org
5.7, 9.1).  Either the cascade treats the broken step as declining and
the model accounts for the whole region, or the failure reaches
`gmacs-extract', which returns the generic one-line model carrying the
error text.  Both are allowed; a model that is neither is not."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-procedural-extract
                          'gmacs-procedural-steps 'gmacs-model-text
                          'gmacs-model-view 'gmacs-node-walk)
  (gmacs-test-procedural--quietly
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-outline)
      (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
      (let* ((ran 0)
             (real (gmacs-test-call 'gmacs-procedural-steps))
             (broken (lambda (_buffer _region)
                       (cl-incf ran)
                       (error "Deliberate step breakage 4343"))))
        (cl-letf (((symbol-function 'gmacs-procedural-steps)
                   (lambda () (cons broken (copy-sequence real)))))
          (let* ((model (gmacs-test-procedural--extract-or-fail
                         (current-buffer)))
                 (text (gmacs-test-model-text model)))
            (should (= 1 ran))
            (if (string-match-p "Deliberate step breakage 4343" text)
                (gmacs-test-procedural--check-fallback
                 model "Deliberate step breakage 4343")
              (should-not (gmacs-test-procedural--model-loss model)))))))))

(ert-deftest gmacs-test-procedural-extract-dead-buffer-never-signals ()
  "`gmacs-extract' on a killed buffer returns a generic model, quietly.
A render timer can race a `kill-buffer'; API.org 5.7 says never signal."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-text 'gmacs-model-view
                          'gmacs-node-walk)
  (gmacs-test-procedural--quietly
    (let ((dead (generate-new-buffer "*gmacs-test-procedural-dead*")))
      (gmacs-test-procedural--dispose dead)
      (should-not (buffer-live-p dead))
      (gmacs-test-procedural--with-buffer
        (gmacs-test-procedural--check-fallback
         (gmacs-test-procedural--extract-or-fail dead) "\\S-")))))

;;;; API.org 10.5: the seven steps in isolation

(ert-deftest gmacs-test-procedural-steps-are-the-documented-seven ()
  "`gmacs-procedural-steps' lists the seven steps in DESIGN.org 5 order."
  (gmacs-test-require-api 'gmacs-procedural-steps)
  (let ((steps (gmacs-test-call 'gmacs-procedural-steps)))
    (should (equal gmacs-test-procedural--step-names
                   (mapcar (lambda (step)
                             (or (and (symbolp step) step)
                                 (seq-find (lambda (name)
                                             (and (fboundp name)
                                                  (eq (symbol-function name)
                                                      step)))
                                           gmacs-test-procedural--step-names)
                                 step))
                           steps)))))

(ert-deftest gmacs-test-procedural-step-tabulated ()
  "Step 1: a tabulated list is a table at 1.00, harvested with no guessing.
Columns keep their labels and get types: Name is text and Size is a
number with numeric :values.  Each row's cells are the displayed
strings, a button cell included, :values parallels :cells, and each
row's :pos lies on that row's own line."
  (gmacs-test-require-api 'gmacs-procedural-step-tabulated 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-tabulated)
    (let* ((view (gmacs-test-procedural--check-result
                  (gmacs-test-procedural--run-step
                   'gmacs-procedural-step-tabulated)
                  '("table") 1.0))
           (table (car (gmacs-test-procedural--nodes view "table")))
           (columns (append (plist-get table :columns) nil))
           (rows (append (plist-get table :rows) nil)))
      (should table)
      (should (equal '("Name" "Size" "Modified")
                     (mapcar (lambda (c) (plist-get c :label)) columns)))
      (let ((keys (mapcar (lambda (c) (plist-get c :key)) columns)))
        (should (seq-every-p #'stringp keys))
        (should (= (length keys) (length (delete-dups (copy-sequence keys))))))
      (should (equal "text" (plist-get (nth 0 columns) :type)))
      (should (equal "number" (plist-get (nth 1 columns) :type)))
      (should (member (plist-get (nth 2 columns) :type) '("date" "text")))
      (should (eq t (plist-get table :sortable)))
      (should (equal gmacs-test-procedural--table-cells
                     (mapcar (lambda (row) (append (plist-get row :cells) nil))
                             rows)))
      (dolist (row rows)
        (let ((cells (plist-get row :cells))
              (values (plist-get row :values)))
          (should (vectorp cells))
          (should (seq-every-p #'stringp cells))
          (should (vectorp values))
          (should (= (length cells) (length values)))
          (should (eq :null (aref values 0)))
          (should (numberp (aref values 1)))
          (should (= (string-to-number (aref cells 1)) (aref values 1)))
          (when (equal "date" (plist-get (nth 2 columns) :type))
            (should (numberp (aref values 2))))
          (should (string-match-p
                   (regexp-quote (aref cells 0))
                   (save-excursion
                     (goto-char (plist-get row :pos))
                     (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position)))))))
      (should (= (length rows)
                 (length (delete-dups (mapcar (lambda (row)
                                                (plist-get row :id))
                                              rows))))))))

(ert-deftest gmacs-test-procedural-step-tabulated-declines-plain-text ()
  "Step 1 returns nil for a buffer that declares no tabulated list."
  (gmacs-test-require-api 'gmacs-procedural-step-tabulated)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-shape 'prose)
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-tabulated))))

(ert-deftest gmacs-test-procedural-step-comint ()
  "Step 2: a live process plus a prompt is a chat or line stream at 0.75.
When it is a chat, every command typed at a prompt is in a user turn."
  (gmacs-test-require-api 'gmacs-procedural-step-comint 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-comint)
    (let* ((result (gmacs-test-procedural--run-step
                    'gmacs-procedural-step-comint))
           (view (gmacs-test-procedural--check-result
                  result '("chat" "line") 0.75)))
      (when (equal "chat" (plist-get result :category))
        (let* ((chat (car (gmacs-test-procedural--nodes view "chat")))
               (turns (append (plist-get chat :turns) nil))
               (user-text (mapconcat
                           #'gmacs-test-procedural--node-text
                           (seq-filter (lambda (turn)
                                         (equal "user" (plist-get turn :role)))
                                       turns)
                           "\n")))
          (should chat)
          (should (string-match-p "\\_<ls\\_>" user-text))
          (should (string-match-p "echo hi" user-text))
          (should-not (string-match-p "README" user-text)))))))

(ert-deftest gmacs-test-procedural-step-comint-needs-a-live-process ()
  "Step 2 declines a comint buffer whose process has gone."
  (gmacs-test-require-api 'gmacs-procedural-step-comint)
  (gmacs-test-procedural--with-buffer
    (delete-process (gmacs-test-procedural--setup-comint))
    (should-not (get-buffer-process (current-buffer)))
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-comint))))

(ert-deftest gmacs-test-procedural-step-comint-needs-comint ()
  "Step 2 declines a live process in a buffer that declares no prompts.
A pipe process attached to a fundamental-mode buffer of prose, with no
comint mode and no `comint-prompt-regexp' or `comint-last-prompt', is
not a comint stream (DESIGN.org 5 step 2 needs both signals)."
  (gmacs-test-require-api 'gmacs-procedural-step-comint)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-shape 'prose)
    (make-pipe-process :name "gmacs-test-procedural-pipe"
                       :buffer (current-buffer)
                       :noquery t
                       :filter #'ignore
                       :sentinel #'ignore)
    (should (process-live-p (get-buffer-process (current-buffer))))
    (should-not (local-variable-p 'comint-prompt-regexp))
    (should-not (local-variable-p 'comint-last-prompt))
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-comint))))

(ert-deftest gmacs-test-procedural-step-imenu ()
  "Step 3: an imenu index becomes an outline at 0.80.
Each index entry is a section titled by its name at its position, in
order, and imenu's own *Rescan* pseudo-entry never becomes a section."
  (gmacs-test-require-api 'gmacs-procedural-step-imenu 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-imenu)
    (let* ((view (gmacs-test-procedural--check-result
                  (gmacs-test-procedural--run-step
                   'gmacs-procedural-step-imenu)
                  '("outline") 0.80))
           (titles (gmacs-test-procedural--section-titles view)))
      (should (equal '("Alpha" "Beta" "Gamma") titles))
      (should-not (member "*Rescan*" titles))
      (should (= (gmacs-test-procedural--line-start "Beta\n")
                 (plist-get (gmacs-test-procedural--section view "\\`Beta\\'")
                            :pos))))))

(ert-deftest gmacs-test-procedural-step-imenu-declines-empty-index ()
  "Step 3 returns nil when the imenu index is empty or unavailable."
  (gmacs-test-require-api 'gmacs-procedural-step-imenu)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-shape 'prose)
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-imenu)))
  (gmacs-test-procedural--with-buffer
    ;; fundamental-mode's default index function signals imenu-unavailable.
    (insert "Some text with no structure at all.\n")
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-imenu))))

(defun gmacs-test-procedural--strip-markers (title)
  "Return TITLE without a leading run of \"=\" outline markers."
  (replace-regexp-in-string "\\`=+ *" "" title))

(ert-deftest gmacs-test-procedural-step-outline ()
  "Step 4: `outline-regexp' headings become nested sections at 0.70.
Titles are the heading text in document order, and the level-2 heading
is nested inside the level-1 heading above it."
  (gmacs-test-require-api 'gmacs-procedural-step-outline 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-outline)
    (let* ((view (gmacs-test-procedural--check-result
                  (gmacs-test-procedural--run-step
                   'gmacs-procedural-step-outline)
                  '("outline") 0.70))
           (usage (gmacs-test-procedural--section view "Usage\\'"))
           (details (gmacs-test-procedural--section view "Details\\'")))
      (should (equal '("Intro" "Usage" "Details")
                     (mapcar #'gmacs-test-procedural--strip-markers
                             (gmacs-test-procedural--section-titles view))))
      (should usage)
      (should details)
      (should (> (plist-get details :level) (plist-get usage :level)))
      (should (memq details (gmacs-test-procedural--nodes usage "section"))))))

(ert-deftest gmacs-test-procedural-step-outline-declines-headingless-text ()
  "Step 4 returns nil when no line of the region is a heading."
  (gmacs-test-require-api 'gmacs-procedural-step-outline)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-shape 'prose)
    (setq-local outline-regexp "=+ ")
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-outline))))

(ert-deftest gmacs-test-procedural-step-prog ()
  "Step 5: a `prog-mode' buffer is code at 0.70 holding its source text."
  (gmacs-test-require-api 'gmacs-procedural-step-prog 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-prog)
    (let* ((view (gmacs-test-procedural--check-result
                  (gmacs-test-procedural--run-step 'gmacs-procedural-step-prog)
                  '("code") 0.70))
           (code (gmacs-test-procedural--nodes view "code")))
      (should code)
      (should (string-match-p "return 0;"
                              (mapconcat #'gmacs-test-procedural--node-text
                                         code "\n"))))))

(ert-deftest gmacs-test-procedural-step-prog-declines-prose ()
  "Step 5 returns nil for unfontified prose outside `prog-mode'."
  (gmacs-test-require-api 'gmacs-procedural-step-prog)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-shape 'prose)
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-prog))))

(ert-deftest gmacs-test-procedural-detect-shape ()
  "`gmacs-procedural-detect-shape' names each sample's shape, purely.
Diff hunks, markdown fences, JSON, XML, log timestamps and prose."
  (gmacs-test-require-api 'gmacs-procedural-detect-shape)
  (dolist (entry gmacs-test-procedural--shapes)
    (ert-info ((format "shape %s" (car entry)))
      (should (eq (car entry)
                  (gmacs-test-call 'gmacs-procedural-detect-shape
                                   (cdr entry))))))
  (should (eq 'json (gmacs-test-call 'gmacs-procedural-detect-shape
                                     "[1, 2, {\"a\": false}]\n"))))

(ert-deftest gmacs-test-procedural-step-regexp ()
  "Step 6: text-shape heuristics claim at 0.40 with a fitting category.
A diff is \"diff\", markdown \"outline\", JSON \"code\" and a timestamped
log \"line\" (TESTING.org 4's table); XML is claimed in some category."
  (gmacs-test-require-api 'gmacs-procedural-step-regexp 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (dolist (case '((diff "diff") (markdown "outline") (json "code")
                  (log "line")
                  (xml "chat" "outline" "code" "table" "diff" "line"
                       "generic")))
    (ert-info ((format "shape %s" (car case)))
      (gmacs-test-procedural--with-buffer
        (gmacs-test-procedural--setup-shape (car case))
        (gmacs-test-procedural--check-result
         (gmacs-test-procedural--run-step 'gmacs-procedural-step-regexp)
         (cdr case) 0.40)))))

(ert-deftest gmacs-test-procedural-step-regexp-declines-prose ()
  "Step 6 returns nil for prose, leaving it to the generic fallback."
  (gmacs-test-require-api 'gmacs-procedural-step-regexp)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-shape 'prose)
    (should-not (gmacs-test-procedural--run-step
                 'gmacs-procedural-step-regexp))))

(ert-deftest gmacs-test-procedural-step-generic ()
  "Step 7: the fallback is generic at 0.10, never nil, and loses nothing.
Checked on prose and on an empty buffer."
  (gmacs-test-require-api 'gmacs-procedural-step-generic 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-shape 'prose)
    (gmacs-test-procedural--check-result
     (gmacs-test-procedural--run-step 'gmacs-procedural-step-generic)
     '("generic") 0.10))
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--check-result
     (gmacs-test-procedural--run-step 'gmacs-procedural-step-generic)
     '("generic") 0.10)))

(defun gmacs-test-procedural--lines-region (from-text &optional to-text)
  "Return a region of whole lines from the line holding FROM-TEXT.
It ends at the start of the line holding TO-TEXT, or at `point-max'."
  (list :start (gmacs-test-procedural--line-start from-text)
        :end (if to-text (gmacs-test-procedural--line-start to-text) (point-max))
        :bufferEnd (point-max)))

(ert-deftest gmacs-test-procedural-steps-honour-a-sub-region ()
  "Every step models only the REGION it is given (DESIGN.org 5 windowing).
Each step runs on its own synthetic buffer over a region of whole lines
that leaves text out on at least one side.  It must still claim with its
documented category and confidence, and its view must hold exactly the
region's text: a step that reads the whole buffer, or harvests every
table row, imenu entry or prompt regardless of the region, puts text
from outside the region into the view and goes red."
  (gmacs-test-require-api 'gmacs-procedural-step-tabulated
                          'gmacs-procedural-step-comint
                          'gmacs-procedural-step-imenu
                          'gmacs-procedural-step-outline
                          'gmacs-procedural-step-prog
                          'gmacs-procedural-step-regexp
                          'gmacs-procedural-step-generic
                          'gmacs-node-walk 'gmacs-node-text
                          'gmacs-text-normalize)
  (ert-info ("step 1: only the beta row")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-tabulated)
      (let* ((region (gmacs-test-procedural--lines-region "beta" "gamma"))
             (view (gmacs-test-procedural--check-result
                    (gmacs-test-procedural--run-step
                     'gmacs-procedural-step-tabulated region)
                    '("table") 1.0 region))
             (tables (gmacs-test-procedural--nodes view "table")))
        (should (= 1 (length tables)))
        (should (equal '(("beta" "7" "2025-11-30"))
                       (mapcar (lambda (row) (append (plist-get row :cells) nil))
                               (plist-get (car tables) :rows)))))))
  (ert-info ("step 2: only the second command")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-comint)
      (let* ((region (list :start (gmacs-test-procedural--line-start "echo hi")
                           :end (point-max) :bufferEnd (point-max)))
             (result (gmacs-test-procedural--run-step
                      'gmacs-procedural-step-comint region))
             (view (gmacs-test-procedural--check-result
                    result '("chat" "line") 0.75 region)))
        (should-not (string-match-p
                     "README" (gmacs-test-procedural--node-text view))))))
  (ert-info ("step 3: only the Beta and Gamma entries")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-imenu)
      (let* ((region (gmacs-test-procedural--lines-region "Beta\n"))
             (view (gmacs-test-procedural--check-result
                    (gmacs-test-procedural--run-step
                     'gmacs-procedural-step-imenu region)
                    '("outline") 0.80 region)))
        (should (equal '("Beta" "Gamma")
                       (gmacs-test-procedural--section-titles view))))))
  (ert-info ("step 4: only the Usage subtree")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-outline)
      (let* ((region (gmacs-test-procedural--lines-region "= Usage"))
             (view (gmacs-test-procedural--check-result
                    (gmacs-test-procedural--run-step
                     'gmacs-procedural-step-outline region)
                    '("outline") 0.70 region)))
        (should (equal '("Usage" "Details")
                       (mapcar #'gmacs-test-procedural--strip-markers
                               (gmacs-test-procedural--section-titles view)))))))
  (ert-info ("step 5: only the body of main")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-prog)
      (let ((region (gmacs-test-procedural--lines-region "{" "}")))
        (gmacs-test-procedural--check-result
         (gmacs-test-procedural--run-step 'gmacs-procedural-step-prog region)
         '("code") 0.70 region))))
  (ert-info ("step 6: only the two middle log lines")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-shape 'log)
      (let ((region (gmacs-test-procedural--lines-region "WARN" "INFO shutting")))
        (gmacs-test-procedural--check-result
         (gmacs-test-procedural--run-step 'gmacs-procedural-step-regexp region)
         '("line") 0.40 region))))
  (ert-info ("step 7: only the second line of prose")
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-shape 'prose)
      (let ((region (gmacs-test-procedural--lines-region "thirteen." "to escape")))
        (gmacs-test-procedural--check-result
         (gmacs-test-procedural--run-step 'gmacs-procedural-step-generic region)
         '("generic") 0.10 region)))))

(ert-deftest gmacs-test-procedural-shape-is-judged-on-the-window ()
  "Step 6 classifies the window's text, not the whole buffer's.
Prose fills the first `gmacs-render-span' characters and a diff follows.
Undisplayed, `gmacs-extract' models only the prose window, so the
forced procedural extractor must call it generic and hold no diff text;
the same buffer over a region holding the diff is a diff at 0.40.  A
cascade that sniffs the whole buffer calls the prose window a diff."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-procedural-extract
                          'gmacs-procedural-step-regexp 'gmacs-model-text
                          'gmacs-model-region 'gmacs-model-opaque-ranges
                          'gmacs-node-walk 'gmacs-node-text
                          'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (dotimes (_ 8)
      (insert (gmacs-test-procedural--shape-text 'prose) "\n"))
    (let ((prose-end (point)))
      (insert (gmacs-test-procedural--shape-text 'diff))
      (setq-local imenu-create-index-function #'ignore)
      (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
      (goto-char (point-min))
      (should-not (get-buffer-window (current-buffer) t))
      (let* ((gmacs-render-span (- prose-end (point-min)))
             (model (gmacs-test-extract (current-buffer))))
        (should (equal (list :start (point-min) :end prose-end
                             :bufferEnd (point-max))
                       (gmacs-test-model-region model)))
        (should (equal "generic" (gmacs-test-model-category model)))
        (should-not (string-match-p "diff --git\\|@@ "
                                    (gmacs-test-model-text model)))
        (should-not (gmacs-test-procedural--model-loss model)))
      (let ((region (list :start prose-end :end (point-max)
                          :bufferEnd (point-max))))
        (gmacs-test-procedural--check-result
         (gmacs-test-procedural--run-step 'gmacs-procedural-step-regexp region)
         '("diff") 0.40 region)))))

;;;; API.org 10.5: first match wins, in order

(defun gmacs-test-procedural--check-precedence (setup earlier laters
                                                      categories confidence)
  "Assert the cascade picks EARLIER in a buffer LATERS would also claim.
SETUP prepares the buffer.  Every step in LATERS must claim it when
called alone, EARLIER must claim it, and `gmacs-procedural-extract' must
return EARLIER's category, one of CATEGORIES, at CONFIDENCE."
  (apply #'gmacs-test-require-api 'gmacs-procedural-extract earlier laters)
  (gmacs-test-procedural--with-buffer
    (funcall setup)
    (dolist (later laters)
      (ert-info ((format "%s must also claim this buffer" later))
        (should (gmacs-test-procedural--run-step later))))
    (let ((first (gmacs-test-procedural--run-step earlier))
          (result (gmacs-test-procedural--run-step 'gmacs-procedural-extract)))
      (should first)
      (gmacs-test-procedural--check-result result categories confidence)
      (should (equal (plist-get first :category)
                     (plist-get result :category))))))

(ert-deftest gmacs-test-procedural-order-tabulated-first ()
  "A table that also has an imenu index and outline headings is a table."
  (gmacs-test-procedural--check-precedence
   (lambda ()
     (gmacs-test-procedural--setup-tabulated)
     (let ((alpha (gmacs-test-procedural--line-start "alpha")))
       (setq-local imenu-create-index-function
                   (lambda () (list (cons "alpha" alpha)))))
     (setq-local outline-regexp "  [a-z]"))
   'gmacs-procedural-step-tabulated
   '(gmacs-procedural-step-imenu gmacs-procedural-step-outline)
   '("table") 1.0))

(ert-deftest gmacs-test-procedural-order-comint-before-imenu ()
  "A comint session with an imenu index is a stream at 0.75, not 0.80.
Order, not confidence, decides: step 2 runs before step 3."
  (gmacs-test-procedural--check-precedence
   (lambda ()
     (gmacs-test-procedural--setup-comint)
     (let ((ls (gmacs-test-procedural--line-start "ls")))
       (setq-local imenu-create-index-function
                   (lambda () (list (cons "ls" ls))))))
   'gmacs-procedural-step-comint
   '(gmacs-procedural-step-imenu)
   '("chat" "line") 0.75))

(ert-deftest gmacs-test-procedural-order-imenu-before-outline ()
  "Headings that imenu also indexes yield the imenu outline at 0.80."
  (gmacs-test-procedural--check-precedence
   (lambda ()
     (gmacs-test-procedural--setup-outline)
     (setq-local imenu-create-index-function
                 #'gmacs-test-procedural--heading-index))
   'gmacs-procedural-step-imenu
   '(gmacs-procedural-step-outline)
   '("outline") 0.80))

(ert-deftest gmacs-test-procedural-order-outline-before-prog ()
  "A `prog-mode' buffer with outline headings is an outline at 0.70."
  (gmacs-test-procedural--check-precedence
   (lambda ()
     (gmacs-test-procedural--setup-prog
      "// = Setup\nint x = 1;\n// = Run\nrun(x);\n")
     (setq-local outline-regexp "// =+ "))
   'gmacs-procedural-step-outline
   '(gmacs-procedural-step-prog)
   '("outline") 0.70))

(ert-deftest gmacs-test-procedural-order-prog-before-regexp ()
  "A `prog-mode' buffer whose text looks like a diff is code at 0.70."
  (gmacs-test-procedural--check-precedence
   (lambda ()
     (gmacs-test-procedural--setup-prog
      (gmacs-test-procedural--shape-text 'diff)))
   'gmacs-procedural-step-prog
   '(gmacs-procedural-step-regexp)
   '("code") 0.70))

(ert-deftest gmacs-test-procedural-order-regexp-before-generic ()
  "Diff-shaped text in a plain buffer is a diff at 0.40, not generic."
  (gmacs-test-procedural--check-precedence
   (lambda () (gmacs-test-procedural--setup-shape 'diff))
   'gmacs-procedural-step-regexp
   '(gmacs-procedural-step-generic)
   '("diff") 0.40))

(ert-deftest gmacs-test-procedural-extract-stops-at-first-claiming-step ()
  "`gmacs-procedural-extract' walks `gmacs-procedural-steps' in order.
With the list rebound to seven recording stubs of which the fourth
claims, exactly the first four run, in order, each with the buffer and
region it was given, and the fourth's result is returned."
  (gmacs-test-require-api 'gmacs-procedural-extract 'gmacs-procedural-steps
                          'gmacs-extraction 'gmacs-node-document)
  (gmacs-test-procedural--with-buffer
    (insert "plain words\n")
    (let* ((calls nil)
           (buffer (current-buffer))
           (region (gmacs-test-procedural--whole-region))
           (claim (gmacs-test-procedural--extraction "outline" 0.33
                                                     "plain words"))
           (stubs (mapcar (lambda (n)
                            (lambda (b r)
                              (push (list n (eq b buffer) (equal r region))
                                    calls)
                              (and (= n 4) claim)))
                          '(1 2 3 4 5 6 7))))
      (cl-letf (((symbol-function 'gmacs-procedural-steps)
                 (lambda () stubs)))
        (let ((result (gmacs-test-call 'gmacs-procedural-extract
                                       buffer region)))
          (should (equal '((1 t t) (2 t t) (3 t t) (4 t t)) (nreverse calls)))
          (should (equal "outline" (plist-get result :category)))
          (should (gmacs-test-procedural--approx=
                   (plist-get result :confidence) 0.33)))))))

;;;; API.org 5.6 and 10.5: windowing, fontification and imenu budgets

(defconst gmacs-test-procedural--huge-lines 200000
  "Line count of the buffer the windowing test builds.")

(defun gmacs-test-procedural--fill-huge ()
  "Fill the current buffer with `gmacs-test-procedural--huge-lines' lines."
  (dotimes (i gmacs-test-procedural--huge-lines)
    (insert (format "row %06d lorem ipsum dolor\n" (1+ i))))
  (goto-char (point-min)))

(ert-deftest gmacs-test-procedural-huge-buffer-extracts-only-the-window ()
  "A 200,000-line buffer extracts in bounded time and only its region.
Undisplayed, the default region is the first `gmacs-render-span'
characters (API.org 5.6); the model's text is that region and nothing
past it.  An explicit REGION in the middle is honoured the same way."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-procedural-extract
                          'gmacs-model-text 'gmacs-model-region
                          'gmacs-model-opaque-ranges 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--fill-huge)
    (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
    (should-not (get-buffer-window (current-buffer) t))
    (let* ((gmacs-render-span 40000)
           (gmacs-render-margin 4000)
           (timed (gmacs-test-procedural--elapsed
                   (lambda () (gmacs-test-extract (current-buffer)))))
           (model (cdr timed))
           (region (gmacs-test-model-region model))
           (text (gmacs-test-model-text model)))
      (ert-info ((format "default region took %.2fs" (car timed)))
        (should (< (car timed) 5.0)))
      (should (= (point-min) (plist-get region :start)))
      (should (= (plist-get region :end) (+ (point-min) gmacs-render-span)))
      (should (= (point-max) (plist-get region :bufferEnd)))
      (should (<= (length text) (+ gmacs-render-span 1000)))
      (should (string-match-p "row 000001 " text))
      (should-not (string-match-p "row 199999 " text))
      (should-not (gmacs-test-procedural--model-loss model)))
    (let* ((start (gmacs-test-procedural--line-start "row 100000 "))
           (explicit (list :start start :end (+ start 2000)
                           :bufferEnd (point-max)))
           (timed (gmacs-test-procedural--elapsed
                   (lambda () (gmacs-test-extract (current-buffer) explicit))))
           (model (cdr timed))
           (text (gmacs-test-model-text model)))
      (ert-info ((format "explicit region took %.2fs" (car timed)))
        (should (< (car timed) 5.0)))
      (should (equal explicit (gmacs-test-model-region model)))
      (should (string-match-p "row 100000 " text))
      (should-not (string-match-p "row 000001 " text))
      (should-not (string-match-p "row 100200 " text))
      (should-not (gmacs-test-procedural--model-loss model)))))

(ert-deftest gmacs-test-procedural-huge-buffer-extracts-only-the-visible-window ()
  "A displayed 200,000-line buffer extracts only its window plus margin.
The buffer is shown in the selected window scrolled to row 100,000; the
default region must be `window-start' minus `gmacs-render-margin' to
`window-end' plus the margin (API.org 5.6), and the model must hold that
text and nothing near either end of the buffer.  The daemon's initial
frame is never redisplayed, so its `window-end' is meaningless; it is
stubbed to a 2,000-character screenful past `window-start'."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-procedural-extract
                          'gmacs-model-text 'gmacs-model-region
                          'gmacs-model-opaque-ranges 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--fill-huge)
    (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
    (let* ((buffer (current-buffer))
           (start (gmacs-test-procedural--line-start "row 100000 "))
           (screen-end (+ start 2000))
           (real-window-end (symbol-function 'window-end))
           (gmacs-render-span 40000)
           (gmacs-render-margin 4000))
      (save-window-excursion
        (let ((window (selected-window)))
          (set-window-buffer window buffer)
          (set-window-start window start t)
          (should (eq window (get-buffer-window buffer t)))
          (should (= start (window-start window)))
          (cl-letf (((symbol-function 'window-end)
                     (lambda (&optional win update)
                       (if (eq (or win (selected-window)) window)
                           screen-end
                         (funcall real-window-end win update)))))
            (let* ((timed (gmacs-test-procedural--elapsed
                           (lambda () (gmacs-test-extract buffer))))
                   (model (cdr timed))
                   (text (gmacs-test-model-text model)))
              (ert-info ((format "visible region took %.2fs" (car timed)))
                (should (< (car timed) 5.0)))
              (should (equal (list :start (- start gmacs-render-margin)
                                   :end (+ screen-end gmacs-render-margin)
                                   :bufferEnd (point-max))
                             (gmacs-test-model-region model)))
              (should (string-match-p "row 100000 " text))
              (should-not (string-match-p "row 000001 " text))
              (should-not (string-match-p "row 199999 " text))
              (should-not (gmacs-test-procedural--model-loss model)))))))))

(ert-deftest gmacs-test-procedural-region-limits-the-outline ()
  "The cascade only models its region: a region starting at the second
heading yields no section for the first, and accounts for exactly the
region's text."
  (gmacs-test-require-api 'gmacs-procedural-extract 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-text-normalize)
  (gmacs-test-procedural--with-buffer
    (gmacs-test-procedural--setup-outline)
    (let* ((region (list :start (gmacs-test-procedural--line-start "= Usage")
                         :end (point-max) :bufferEnd (point-max)))
           (result (gmacs-test-procedural--run-step 'gmacs-procedural-extract
                                                    region))
           (view (gmacs-test-procedural--check-result result '("outline") 0.70
                                                      region))
           (titles (mapcar #'gmacs-test-procedural--strip-markers
                           (gmacs-test-procedural--section-titles view))))
      (should (equal '("Usage" "Details") titles)))))

(ert-deftest gmacs-test-procedural-fontify-is-bounded-and-regional ()
  "`font-lock-ensure' runs only over the region and within the timeout.
It is replaced by a stub that records its bounds and sleeps for 30s;
with `gmacs-fontify-timeout' at 0.2s, extraction still returns within
1.5s with a valid model (API.org 5.7 step 3, DESIGN.org 5)."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-procedural-extract
                          'gmacs-model-region 'gmacs-model-category)
  (gmacs-test-procedural--with-buffer
    (dotimes (i 3000)
      (insert (format "line %d of some text\n" i)))
    (goto-char (point-min))
    (setq-local font-lock-mode t)
    (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
    (let* ((calls nil)
           (gmacs-fontify-timeout 0.2)
           (region (list :start 101 :end 2101 :bufferEnd (point-max)))
           (timed
            (cl-letf (((symbol-function 'font-lock-ensure)
                       (lambda (&optional beg end)
                         (push (cons beg end) calls)
                         (gmacs-test-procedural--stall 30))))
              (gmacs-test-procedural--elapsed
               (lambda () (gmacs-test-extract (current-buffer) region))))))
      (ert-info ((format "extraction took %.2fs; calls %S" (car timed) calls))
        (should calls)
        (should (< (car timed) 1.5))
        (dolist (call calls)
          (should (integerp (car call)))
          (should (integerp (cdr call)))
          (should (>= (car call) 101))
          (should (<= (cdr call) 2101))))
      (should (equal region (gmacs-test-model-region (cdr timed))))
      (should (stringp (gmacs-test-model-category (cdr timed)))))))

(ert-deftest gmacs-test-procedural-fontify-is-bounded-in-core ()
  "`gmacs-extract' bounds `font-lock-ensure' by region and timeout.
Independent of the cascade: a test extractor is forced, `font-lock-ensure'
is a stub that records its bounds and sleeps 30s, and with
`gmacs-fontify-timeout' at 0.2s the extraction returns within 1.5s,
having fontified only inside the region, and the extractor still ran
afterwards (API.org 5.7 step 3)."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-register-extractor
                          'gmacs-model-region 'gmacs-model-extractor
                          'gmacs-make-id 'gmacs-pos-key 'gmacs-extraction
                          'gmacs-node-document 'gmacs-node-line 'gmacs-span)
  (let ((extracts (vector 0)))
    (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--lowly
        (gmacs-test-procedural--lowly-args extracts)
      (gmacs-test-procedural--with-buffer
        (dotimes (i 3000)
          (insert (format "line %d of some text\n" i)))
        (goto-char (point-min))
        (setq-local font-lock-mode t)
        (setq-local gmacs-buffer-extractor 'gmacs-test-procedural--lowly)
        (let* ((calls nil)
               (gmacs-fontify-timeout 0.2)
               (region (list :start 101 :end 2101 :bufferEnd (point-max)))
               (timed
                (cl-letf (((symbol-function 'font-lock-ensure)
                           (lambda (&optional beg end)
                             (push (cons beg end) calls)
                             (gmacs-test-procedural--stall 30))))
                  (gmacs-test-procedural--elapsed
                   (lambda () (gmacs-test-extract (current-buffer) region))))))
          (ert-info ((format "extraction took %.2fs; calls %S"
                             (car timed) calls))
            (should calls)
            (should (< (car timed) 1.5))
            (dolist (call calls)
              (should (integerp (car call)))
              (should (integerp (cdr call)))
              (should (>= (car call) 101))
              (should (<= (cdr call) 2101))))
          (should (= 1 (aref extracts 0)))
          (should (equal "gmacs-test-procedural--lowly"
                         (gmacs-test-call 'gmacs-model-extractor (cdr timed))))
          (should (equal region (gmacs-test-model-region (cdr timed)))))))))

(ert-deftest gmacs-test-procedural-fontify-honours-the-timeout-variable ()
  "The fontification bound is `gmacs-fontify-timeout', not a constant.
A forced test extractor isolates the core.  `font-lock-ensure' stalls
for 30s; at a timeout of 0.2s and again at 0.6s the stall must be cut
off at about that many seconds.  A bound hard-coded to the 1.0s default,
or to any one value, fails at least one of the two (API.org 5.7 step 3)."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-register-extractor
                          'gmacs-make-id 'gmacs-pos-key 'gmacs-extraction
                          'gmacs-node-document 'gmacs-node-line 'gmacs-span)
  (gmacs-test-procedural--with-extractor 'gmacs-test-procedural--lowly
      (gmacs-test-procedural--lowly-args (vector 0))
    (gmacs-test-procedural--with-buffer
      (dotimes (i 300)
        (insert (format "line %d of some text\n" i)))
      (goto-char (point-min))
      (setq-local font-lock-mode t)
      (setq-local gmacs-buffer-extractor 'gmacs-test-procedural--lowly)
      (dolist (timeout '(0.2 0.6))
        (let ((durations (vector nil))
              (gmacs-fontify-timeout timeout))
          (cl-letf (((symbol-function 'font-lock-ensure)
                     (lambda (&optional _beg _end)
                       (gmacs-test-procedural--timed-stall durations 30))))
            (gmacs-test-procedural--elapsed
             (lambda () (gmacs-test-extract (current-buffer)))))
          (gmacs-test-procedural--check-stalls durations timeout))))))

(ert-deftest gmacs-test-procedural-imenu-timeout-falls-through ()
  "A slow imenu index degrades instead of hanging (DESIGN.org 5).
With an index function that sleeps 30s and `gmacs-imenu-timeout' at
0.2s, `gmacs-procedural-imenu-index' returns nil promptly, step 3
declines, and the cascade falls through to the outline step at 0.70."
  (gmacs-test-require-api 'gmacs-procedural-imenu-index
                          'gmacs-procedural-step-imenu
                          'gmacs-procedural-extract
                          'gmacs-procedural-clear-cache)
  (gmacs-test-procedural--quietly
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-outline)
      (setq-local imenu-create-index-function
                  (lambda ()
                    (gmacs-test-procedural--stall 30)
                    (gmacs-test-procedural--heading-index)))
      (let ((gmacs-imenu-timeout 0.2))
        (gmacs-test-call 'gmacs-procedural-clear-cache (current-buffer))
        (let ((timed (gmacs-test-procedural--elapsed
                      (lambda ()
                        (gmacs-test-call 'gmacs-procedural-imenu-index
                                         (current-buffer))))))
          (should (< (car timed) 1.5))
          (should-not (cdr timed)))
        (let ((timed (gmacs-test-procedural--elapsed
                      (lambda () (gmacs-test-procedural--run-step
                                  'gmacs-procedural-step-imenu)))))
          (should (< (car timed) 1.5))
          (should-not (cdr timed)))
        (let ((timed (gmacs-test-procedural--elapsed
                      (lambda () (gmacs-test-procedural--run-step
                                  'gmacs-procedural-extract)))))
          (should (< (car timed) 2.0))
          (gmacs-test-procedural--check-result (cdr timed) '("outline") 0.70))
        ;; The same through the one entry point, with the cache cold again.
        (gmacs-test-call 'gmacs-procedural-clear-cache (current-buffer))
        (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
        (let* ((timed (gmacs-test-procedural--elapsed
                       (lambda () (gmacs-test-extract (current-buffer)))))
               (model (cdr timed)))
          (should (< (car timed) 2.0))
          (should (equal "outline" (gmacs-test-model-category model)))
          (should (gmacs-test-procedural--approx=
                   (gmacs-test-model-confidence model) 0.70))
          (should-not (gmacs-test-procedural--model-loss model)))))))

(ert-deftest gmacs-test-procedural-imenu-honours-the-timeout-variable ()
  "The imenu bound is `gmacs-imenu-timeout', not a constant.
The index function stalls for 30s; with the cache cleared before each
call, a timeout of 0.2s and then of 0.6s must each cut the stall off at
about that many seconds and yield nil.  A bound hard-coded to the 0.5s
default, or to any one value, fails at least one of the two (API.org
10.5)."
  (gmacs-test-require-api 'gmacs-procedural-imenu-index
                          'gmacs-procedural-clear-cache)
  (gmacs-test-procedural--quietly
    (gmacs-test-procedural--with-buffer
      (gmacs-test-procedural--setup-outline)
      (let ((durations (vector nil)))
        (setq-local imenu-create-index-function
                    (lambda ()
                      (gmacs-test-procedural--timed-stall durations 30)
                      (gmacs-test-procedural--heading-index)))
        (dolist (timeout '(0.2 0.6))
          (aset durations 0 nil)
          (let ((gmacs-imenu-timeout timeout))
            (gmacs-test-call 'gmacs-procedural-clear-cache (current-buffer))
            (should-not (cdr (gmacs-test-procedural--elapsed
                              (lambda ()
                                (gmacs-test-call 'gmacs-procedural-imenu-index
                                                 (current-buffer))))))
            (gmacs-test-procedural--check-stalls durations timeout)))))))

(ert-deftest gmacs-test-procedural-imenu-index-is-cached-per-tick ()
  "The imenu index is cached per buffer and modification tick.
A second call on an unchanged buffer does not rebuild it; an edit makes
the next call see the new heading; two buffers never share an entry."
  (gmacs-test-require-api 'gmacs-procedural-imenu-index
                          'gmacs-procedural-clear-cache)
  (let ((calls 0))
    (gmacs-test-procedural--with-buffer
      (insert "= Alpha\nbody\n= Beta\nbody\n")
      (setq-local imenu-create-index-function
                  (lambda ()
                    (cl-incf calls)
                    (gmacs-test-procedural--heading-index)))
      (should (eq t (gmacs-test-call 'gmacs-procedural-clear-cache
                                     (current-buffer))))
      (let ((first (gmacs-test-call 'gmacs-procedural-imenu-index
                                    (current-buffer)))
            (second (gmacs-test-call 'gmacs-procedural-imenu-index
                                     (current-buffer))))
        (should (assoc "Alpha" first))
        (should (assoc "Beta" first))
        (should (equal first second))
        (should (= 1 calls)))
      (goto-char (point-max))
      (insert "= Gamma\nbody\n")
      (should (assoc "Gamma" (gmacs-test-call 'gmacs-procedural-imenu-index
                                              (current-buffer))))
      (should (= 2 calls))
      (let ((this (current-buffer)))
        (gmacs-test-procedural--with-buffer
          (insert "= Alpha\nbody\n= Other\nbody\n= Gamma\nbody\n")
          (setq-local imenu-create-index-function
                      #'gmacs-test-procedural--heading-index)
          (let ((index (gmacs-test-call 'gmacs-procedural-imenu-index
                                        (current-buffer))))
            (should (assoc "Other" index))
            (should-not (assoc "Beta" index))))
        (should (assoc "Beta" (gmacs-test-call 'gmacs-procedural-imenu-index
                                               this)))))
    (should (eq t (gmacs-test-call 'gmacs-procedural-clear-cache)))))

(ert-deftest gmacs-test-procedural-imenu-cache-is-keyed-by-buffer ()
  "Two buffers at the same modification tick never share a cache entry.
Both buffers get one insertion of equal length, so their
`buffer-chars-modified-tick's are equal (asserted): a cache keyed by the
tick alone would hand the second buffer the first one's index.  Each
buffer gets its own headings, and returning to the first buffer reuses
its entry instead of rebuilding it (API.org 10.5)."
  (gmacs-test-require-api 'gmacs-procedural-imenu-index
                          'gmacs-procedural-clear-cache)
  (let ((calls (vector 0 0)))
    (gmacs-test-procedural--with-buffer
      (let ((first (current-buffer)))
        (insert "= Alpha\nbody\n= Beta\nbody\n")
        (setq-local imenu-create-index-function
                    (lambda ()
                      (cl-incf (aref calls 0))
                      (gmacs-test-procedural--heading-index)))
        (gmacs-test-procedural--with-buffer
          (insert "= Other\nbody\n= Delta\nbody\n")
          (setq-local imenu-create-index-function
                      (lambda ()
                        (cl-incf (aref calls 1))
                        (gmacs-test-procedural--heading-index)))
          (should (= (buffer-chars-modified-tick first)
                     (buffer-chars-modified-tick)))
          (gmacs-test-call 'gmacs-procedural-clear-cache first)
          (gmacs-test-call 'gmacs-procedural-clear-cache (current-buffer))
          (let ((index (gmacs-test-call 'gmacs-procedural-imenu-index first)))
            (should (assoc "Alpha" index))
            (should-not (assoc "Other" index)))
          (let ((index (gmacs-test-call 'gmacs-procedural-imenu-index
                                        (current-buffer))))
            (should (assoc "Other" index))
            (should (assoc "Delta" index))
            (should-not (assoc "Alpha" index)))
          (let ((index (gmacs-test-call 'gmacs-procedural-imenu-index first)))
            (should (assoc "Beta" index))
            (should-not (assoc "Delta" index)))
          (should (equal [1 1] calls)))))))

;;;; I2 over the corpus, and goldens

(ert-deftest gmacs-test-procedural-no-content-loss-over-corpus ()
  "I2 for the procedural layer itself, over every fixture.
`gmacs-buffer-extractor' forces the procedural extractor, so a specific
extractor winning a fixture cannot hide content the cascade would drop.
An empty corpus fails rather than passing vacuously."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-procedural-extract
                          'gmacs-model-text 'gmacs-model-extractor
                          'gmacs-model-region 'gmacs-model-opaque-ranges
                          'gmacs-text-normalize)
  (let ((names (gmacs-test-fixture-names))
        (problems nil))
    (unless names
      (ert-fail (list "Fixture corpus is empty: I2 cannot pass vacuously"
                      :directory (abbreviate-file-name
                                  gmacs-test-fixtures-dir))))
    (dolist (name names)
      (gmacs-test-with-fixture name
        (setq-local gmacs-buffer-extractor gmacs-test-procedural--extractor)
        (let* ((model (gmacs-test-extract (current-buffer)))
               (extractor (gmacs-test-call 'gmacs-model-extractor model))
               (loss (gmacs-test-procedural--model-loss model)))
          (unless (equal extractor (symbol-name
                                    gmacs-test-procedural--extractor))
            (push (list name :extractor extractor) problems))
          (when loss
            (push (list name :category (gmacs-test-model-category model)
                        :loss loss)
                  problems)))))
    (should-not (nreverse problems))))

(defun gmacs-test-procedural--golden-names ()
  "Return the basenames of every golden in `gmacs-test-expected-dir'."
  (and (file-directory-p gmacs-test-expected-dir)
       (sort (mapcar #'file-name-base
                     (directory-files gmacs-test-expected-dir nil
                                      "\\`[^.#][^/]*\\.json\\'"))
             #'string<)))

(defun gmacs-test-procedural--shape-difference (a b &optional path)
  "Return (PATH A-PART B-PART) at the first difference of A and B, or nil.
Plists are compared key by key, so two that differ only in key order,
as a hand-written golden may, are the same shape; a key present on one
side only is a difference."
  (cond
   ((equal a b) nil)
   ((and (gmacs-test--keyword-plist-p a) (gmacs-test--keyword-plist-p b))
    (let ((keys (delete-dups
                 (append (cl-loop for (k _) on a by #'cddr collect k)
                         (cl-loop for (k _) on b by #'cddr collect k)))))
      (cl-some (lambda (key)
                 (let ((where (append path (list key)))
                       (print-length 6)
                       (print-level 3))
                   (cond
                    ((not (plist-member a key))
                     (list where :absent (format "%S" (plist-get b key))))
                    ((not (plist-member b key))
                     (list where (format "%S" (plist-get a key)) :absent))
                    (t (gmacs-test-procedural--shape-difference
                        (plist-get a key) (plist-get b key) where)))))
               keys)))
   ((and (vectorp a) (vectorp b) (= (length a) (length b)))
    (cl-loop for i below (length a)
             thereis (gmacs-test-procedural--shape-difference
                      (aref a i) (aref b i) (append path (list i)))))
   (t (let ((print-length 6) (print-level 3))
        (list path (format "%S" a) (format "%S" b))))))

(defun gmacs-test-procedural--extractor-shape (model)
  "Return `gmacs-test-model-shape' of MODEL without its :actions.
The actions bar is harvested from keymaps by gmacs-actions.el after the
extractor returns (API.org 5.7 step 5) and depends on how much of the
mode a fixture replay re-creates; gmacs-test-actions.el owns it.  What
an extractor decides is everything else."
  (let ((shape (gmacs-test-model-shape model))
        (out nil))
    (cl-loop for (key value) on shape by #'cddr
             unless (eq key :actions)
             do (push key out) (push value out))
    (nreverse out)))

(ert-deftest gmacs-test-procedural-matches-regression-goldens ()
  "Every golden whose extractor is registered matches the live model.
expected/NAME.json is a regression golden for the extractor its
buffer.extractor names; when that extractor exists, the live model's
`gmacs-test-model-shape' must equal the golden's, :actions aside (see
`gmacs-test-procedural--extractor-shape').  Goldens for an extractor not
yet registered are tuning targets and are not compared.  TESTING.org 8
rule 1 also requires the procedural extractor to have at least one
golden."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-extractor-get
                          'gmacs-json-encode 'gmacs-json-decode
                          'gmacs-procedural-extract)
  (let ((compared nil)
        (procedural 0)
        (mismatches nil))
    (dolist (name (gmacs-test-procedural--golden-names))
      (let* ((golden (gmacs-test-expected name))
             (extractor (plist-get (plist-get golden :buffer) :extractor))
             (symbol (and (stringp extractor) (intern extractor))))
        (when (eq symbol gmacs-test-procedural--extractor)
          (cl-incf procedural))
        (when (and symbol (gmacs-test-call 'gmacs-extractor-get symbol))
          (if (not (gmacs-test-fixture-exists-p name))
              (push (list name :no-fixture) mismatches)
            (let ((live (gmacs-test-with-fixture name
                          (gmacs-test-schema-model
                           (gmacs-test-json-encode
                            (gmacs-test-extract (current-buffer)))))))
              (push name compared)
              (let ((difference (gmacs-test-procedural--shape-difference
                                 (gmacs-test-procedural--extractor-shape live)
                                 (gmacs-test-procedural--extractor-shape
                                  golden))))
                (when difference
                  (push (cons name difference) mismatches))))))))
    (ert-info ((format "compared %S" (nreverse compared)))
      (ert-info ((format "procedural goldens: %d" procedural))
        (should (> procedural 0)))
      (should-not (nreverse mismatches)))))

;;;; Regression: a span's :link is a target, never a tooltip
;;
;; The agent-shell-convo golden once pinned "mouse-2, RET: Push this
;; button", a button's `help-echo', as the link of the span "sponsoring".
;; Clicking it sent that sentence to `gmacs-follow-link', which can only
;; refuse it.  API.org 10.x: a span's :link is "the target string".

(defun gmacs-test-procedural--span-links (value)
  "Return (TEXT . LINK) for every span in VALUE, a model or a part of one.
LINK is the span's :link as decoded: a string or :null."
  (let ((found nil) (stack (list value)))
    (while stack
      (let ((item (pop stack)))
        (cond
         ((vectorp item)
          (dotimes (i (length item)) (push (aref item i) stack)))
         ((and (consp item) (keywordp (car item)))
          (when (equal "span" (plist-get item :type))
            (push (cons (plist-get item :text) (plist-get item :link)) found))
          (cl-loop for (_key child) on item by #'cddr
                   when (or (vectorp child) (consp child))
                   do (push child stack))))))
    found))

(ert-deftest gmacs-test-procedural-span-link-is-never-a-help-echo ()
  "A button with no target is not a link; its tooltip is not a target.
`gmacs-spans-in-region' gives :link :null to a button that has only a
`help-echo' and an action, and the button's `url' to one that has it."
  (gmacs-test-require-api 'gmacs-spans-in-region)
  (with-temp-buffer
    (insert "push me, then visit the site")
    (make-text-button 1 8 'action #'ignore
                      'help-echo "mouse-2, RET: Push this button")
    (make-text-button 25 29 'action #'ignore
                      'url "https://example.invalid/site"
                      'help-echo "mouse-2, RET: Push this button")
    (let* ((spans (append (gmacs-test-call 'gmacs-spans-in-region
                                           (point-min) (point-max) "r")
                          nil))
           (links (mapcar (lambda (span) (cons (plist-get span :text)
                                               (plist-get span :link)))
                          spans)))
      (should (equal "push me, then visit the site"
                     (mapconcat #'car links "")))
      (should (eq :null (cdr (assoc "push me" links))))
      (should (equal "https://example.invalid/site"
                     (cdr (assoc "site" links))))
      (dolist (link links)
        (should-not (and (stringp (cdr link))
                         (string-search "Push this button" (cdr link))))))))

(ert-deftest gmacs-test-procedural-no-golden-pins-a-tooltip-as-a-link ()
  "No golden, and no live model of a fixture, links a span to a tooltip.
The \"sponsoring\" button of agent-shell-convo has an `ignore' action, no
`url' and a `help-echo'; it is in the model as text and is not a link.
Every string :link in a golden is also absent from the `help-echo'
values of its fixture, so regenerating a golden cannot pin this again
unseen."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-json-encode)
  (let ((checked 0))
    (dolist (name (gmacs-test-procedural--golden-names))
      (when (gmacs-test-fixture-exists-p name)
        (let* ((text (plist-get (gmacs-test-read-fixture name) :text))
               (echoes nil)
               (pos 0))
          (while (and pos (< pos (length text)))
            (let ((echo (get-text-property pos 'help-echo text)))
              (when (stringp echo) (cl-pushnew echo echoes :test #'equal)))
            (setq pos (next-single-property-change pos 'help-echo text)))
          (let ((live (gmacs-test-with-fixture name
                        (gmacs-test-schema-model
                         (gmacs-test-json-encode
                          (gmacs-test-extract (current-buffer)))))))
            (dolist (model (list (gmacs-test-expected name) live))
              (dolist (link (gmacs-test-procedural--span-links model))
                (cl-incf checked)
                (when (stringp (cdr link))
                  (ert-info ((format "%s: span %S" name (car link)))
                    (should-not (member (cdr link) echoes))
                    (should-not (string-match-p "\\`mouse-[0-9]"
                                                (cdr link)))))))
            (when (equal name "agent-shell-convo")
              ;; Precondition: the fixture still has the tooltip.
              (should (member "mouse-2, RET: Push this button" echoes))
              (dolist (model (list (gmacs-test-expected name) live))
                (let ((span (assoc "sponsoring"
                                   (gmacs-test-procedural--span-links
                                    model))))
                  ;; The text is kept; only the false link is gone.
                  (should span)
                  (should (eq :null (cdr span))))))))))
    ;; The walk did find spans to look at.
    (should (> checked 0))))

(provide 'gmacs-test-procedural)

;;; gmacs-test-procedural.el ends here
