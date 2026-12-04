;;; gmacs-test-vcs.el --- Tests for gmacs-vcs: magit, diffs, git charts  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 7, row feat/vcs: section harvest from magit-status,
;; `git log' chart data from a temporary repository, and table-to-chart
;; column typing.  API.org section 10.10 is the contract, including its
;; gate: DESIGN.org section 12 (charts) is pending approval, so the chart
;; functions must exist and honour the contract while no chart node is
;; ever emitted into a default view model.
;;
;; Every git repository used here is created by the test in a temporary
;; directory with deterministic commits (fixed author and committer
;; dates, identity "Gmacs Test <test@example.invalid>", global and system
;; git configuration disabled, GIT_CEILING_DIRECTORIES set), and removed
;; afterwards together with every buffer and process opened inside it.
;; git is never run anywhere else.
;;
;; magit is a soft dependency (API.org section 1).  When magit is
;; installed the live tests drive a real `magit-status' buffer; when it is
;; not, the same tests assert that nothing signals.
;;
;; The fixture tests use test/fixtures/magit-status.eld and
;; test/fixtures/diff-patch.eld.  Their expectations are derived from the
;; fixture text by small independent oracles (magit's own heading
;; vocabulary; a unified-diff line counter), so they stay correct when a
;; fixture is recaptured.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

(defvar magit-display-buffer-function)
(defvar magit-display-buffer-noselect)
(defvar magit-section-initial-visibility-alist)

;;;; Temporary git repositories

(defun gmacs-test-vcs--git-environment (root)
  "Return the environment entries that isolate git under ROOT.
System and global configuration are disabled, so the user's hooks,
signing and templates never run; discovery cannot climb above ROOT; the
identity is the fixed test identity."
  (list "GIT_CONFIG_NOSYSTEM=1"
        "GIT_CONFIG_GLOBAL=/dev/null"
        (concat "GIT_CEILING_DIRECTORIES=" (directory-file-name root))
        "GIT_AUTHOR_NAME=Gmacs Test"
        "GIT_AUTHOR_EMAIL=test@example.invalid"
        "GIT_COMMITTER_NAME=Gmacs Test"
        "GIT_COMMITTER_EMAIL=test@example.invalid"
        "GIT_TERMINAL_PROMPT=0"
        "GIT_OPTIONAL_LOCKS=0"))

(defun gmacs-test-vcs--git (dir &rest args)
  "Run git with ARGS in DIR and return its output; signal on failure."
  (let ((default-directory (file-name-as-directory dir)))
    (with-temp-buffer
      (let ((status (apply #'process-file "git" nil t nil args)))
        (unless (eql status 0)
          (error "Test setup: git %S exited %S: %s" args status
                 (buffer-string)))
        (buffer-string)))))

(defun gmacs-test-vcs--under-p (file root)
  "Return non-nil when FILE names ROOT or something inside it."
  (and (stringp file)
       (string-prefix-p root (file-name-as-directory
                              (file-truename (expand-file-name file))))))

(defun gmacs-test-vcs--kill-buffer (buffer)
  "Kill BUFFER without queries and without saving."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (set-buffer-modified-p nil))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun gmacs-test-vcs--cleanup (root old-buffers old-processes)
  "Remove every trace of a temporary repository under ROOT.
Buffers not in OLD-BUFFERS whose directory or file lies under ROOT are
killed, processes not in OLD-PROCESSES that belong to them or are named
after git or magit are deleted, and ROOT is removed recursively."
  (let ((doomed nil))
    (dolist (buffer (buffer-list))
      (unless (memq buffer old-buffers)
        (with-current-buffer buffer
          (when (or (gmacs-test-vcs--under-p default-directory root)
                    (gmacs-test-vcs--under-p buffer-file-name root))
            (push buffer doomed)))))
    (dolist (process (process-list))
      (unless (memq process old-processes)
        (when (or (memq (process-buffer process) doomed)
                  (string-match-p "git\\|magit" (process-name process)))
          (ignore-errors (delete-process process)))))
    (mapc #'gmacs-test-vcs--kill-buffer doomed))
  (when (file-directory-p root)
    (delete-directory root t)))

(defun gmacs-test-vcs--call-with-temp-root (fn)
  "Call FN with a fresh temporary directory ROOT and git isolated to it.
ROOT is a truename with a trailing slash.  Everything created under it,
including buffers and processes, is removed afterwards."
  (let* ((root (file-name-as-directory
                (file-truename (make-temp-file "gmacs-test-vcs-" t))))
         (process-environment (append (gmacs-test-vcs--git-environment root)
                                      process-environment))
         (old-buffers (buffer-list))
         (old-processes (process-list)))
    (unwind-protect
        (funcall fn root)
      (gmacs-test-vcs--cleanup root old-buffers old-processes))))

(defmacro gmacs-test-vcs-with-repo (var &rest body)
  "Run BODY with VAR bound to a fresh, empty git work tree.
The repository lives in a temporary directory, on branch main, with git
isolated from the user's configuration; it and everything opened in it
are removed afterwards."
  (declare (indent 1) (debug (symbolp body)))
  `(gmacs-test-vcs--call-with-temp-root
    (lambda (root)
      (let ((,var (file-name-as-directory (expand-file-name "repo" root))))
        (make-directory ,var)
        (gmacs-test-vcs--git ,var "init" "-q" "-b" "main")
        ,@body))))

(defun gmacs-test-vcs--date (days-ago)
  "Return the local calendar date DAYS-AGO days before today, as YYYY-MM-DD.
Calendar arithmetic at local noon, not 86400-second steps, so a
daylight-saving change can neither skip nor repeat a date."
  (let ((now (decode-time)))
    (format-time-string
     "%F" (encode-time (list 0 0 12 (- (decoded-time-day now) days-ago)
                             (decoded-time-month now) (decoded-time-year now)
                             nil -1 nil)))))

(defun gmacs-test-vcs--lines (prefix n &optional changed)
  "Return N lines PREFIX1 .. PREFIXN, each newline-terminated.
Line numbers in CHANGED are upcased, which turns them into edits."
  (mapconcat (lambda (i)
               (let ((line (format "%s%d" prefix i)))
                 (concat (if (memq i changed) (upcase line) line) "\n")))
             (number-sequence 1 n) ""))

(defun gmacs-test-vcs--write (repo files)
  "Write FILES into REPO; FILES is an alist of (PATH . CONTENT)."
  (dolist (file files)
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region (cdr file) nil (expand-file-name (car file) repo)
                    nil 'silent))))

(defun gmacs-test-vcs--commit (repo days-ago message files)
  "Write FILES in REPO and commit them as MESSAGE, dated DAYS-AGO days back.
Author and committer date are both noon UTC on that local calendar day,
so `git log --date=short' prints exactly `gmacs-test-vcs--date'."
  (gmacs-test-vcs--write repo files)
  (gmacs-test-vcs--git repo "add" "-A")
  (let* ((stamp (concat (gmacs-test-vcs--date days-ago) "T12:00:00+0000"))
         (process-environment
          (append (list (concat "GIT_AUTHOR_DATE=" stamp)
                        (concat "GIT_COMMITTER_DATE=" stamp))
                  process-environment)))
    (gmacs-test-vcs--git repo "commit" "-q" "--no-verify" "-m" message)))

(defun gmacs-test-vcs--build-history (repo)
  "Give REPO a fixed six-commit history and return what it should chart.
The return value is a plist:
  :activity   alist of (DATE . COMMITS) for every commit day in the last
              90 days
  :recent     the same restricted to the last 5 days
  :old-date   the date of the one commit that is 200 days old
  :churn      alist of (PATH . ADDED+REMOVED) over the whole history"
  (gmacs-test-vcs--commit repo 200 "Add old"
                          `(("old.txt" . ,(gmacs-test-vcs--lines "o" 20))))
  (gmacs-test-vcs--commit repo 10 "Add a and b"
                          `(("a.txt" . ,(gmacs-test-vcs--lines "a" 10))
                            ("b.txt" . ,(gmacs-test-vcs--lines "b" 3))))
  (gmacs-test-vcs--commit repo 10 "Edit a"
                          `(("a.txt" . ,(gmacs-test-vcs--lines "a" 10 '(2 5)))))
  (gmacs-test-vcs--commit repo 3 "Add c"
                          `(("c.txt" . ,(gmacs-test-vcs--lines "c" 5))))
  (gmacs-test-vcs--commit repo 1 "Grow b"
                          `(("b.txt" . ,(gmacs-test-vcs--lines "b" 7))))
  (gmacs-test-vcs--commit repo 1 "Edit c"
                          `(("c.txt" . ,(gmacs-test-vcs--lines "c" 5 '(1 3 5)))))
  (list :activity `((,(gmacs-test-vcs--date 10) . 2)
                    (,(gmacs-test-vcs--date 3) . 1)
                    (,(gmacs-test-vcs--date 1) . 2))
        :recent `((,(gmacs-test-vcs--date 3) . 1)
                  (,(gmacs-test-vcs--date 1) . 2))
        :old-date (gmacs-test-vcs--date 200)
        ;; old: +20.  a: +10, then +2 -2.  b: +3, then +4.  c: +5, then +3 -3.
        :churn '(("old.txt" . 20) ("a.txt" . 14) ("c.txt" . 11) ("b.txt" . 7))))

(defun gmacs-test-vcs--make-status-state (repo)
  "Leave REPO with one untracked, one unstaged and one staged change.
Returns the three file names as (:untracked F :unstaged F :staged F)."
  (gmacs-test-vcs--write repo
                         `(("untracked.txt" . "nobody added me\n")
                           ("a.txt" . ,(gmacs-test-vcs--lines "a" 10 '(2 5 9)))
                           ("staged.txt" . "staged content\n")))
  (gmacs-test-vcs--git repo "add" "staged.txt")
  (list :untracked "untracked.txt" :unstaged "a.txt" :staged "staged.txt"))

;;;; magit

(defun gmacs-test-vcs--magit-available-p ()
  "Return non-nil when magit is loaded or can be loaded."
  (or (featurep 'magit) (require 'magit nil t)))

(defun gmacs-test-vcs--require-magit ()
  "Fail the running test unless magit is loaded or can be loaded.
TESTING.org 7 requires section harvest from a real `magit-status' and
forbids skips, so on a machine without magit the live tests fail; they
do not pass having asserted nothing about magit."
  (unless (gmacs-test-vcs--magit-available-p)
    (ert-fail (list "magit is not installed, and section harvest from a \
live magit-status cannot be checked without it"))))

(defun gmacs-test-vcs--magit-status-buffer (repo)
  "Return a live, refreshed `magit-status' buffer for REPO.
It is never displayed: the display function hands back the selected
window unchanged and the window configuration is restored.  Untracked
files and stashes start expanded, since magit does not insert the body of
a section it starts out hiding and the tests look for those file names."
  (let ((default-directory repo)
        (magit-section-initial-visibility-alist
         '((untracked . show) (stashes . show)))
        (magit-display-buffer-noselect t)
        (magit-display-buffer-function (lambda (_buffer) (selected-window))))
    (save-window-excursion
      (funcall 'magit-status-setup-buffer repo))))

(defconst gmacs-test-vcs--magit-headings
  '("Untracked files" "Unstaged changes" "Staged changes" "Stashes"
    "Unpushed to" "Unpulled from" "Unmerged into" "Recent commits")
  "The top-level section headings magit-status inserts, as phrases.
Used as an independent oracle: a line of a magit-status buffer that
starts with one of these is a top-level section heading.")

(defun gmacs-test-vcs--heading-keyword (string)
  "Return the magit heading phrase STRING starts with, or nil."
  (seq-find (lambda (phrase) (string-prefix-p phrase string))
            gmacs-test-vcs--magit-headings))

(defun gmacs-test-vcs--buffer-headings ()
  "Return (PHRASE POS BODY-LINE) for each magit heading line in the buffer.
POS is the start of the heading line and BODY-LINE the text of the line
after it, or nil when that line is empty or is itself a heading (magit
inserts nothing under a section it starts out hiding)."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((bol (line-beginning-position))
               (line (buffer-substring-no-properties bol (line-end-position)))
               (phrase (gmacs-test-vcs--heading-keyword line)))
          (when phrase
            (let ((body (save-excursion
                          (forward-line 1)
                          (string-trim
                           (buffer-substring-no-properties
                            (line-beginning-position) (line-end-position))))))
              (push (list phrase bol
                          (and (not (string-empty-p body))
                               (not (gmacs-test-vcs--heading-keyword body))
                               body))
                    found))))
        (forward-line 1)))
    (nreverse found)))

;;;; Models

(defun gmacs-test-vcs--whole-region ()
  "Return the region plist covering the whole current buffer."
  (list :start (point-min) :end (point-max) :bufferEnd (point-max)))

(defun gmacs-test-vcs--extract ()
  "Extract the whole current buffer through `gmacs-extract'."
  (gmacs-test-extract (current-buffer) (gmacs-test-vcs--whole-region)))

(defun gmacs-test-vcs--nodes (root &optional type)
  "Return every node under ROOT, in document order, optionally of TYPE.
Walks with the package's `gmacs-node-walk' (API.org 4.4)."
  (let ((acc nil))
    (gmacs-test-call 'gmacs-node-walk root
                     (lambda (node _depth)
                       (when (or (null type)
                                 (equal (plist-get node :type) type))
                         (push node acc))))
    (nreverse acc)))

(defun gmacs-test-vcs--charts (model)
  "Return every chart node in MODEL's view."
  (gmacs-test-vcs--nodes (gmacs-test-call 'gmacs-model-view model) "chart"))

(defun gmacs-test-vcs--sections (model)
  "Return every section node in MODEL's view, in document order."
  (gmacs-test-vcs--nodes (gmacs-test-call 'gmacs-model-view model)
                         "section"))

(defun gmacs-test-vcs--normal (string)
  "Return STRING through the package's `gmacs-text-normalize'."
  (gmacs-test-text-normalize string))

(defun gmacs-test-vcs--merge-ranges (ranges start end)
  "Return RANGES clamped to START..END, sorted and merged, as conses."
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

(defun gmacs-test-vcs--content-loss (model)
  "Return nil when MODEL accounts for all text of its region, else a report.
API.org 4.8 / invariant I2, in the current buffer: the normalised model
text must equal the normalised region text minus the opaque ranges."
  (let* ((region (gmacs-test-model-region model))
         (start (plist-get region :start))
         (end (plist-get region :end))
         (pos start)
         (pieces nil))
    (dolist (range (gmacs-test-vcs--merge-ranges
                    (gmacs-test-model-opaque-ranges model) start end))
      (push (buffer-substring-no-properties pos (car range)) pieces)
      (setq pos (cdr range)))
    (push (buffer-substring-no-properties pos end) pieces)
    (let ((model-text (gmacs-test-vcs--normal (gmacs-test-model-text model)))
          (buffer-text (gmacs-test-vcs--normal
                        (mapconcat #'identity (nreverse pieces) "\n"))))
      (unless (equal model-text buffer-text)
        (let ((i (compare-strings model-text nil nil buffer-text nil nil)))
          (setq i (if (eq i t) 0 (1- (abs i))))
          (list :category (gmacs-test-model-category model)
                :index i
                :model (substring model-text (max 0 (- i 40))
                                  (min (length model-text) (+ i 60)))
                :buffer (substring buffer-text (max 0 (- i 40))
                                   (min (length buffer-text) (+ i 60)))))))))

;;;; Diffs

(defconst gmacs-test-vcs--diff-lines
  '("diff --git a/src/a.el b/src/a.el"          ; 0
    "index 1111111..2222222 100644"             ; 1
    "--- a/src/a.el"                            ; 2
    "+++ b/src/a.el"                            ; 3
    "@@ -1,4 +1,5 @@ (defun foo ()"             ; 4
    " line1"                                    ; 5
    "-line2"                                    ; 6
    "+line2 changed"                            ; 7
    "+line2b"                                   ; 8
    " line3"                                    ; 9
    " line4"                                    ; 10
    "@@ -10,3 +11,2 @@"                         ; 11
    " ctx"                                      ; 12
    "-gone"                                     ; 13
    " ctx2"                                     ; 14
    "diff --git a/new.txt b/new.txt"            ; 15
    "new file mode 100644"                      ; 16
    "index 0000000..3333333"                    ; 17
    "--- /dev/null"                             ; 18
    "+++ b/new.txt"                             ; 19
    "@@ -0,0 +1,2 @@"                           ; 20
    "+hello"                                    ; 21
    "+world"                                    ; 22
    "diff --git a/old.txt b/old.txt"            ; 23
    "deleted file mode 100644"                  ; 24
    "index 4444444..0000000"                    ; 25
    "--- a/old.txt"                             ; 26
    "+++ /dev/null"                             ; 27
    "@@ -1 +0,0 @@"                             ; 28
    "-bye"                                      ; 29
    "diff --git a/x.txt b/y.txt"                ; 30
    "similarity index 80%"                      ; 31
    "rename from x.txt"                         ; 32
    "rename to y.txt"                           ; 33
    "index 5555555..6666666 100644"             ; 34
    "--- a/x.txt"                               ; 35
    "+++ b/y.txt"                               ; 36
    "@@ -1,2 +1,2 @@"                           ; 37
    " same"                                     ; 38
    "-old"                                      ; 39
    "+new"                                      ; 40
    "diff --git a/m.txt b/n.txt"                ; 41
    "similarity index 100%"                     ; 42
    "rename from m.txt"                         ; 43
    "rename to n.txt")                          ; 44
  "A hand-written git diff: modified, added, deleted, renamed, pure rename.")

(defconst gmacs-test-vcs--diff-expected
  '((:path "src/a.el" :old-path nil :status "modified" :line 0
     :hunks ((:line 4 :header "@@ -1,4 +1,5 @@" :counts (1 4 1 5)
              :lines ((5 "context" 1 1 "line1")
                      (6 "removed" 2 nil "line2")
                      (7 "added" nil 2 "line2 changed")
                      (8 "added" nil 3 "line2b")
                      (9 "context" 3 4 "line3")
                      (10 "context" 4 5 "line4")))
             (:line 11 :header "@@ -10,3 +11,2 @@" :counts (10 3 11 2)
              :lines ((12 "context" 10 11 "ctx")
                      (13 "removed" 11 nil "gone")
                      (14 "context" 12 12 "ctx2")))))
    (:path "new.txt" :old-path nil :status "added" :line 15
     :hunks ((:line 20 :header "@@ -0,0 +1,2 @@" :counts (0 0 1 2)
              :lines ((21 "added" nil 1 "hello")
                      (22 "added" nil 2 "world")))))
    (:path "old.txt" :old-path nil :status "removed" :line 23
     :hunks ((:line 28 :header "@@ -1 +0,0 @@" :counts (1 1 0 0)
              :lines ((29 "removed" 1 nil "bye")))))
    (:path "y.txt" :old-path "x.txt" :status "renamed" :line 30
     :hunks ((:line 37 :header "@@ -1,2 +1,2 @@" :counts (1 2 1 2)
              :lines ((38 "context" 1 1 "same")
                      (39 "removed" 2 nil "old")
                      (40 "added" nil 2 "new")))))
    (:path "n.txt" :old-path "m.txt" :status "renamed" :line 41 :hunks ()))
  "What `gmacs-test-vcs--diff-lines' must parse to.
Each line entry is (LINE-INDEX KIND OLD-LINE NEW-LINE TEXT); a nil line
number is JSON null.  :counts is (OLD-START OLD-COUNT NEW-START
NEW-COUNT); \"@@ -1 +0,0 @@\" exercises the omitted count, which means 1.")

(defun gmacs-test-vcs--join (lines)
  "Return LINES joined into a newline-terminated diff text."
  (concat (mapconcat #'identity lines "\n") "\n"))

(defun gmacs-test-vcs--offset (lines index)
  "Return the character offset of line INDEX in the join of LINES."
  (let ((offset 0))
    (dotimes (i index)
      (setq offset (+ offset 1 (length (nth i lines)))))
    offset))

(defun gmacs-test-vcs--null (value)
  "Return nil for VALUE `:null', else VALUE."
  (if (eq value :null) nil value))

(defun gmacs-test-vcs--marker (kind)
  "Return the unified-diff marker string for diff-line KIND."
  (pcase kind ("added" "+") ("removed" "-") (_ " ")))

(defun gmacs-test-vcs--line-text-ok-p (text kind content)
  "Return non-nil when diff-line TEXT carries CONTENT for KIND.
API.org leaves open whether :text keeps the +/-/space marker, so both
the bare content and marker-plus-content are accepted; anything else,
such as a dropped character or a neighbour's text, is not."
  (or (equal text content)
      (equal text (concat (gmacs-test-vcs--marker kind) content))))

(defun gmacs-test-vcs--diff-node (text start)
  "Parse TEXT at START under parent \"r\" with `gmacs-vcs-parse-diff'."
  (gmacs-test-call 'gmacs-vcs-parse-diff text start "r"))

(defun gmacs-test-vcs--files (diff)
  "Return the diff-files of DIFF as a list."
  (append (plist-get diff :files) nil))

(defun gmacs-test-vcs--hunks (file)
  "Return the hunks of diff-file FILE as a list."
  (append (plist-get file :hunks) nil))

(defun gmacs-test-vcs--hunk-lines (hunk)
  "Return the diff-lines of HUNK as a list."
  (append (plist-get hunk :lines) nil))

(defun gmacs-test-vcs--view-files (view)
  "Return the diff-files of every diff node under VIEW, merged by file.
An extractor may split one patch into several diff nodes, for instance
one per hunk so that the file and hunk header lines can travel as line
nodes between them and invariant I2 still holds (API.org 4.8 gives
diff-file and diff-hunk headers no text).  Adjacent diff-files with the
same :path are therefore merged, their hunks concatenated in order, so
the result describes the patch whatever the node layout."
  (let ((merged nil))
    (dolist (diff (gmacs-test-vcs--nodes view "diff"))
      (dolist (file (gmacs-test-vcs--files diff))
        (if (and merged (equal (plist-get (car merged) :path)
                               (plist-get file :path)))
            (setcar merged
                    (plist-put (copy-sequence (car merged)) :hunks
                               (vconcat (plist-get (car merged) :hunks)
                                        (plist-get file :hunks))))
          (push file merged))))
    (nreverse merged)))

(defun gmacs-test-vcs--line-summary (line)
  "Return (KIND OLD NEW) of diff-line LINE with :null as nil."
  (list (plist-get line :kind)
        (gmacs-test-vcs--null (plist-get line :oldLine))
        (gmacs-test-vcs--null (plist-get line :newLine))))

(defun gmacs-test-vcs--oracle-hunks (text)
  "Parse the hunks of unified diff TEXT independently of the package.
Returns a list of (:counts (OS OC NS NC) :lines ((KIND OLD NEW CONTENT)
...)), consuming exactly the line counts each @@ header announces, so a
body line that looks like a file header is still a body line."
  (let ((lines (split-string text "\n"))
        (hunks nil))
    (while lines
      (let ((line (pop lines)))
        (when (string-match (concat "\\`@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)?"
                                    " \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@")
                            line)
          (let* ((os (string-to-number (match-string 1 line)))
                 (oc (if (match-string 2 line)
                         (string-to-number (match-string 2 line)) 1))
                 (ns (string-to-number (match-string 3 line)))
                 (nc (if (match-string 4 line)
                         (string-to-number (match-string 4 line)) 1))
                 (old os) (new ns) (old-left oc) (new-left nc) (body nil))
            (while (and lines (or (> old-left 0) (> new-left 0)))
              (let* ((l (pop lines))
                     (c (if (string-empty-p l) ?\s (aref l 0)))
                     (content (if (string-empty-p l) "" (substring l 1))))
                (pcase c
                  (?+ (push (list "added" nil new content) body)
                      (cl-incf new) (cl-decf new-left))
                  (?- (push (list "removed" old nil content) body)
                      (cl-incf old) (cl-decf old-left))
                  (?\\ nil)
                  (_ (push (list "context" old new content) body)
                     (cl-incf old) (cl-incf new)
                     (cl-decf old-left) (cl-decf new-left)))))
            (push (list :counts (list os oc ns nc) :lines (nreverse body))
                  hunks)))))
    (nreverse hunks)))

(defun gmacs-test-vcs--oracle-file-count (text)
  "Return how many files unified diff TEXT touches, counted independently."
  (let ((git (seq-count (lambda (l) (string-prefix-p "diff --git " l))
                        (split-string text "\n"))))
    (if (> git 0)
        git
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (let ((n 0))
          (while (re-search-forward "^--- .*\n\\+\\+\\+ " nil t)
            (cl-incf n))
          n)))))

;;;; Charts

(defun gmacs-test-vcs--series (chart)
  "Return the series of CHART as a list."
  (append (plist-get chart :series) nil))

(defun gmacs-test-vcs--point-key (point)
  "Return the category POINT plots at: its :x, or its :label.
API.org 4.2 gives a point both an :x and a :label; a categorical chart may
carry the category in either, so a string :x wins, then a non-empty
string :label, then whatever :x is."
  (let ((x (plist-get point :x))
        (label (plist-get point :label)))
    (cond ((stringp x) x)
          ((and (stringp label) (not (string-empty-p label))) label)
          (t x))))

(defun gmacs-test-vcs--points (series)
  "Return SERIES' points as a list of (KEY . Y).
KEY is `gmacs-test-vcs--point-key' of the point."
  (mapcar (lambda (p) (cons (gmacs-test-vcs--point-key p) (plist-get p :y)))
          (append (plist-get series :points) nil)))

(defun gmacs-test-vcs--dated-points (series)
  "Return SERIES' points as a list of (DAY . Y), DAY a YYYY-MM-DD or nil.
The day is read from :x (a date string or Unix seconds), else :label."
  (mapcar (lambda (p)
            (cons (or (gmacs-test-vcs--day (plist-get p :x))
                      (gmacs-test-vcs--day (plist-get p :label)))
                  (plist-get p :y)))
          (append (plist-get series :points) nil)))

(defun gmacs-test-vcs--day (x)
  "Return chart point X as a YYYY-MM-DD string, or nil if it is not a date.
A string is taken from its first ten characters.  A number is Unix
seconds at some midnight; noon of the same day is formatted in UTC, so
local and UTC midnights both map to their own calendar day."
  (cond ((and (stringp x)
              (string-match "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" x))
         (match-string 0 x))
        ((numberp x) (format-time-string "%F" (+ x 43200) t))
        (t nil)))

(defun gmacs-test-vcs--day-number (day)
  "Return the day number of the YYYY-MM-DD string DAY."
  (let ((parts (mapcar #'string-to-number (split-string day "-"))))
    (/ (truncate (float-time
                  (encode-time (list 0 0 12 (nth 2 parts) (nth 1 parts)
                                     (nth 0 parts) nil nil t))))
       86400)))

(defun gmacs-test-vcs--check-chart-shape (chart kind labels)
  "Assert CHART is a chart node of KIND with exactly one series.
LABELS is the series label, or a list of acceptable labels (a table's
numeric column may lend the series its :label or its :key)."
  (should (equal "chart" (plist-get chart :type)))
  (should (stringp (plist-get chart :id)))
  (ert-info ((format "chart id %S follows the API.org 4.5 recipe chart-KIND"
                     (plist-get chart :id)))
    (should (string-match-p (concat "\\(?:\\`\\|/\\)"
                                    (regexp-quote (concat "chart-" kind)) "\\'")
                            (plist-get chart :id))))
  (should (integerp (plist-get chart :pos)))
  (should (equal kind (plist-get chart :kind)))
  (should (vectorp (plist-get chart :series)))
  (should (= 1 (length (plist-get chart :series))))
  (let ((series (car (gmacs-test-vcs--series chart))))
    (should (member (plist-get series :label)
                    (if (listp labels) labels (list labels))))
    (ert-info ("series id is the chart id plus its label (API.org 4.5)")
      (should (equal (gmacs-test-call 'gmacs-make-id (plist-get chart :id)
                                      (plist-get series :label))
                     (plist-get series :id))))
    (should (vectorp (plist-get series :points)))
    (should (seq-every-p (lambda (p) (numberp (plist-get p :y)))
                         (plist-get series :points)))))

(defun gmacs-test-vcs--check-activity (chart days expected old-date)
  "Assert commit-activity CHART over DAYS matches EXPECTED.
EXPECTED is an alist of (DATE . COUNT) of every day with commits; every
other point must be zero, and OLD-DATE must not be plotted at all."
  (gmacs-test-vcs--check-chart-shape chart "line" "Commits")
  (let* ((dated (gmacs-test-vcs--dated-points
                 (car (gmacs-test-vcs--series chart))))
         (numbers (mapcar (lambda (p) (and (car p)
                                           (gmacs-test-vcs--day-number
                                            (car p))))
                          dated)))
    (ert-info ((format "points: %S" dated))
      (should (seq-every-p #'car dated))
      (should (seq-every-p (lambda (p) (numberp (cdr p))) dated))
      (ert-info ("one point per day, ascending and contiguous")
        (should (memq (length dated) (list days (1+ days))))
        (cl-loop for (a b) on numbers while b
                 do (should (= 1 (- b a))))
        (should (equal (gmacs-test-vcs--date 0) (car (car (last dated))))))
      (dolist (day expected)
        (ert-info ((format "commits on %s" (car day)))
          (should (assoc (car day) dated))
          (should (= (cdr day) (cdr (assoc (car day) dated))))))
      (should (= (apply #'+ (mapcar #'cdr expected))
                 (apply #'+ (mapcar #'cdr dated))))
      (should-not (assoc old-date dated)))))

(defun gmacs-test-vcs--sorted-pairs (pairs)
  "Return PAIRS of (STRING . NUMBER) sorted by string, numbers as floats."
  (sort (mapcar (lambda (p) (cons (car p) (float (cdr p)))) pairs)
        (lambda (a b) (string< (car a) (car b)))))

(defun gmacs-test-vcs--table (columns rows)
  "Build a table node through the package constructors.
COLUMNS is a list of (KEY LABEL TYPE); ROWS a list of (CELLS VALUES)."
  (let ((i -1))
    (gmacs-test-call
     'gmacs-node-table
     :id "r/tbl" :pos 1 :sortable t
     :columns (vconcat
               (mapcar (lambda (c)
                         (gmacs-test-call 'gmacs-column :key (nth 0 c)
                                          :label (nth 1 c) :type (nth 2 c)))
                       columns))
     :rows (vconcat
            (mapcar (lambda (r)
                      (cl-incf i)
                      (gmacs-test-call 'gmacs-row
                                       :id (format "r/tbl/r%d" i)
                                       :pos (+ 10 (* 10 i))
                                       :cells (vconcat (car r))
                                       :values (vconcat (cadr r))))
                    rows)))))

(defconst gmacs-test-vcs--day-seconds
  '(("2026-11-01" . 1793491200) ("2026-11-02" . 1793577600)
    ("2026-11-03" . 1793664000))
  "Three dates and their Unix seconds at 00:00 UTC.")

;;;; Registration and probes

(ert-deftest gmacs-test-vcs-extractors-registered ()
  "Both vcs extractors are registered at the priorities API.org 5.4 fixes.
A wrong priority lets the diff extractor outrank code, or magit lose to
comint; a wrong category mislabels the GUI's extractor picker."
  (gmacs-test-require-api 'gmacs-extractor-get 'gmacs-vcs-parse-diff)
  (let ((diff (gmacs-test-call 'gmacs-extractor-get 'gmacs-extractor-diff))
        (magit (gmacs-test-call 'gmacs-extractor-get
                                'gmacs-extractor-magit-status)))
    (should diff)
    (should (= 20 (plist-get diff :priority)))
    (should (equal "diff" (plist-get diff :category)))
    (should (functionp (plist-get diff :probe)))
    (should (functionp (plist-get diff :extract)))
    (should magit)
    (should (= 100 (plist-get magit :priority)))
    (should (equal "outline" (plist-get magit :category)))
    (should (functionp (plist-get magit :probe)))
    (should (functionp (plist-get magit :extract)))
    (dolist (reg (list diff magit))
      (ert-info ((format "%S :label" (plist-get reg :name)))
        (should (stringp (plist-get reg :label)))
        (should-not (string-empty-p (plist-get reg :label)))))))

(ert-deftest gmacs-test-vcs-probe-magit-claims-only-magit-status ()
  "`gmacs-vcs-probe-magit' answers 0.95 in magit-status-mode, else nil.
Without magit installed the magit-status case is not reachable, and the
test fails after the refusals: it does not pass on the refusals alone."
  (gmacs-test-require-api 'gmacs-vcs-probe-magit)
  (with-temp-buffer
    (insert "Head:     main Add c\n\nUntracked files (1)\nfoo\n")
    (should-not (gmacs-test-call 'gmacs-vcs-probe-magit (current-buffer)))
    (setq major-mode 'diff-mode)
    (should-not (gmacs-test-call 'gmacs-vcs-probe-magit (current-buffer)))
    (gmacs-test-vcs--require-magit)
    (progn
      ;; Other magit buffers share `magit-mode' as parent; a probe that
      ;; tests for `magit-mode' instead of `magit-status-mode' claims them.
      (dolist (other '(magit-log-mode magit-diff-mode magit-revision-mode))
        (ert-info ((symbol-name other))
          (setq major-mode other)
          (should-not (gmacs-test-call 'gmacs-vcs-probe-magit
                                       (current-buffer)))))
      (setq major-mode 'magit-status-mode)
      (should (equal 0.95 (gmacs-test-call 'gmacs-vcs-probe-magit
                                           (current-buffer)))))))

(ert-deftest gmacs-test-vcs-probe-magit-soft-without-magit ()
  "With magit absent, the magit probe neither signals nor claims.
API.org 1 [BINDING CALL]: each probe begins with a feature guard such as
`(featurep \\='magit)'.  magit's absence is simulated by hiding every
magit feature; a probe that only checks `major-mode', or touches a magit
function unguarded, goes red here."
  (gmacs-test-require-api 'gmacs-vcs-probe-magit)
  (with-temp-buffer
    (setq major-mode 'magit-status-mode)
    (insert "Untracked files (1)\nfoo\n")
    (let ((result
           (with-suppressed-warnings ((lexical features))
             (dlet ((features (seq-remove (lambda (f)
                                            (string-prefix-p
                                             "magit" (symbol-name f)))
                                          features)))
               (should-not (featurep 'magit))
               (condition-case err
                   (gmacs-test-call 'gmacs-vcs-probe-magit (current-buffer))
                 (error (list :signalled err)))))))
      (should-not result))))

(ert-deftest gmacs-test-vcs-no-top-level-magit-require ()
  "gmacs-vcs.el never requires magit at load time.
API.org 1 and 11.3: magit is a soft dependency, so a top-level `require'
of any magit feature, even inside `eval-when-compile', breaks loading or
compiling Gmacs on a machine without magit."
  (gmacs-test-require-api 'gmacs-vcs-parse-diff)
  (let ((file (gmacs-test-package-file "gmacs-vcs.el"))
        (offenders nil))
    (should (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (dolist (f (if (memq (car-safe form)
                                   '(eval-when-compile eval-and-compile progn
                                                       with-no-warnings))
                             (cdr form)
                           (list form)))
                (when (and (memq (car-safe f) '(require load))
                           (let ((feature (cadr f)))
                             (and (eq (car-safe feature) 'quote)
                                  (string-prefix-p
                                   "magit" (format "%s" (cadr feature))))))
                  (push f offenders)))))
        (end-of-file nil)))
    (should-not offenders)))

(ert-deftest gmacs-test-vcs-probe-diff ()
  "`gmacs-vcs-probe-diff' claims diff-mode and raw diffs at 0.85, not prose.
API.org 10.10: 0.85 in `diff-mode' or when the region starts with a
diff header."
  (gmacs-test-require-api 'gmacs-vcs-probe-diff)
  (with-temp-buffer
    (insert "Dear diary,\nnothing changed today.\n")
    (goto-char (point-min))
    (should-not (gmacs-test-call 'gmacs-vcs-probe-diff (current-buffer)))
    (setq major-mode 'diff-mode)
    (should (equal 0.85 (gmacs-test-call 'gmacs-vcs-probe-diff
                                         (current-buffer)))))
  (with-temp-buffer
    (insert (gmacs-test-vcs--join gmacs-test-vcs--diff-lines))
    (goto-char (point-max))
    (should (eq major-mode 'fundamental-mode))
    (should (equal 0.85 (gmacs-test-call 'gmacs-vcs-probe-diff
                                         (current-buffer)))))
  (ert-info ("a diff quoted further down a prose buffer is not claimed")
    ;; The region of an undisplayed buffer starts at `point-min' (API.org
    ;; 5.6), so the region starts with prose, not a diff header.  A probe
    ;; that searches the whole buffer for \"diff --git\" claims it.
    (with-temp-buffer
      (insert "Meeting notes.\n\nWe looked at this patch:\n\n"
              (gmacs-test-vcs--join gmacs-test-vcs--diff-lines))
      (goto-char (point-min))
      (should-not (gmacs-test-call 'gmacs-vcs-probe-diff (current-buffer))))))

;;;; The diff parser

(ert-deftest gmacs-test-vcs-parse-diff-files ()
  "`gmacs-vcs-parse-diff' finds every file with its path, status and pos.
Covers modified, added (new file), removed (deleted file), renamed with
a hunk, and a pure rename with no hunk at all."
  (gmacs-test-require-api 'gmacs-vcs-parse-diff)
  (let* ((lines gmacs-test-vcs--diff-lines)
         (start 1000)
         (diff (gmacs-test-vcs--diff-node (gmacs-test-vcs--join lines) start))
         (files (gmacs-test-vcs--files diff)))
    (should (equal "diff" (plist-get diff :type)))
    (should (= start (plist-get diff :pos)))
    (should (vectorp (plist-get diff :files)))
    (should (equal (mapcar (lambda (e) (plist-get e :path))
                           gmacs-test-vcs--diff-expected)
                   (mapcar (lambda (f) (plist-get f :path)) files)))
    (cl-loop for file in files
             for expect in gmacs-test-vcs--diff-expected
             do (ert-info ((plist-get expect :path))
                  (should (equal (plist-get expect :status)
                                 (plist-get file :status)))
                  (when (plist-get expect :old-path)
                    (should (equal (plist-get expect :old-path)
                                   (plist-get file :oldPath))))
                  (when (equal (plist-get expect :status) "modified")
                    (should (eq :null (plist-get file :oldPath))))
                  (should (vectorp (plist-get file :hunks)))
                  (should (= (length (plist-get expect :hunks))
                             (length (plist-get file :hunks))))
                  (should (= (+ start (gmacs-test-vcs--offset
                                       lines (plist-get expect :line)))
                             (plist-get file :pos)))))))

(ert-deftest gmacs-test-vcs-parse-diff-hunks-and-lines ()
  "Every hunk's numbers and every line's kind, numbering, text and pos.
A wrong old/new counter, a mis-kinded line, an omitted count not read
as 1, or a position that is an offset rather than START plus the offset
each turn this red."
  (gmacs-test-require-api 'gmacs-vcs-parse-diff)
  (let* ((lines gmacs-test-vcs--diff-lines)
         (start 1000)
         (diff (gmacs-test-vcs--diff-node (gmacs-test-vcs--join lines) start)))
    (cl-loop
     for file in (gmacs-test-vcs--files diff)
     for fexpect in gmacs-test-vcs--diff-expected
     do (cl-loop
         for hunk in (gmacs-test-vcs--hunks file)
         for hexpect in (plist-get fexpect :hunks)
         do (ert-info ((format "%s %s" (plist-get fexpect :path)
                               (plist-get hexpect :header)))
              (should (string-prefix-p (plist-get hexpect :header)
                                       (plist-get hunk :header)))
              (should (equal (plist-get hexpect :counts)
                             (list (plist-get hunk :oldStart)
                                   (plist-get hunk :oldCount)
                                   (plist-get hunk :newStart)
                                   (plist-get hunk :newCount))))
              (should (= (+ start (gmacs-test-vcs--offset
                                   lines (plist-get hexpect :line)))
                         (plist-get hunk :pos)))
              (should (= (length (plist-get hexpect :lines))
                         (length (plist-get hunk :lines))))
              (cl-loop
               for line in (gmacs-test-vcs--hunk-lines hunk)
               for lexpect in (plist-get hexpect :lines)
               do (pcase-let ((`(,index ,kind ,old ,new ,content) lexpect))
                    (ert-info ((format "line %d %S" index content))
                      (should (equal (list kind old new)
                                     (gmacs-test-vcs--line-summary line)))
                      (should (gmacs-test-vcs--line-text-ok-p
                               (plist-get line :text) kind content))
                      (should (= (+ start (gmacs-test-vcs--offset lines index))
                                 (plist-get line :pos)))))))))))

(ert-deftest gmacs-test-vcs-parse-diff-ids-follow-recipe ()
  "Diff ids are paths built by the API.org 4.5 key recipe, and all unique.
diff -> \"diff\", diff-file -> its path, diff-hunk -> hOLD-NEW, diff-line
-> pK.  A counter-based id breaks patching by id on every re-render."
  (gmacs-test-require-api 'gmacs-vcs-parse-diff 'gmacs-make-id
                          'gmacs-pos-key)
  (let* ((diff (gmacs-test-vcs--diff-node
                (gmacs-test-vcs--join gmacs-test-vcs--diff-lines) 1000))
         (diff-id (gmacs-test-call 'gmacs-make-id "r" "diff"))
         (ids (list (plist-get diff :id))))
    (should (equal diff-id (plist-get diff :id)))
    (dolist (file (gmacs-test-vcs--files diff))
      (let ((file-id (gmacs-test-call 'gmacs-make-id diff-id
                                      (plist-get file :path))))
        (should (equal file-id (plist-get file :id)))
        (push (plist-get file :id) ids)
        (dolist (hunk (gmacs-test-vcs--hunks file))
          (let ((hunk-id (gmacs-test-call
                          'gmacs-make-id file-id
                          (format "h%d-%d" (plist-get hunk :oldStart)
                                  (plist-get hunk :newStart)))))
            (should (equal hunk-id (plist-get hunk :id)))
            (push (plist-get hunk :id) ids)
            (dolist (line (gmacs-test-vcs--hunk-lines hunk))
              (should (equal (gmacs-test-call
                              'gmacs-make-id hunk-id
                              (gmacs-test-call 'gmacs-pos-key
                                               (plist-get line :pos)))
                             (plist-get line :id)))
              (push (plist-get line :id) ids))))))
    (should (seq-every-p #'stringp ids))
    (should (= (length ids) (length (delete-dups (copy-sequence ids)))))))

(ert-deftest gmacs-test-vcs-parse-diff-header-lookalikes-in-hunks ()
  "A body line that looks like a file header stays a body line.
Removing the SQL comment \"-- old\" yields the diff line \"--- old\";
adding \"++ new\" yields \"+++ new\".  A parser that does not consume
hunk bodies by their @@ counts starts a phantom file there."
  (gmacs-test-require-api 'gmacs-vcs-parse-diff)
  (let* ((text (gmacs-test-vcs--join
                '("diff --git a/q.sql b/q.sql"
                  "index 1111111..2222222 100644"
                  "--- a/q.sql"
                  "+++ b/q.sql"
                  "@@ -1,3 +1,3 @@"
                  " select 1;"
                  "--- old comment"
                  "+++ new comment"
                  " select 2;"
                  "diff --git a/r.txt b/r.txt"
                  "index 3333333..4444444 100644"
                  "--- a/r.txt"
                  "+++ b/r.txt"
                  "@@ -1 +1 @@"
                  "-a"
                  "+b")))
         (diff (gmacs-test-vcs--diff-node text 1))
         (files (gmacs-test-vcs--files diff)))
    (should (equal '("q.sql" "r.txt")
                   (mapcar (lambda (f) (plist-get f :path)) files)))
    (let* ((hunks (gmacs-test-vcs--hunks (car files)))
           (body (gmacs-test-vcs--hunk-lines (car hunks))))
      (should (= 1 (length hunks)))
      (should (equal '(("context" 1 1) ("removed" 2 nil) ("added" nil 2)
                       ("context" 3 3))
                     (mapcar #'gmacs-test-vcs--line-summary body)))
      (should (gmacs-test-vcs--line-text-ok-p
               (plist-get (nth 1 body) :text) "removed" "-- old comment"))
      (should (gmacs-test-vcs--line-text-ok-p
               (plist-get (nth 2 body) :text) "added" "++ new comment")))
    (let ((hunk (car (gmacs-test-vcs--hunks (cadr files)))))
      (should (equal '(1 1 1 1)
                     (list (plist-get hunk :oldStart) (plist-get hunk :oldCount)
                           (plist-get hunk :newStart)
                           (plist-get hunk :newCount))))
      (should (equal '(("removed" 1 nil) ("added" nil 1))
                     (mapcar #'gmacs-test-vcs--line-summary
                             (gmacs-test-vcs--hunk-lines hunk)))))))

(ert-deftest gmacs-test-vcs-parse-diff-plain-unified ()
  "A unified diff without a \"diff --git\" line still yields its file.
API.org 10.10 lists \"---\"/\"+++\" headers on their own as understood."
  (gmacs-test-require-api 'gmacs-vcs-parse-diff)
  (let* ((diff (gmacs-test-vcs--diff-node
                (gmacs-test-vcs--join '("--- a/f.txt" "+++ b/f.txt"
                                        "@@ -1,2 +1,2 @@" "-a" "+b" " c"))
                1))
         (files (gmacs-test-vcs--files diff)))
    (should (= 1 (length files)))
    (should (equal "f.txt" (plist-get (car files) :path)))
    (should (equal "modified" (plist-get (car files) :status)))
    (should (equal '(("removed" 1 nil) ("added" nil 1) ("context" 2 2))
                   (mapcar #'gmacs-test-vcs--line-summary
                           (gmacs-test-vcs--hunk-lines
                            (car (gmacs-test-vcs--hunks (car files)))))))))

(ert-deftest gmacs-test-vcs-extract-diff-claims-raw-diff-buffer ()
  "A fundamental-mode buffer holding a diff extracts as a \"diff\" model.
Through the one entry point, `gmacs-extract': the diff extractor wins,
the confidence is the probe's 0.85, and the view holds the parsed diff
with every file of the source."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-vcs-extract-diff
                          'gmacs-model-extractor 'gmacs-model-view)
  (with-temp-buffer
    (insert (gmacs-test-vcs--join gmacs-test-vcs--diff-lines))
    (let* ((model (gmacs-test-vcs--extract))
           (view (gmacs-test-call 'gmacs-model-view model))
           (files (gmacs-test-vcs--view-files view)))
      (should (equal "diff" (gmacs-test-model-category model)))
      (should (equal "gmacs-extractor-diff"
                     (gmacs-test-call 'gmacs-model-extractor model)))
      (should (equal 0.85 (gmacs-test-model-confidence model)))
      (should (equal "r" (plist-get view :id)))
      (should (equal '("src/a.el" "new.txt" "old.txt" "y.txt" "n.txt")
                     (mapcar (lambda (f) (plist-get f :path)) files)))
      (should (equal '(2 1 1 1 0)
                     (mapcar (lambda (f) (length (plist-get f :hunks)))
                             files))))))

;;;; The diff-patch fixture

(ert-deftest gmacs-test-vcs-diff-fixture-structure ()
  "The diff-patch fixture parses into exactly the files, hunks and lines
an independent counter finds: same hunk numbers, same added/removed/
context kinds in the same order, same old and new line numbers."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view
                          'gmacs-node-walk 'gmacs-vcs-extract-diff)
  (gmacs-test-with-fixture "diff-patch"
    (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
           (oracle (gmacs-test-vcs--oracle-hunks text))
           (model (gmacs-test-vcs--extract))
           (files (gmacs-test-vcs--view-files
                   (gmacs-test-call 'gmacs-model-view model)))
           (hunks (apply #'append (mapcar #'gmacs-test-vcs--hunks files))))
      (should oracle)
      (should (equal "diff" (gmacs-test-model-category model)))
      (should files)
      (should (= (gmacs-test-vcs--oracle-file-count text) (length files)))
      (should (= (length oracle) (length hunks)))
      (cl-loop
       for hunk in hunks
       for expect in oracle
       for n from 1
       do (ert-info ((format "hunk %d %s" n (plist-get hunk :header)))
            (should (equal (plist-get expect :counts)
                           (list (plist-get hunk :oldStart)
                                 (plist-get hunk :oldCount)
                                 (plist-get hunk :newStart)
                                 (plist-get hunk :newCount))))
            (let ((got (gmacs-test-vcs--hunk-lines hunk))
                  (want (plist-get expect :lines)))
              (should (equal (mapcar #'butlast want)
                             (mapcar #'gmacs-test-vcs--line-summary got)))
              (cl-loop for line in got
                       for w in want
                       do (should (gmacs-test-vcs--line-text-ok-p
                                   (plist-get line :text) (car w)
                                   (nth 3 w))))))))))

(ert-deftest gmacs-test-vcs-diff-fixture-line-positions ()
  "Every diff line's :pos lies on the buffer line it was parsed from.
A gesture on a diff line (stage, revert, visit) moves point to :pos
before running the command, so a wrong :pos acts on the wrong line."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view
                          'gmacs-node-walk 'gmacs-vcs-extract-diff)
  (gmacs-test-with-fixture "diff-patch"
    (let* ((model (gmacs-test-vcs--extract))
           (checked 0))
      (dolist (file (gmacs-test-vcs--view-files
                     (gmacs-test-call 'gmacs-model-view model)))
        (dolist (hunk (gmacs-test-vcs--hunks file))
          (save-excursion
            (goto-char (plist-get hunk :pos))
            (should (looking-at-p "@@ ")))
          (dolist (line (gmacs-test-vcs--hunk-lines hunk))
            (let* ((pos (plist-get line :pos))
                   (source (save-excursion
                             (goto-char pos)
                             (buffer-substring-no-properties
                              (line-beginning-position)
                              (line-end-position)))))
              (ert-info ((format "pos %d: %S" pos source))
                (should (gmacs-test-vcs--line-text-ok-p
                         (plist-get line :text) (plist-get line :kind)
                         (if (string-empty-p source) ""
                           (substring source 1))))
                (cl-incf checked))))))
      (should (> checked 0)))))

(ert-deftest gmacs-test-vcs-diff-fixture-no-content-loss ()
  "Invariant I2 on the diff-patch fixture through the diff extractor.
Headers, hunk headers and every body line must all be accounted for in
the model text; a diff view that silently drops them fails."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-text
                          'gmacs-text-normalize 'gmacs-model-region
                          'gmacs-model-opaque-ranges 'gmacs-vcs-extract-diff)
  (gmacs-test-with-fixture "diff-patch"
    (let ((model (gmacs-test-vcs--extract)))
      (should (equal "diff" (gmacs-test-model-category model)))
      (should-not (gmacs-test-vcs--content-loss model)))))

;;;; The magit-status fixture

(ert-deftest gmacs-test-vcs-magit-fixture-sections ()
  "The magit-status fixture yields one section per magit heading.
The oracle is magit's own heading vocabulary read from the fixture text:
every heading appears as a section title starting with that phrase, in
buffer order, at the heading line's position, as siblings, and holding
the line that follows the heading."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view
                          'gmacs-model-extractor 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-node-parent
                          'gmacs-vcs-extract-magit)
  (gmacs-test-with-fixture "magit-status"
    (let ((headings (gmacs-test-vcs--buffer-headings)))
      (unless (>= (length headings) 2)
        (ert-fail (list "magit-status fixture shows fewer than two magit \
section headings; recapture it in a repo with changes" :found headings)))
      (let* ((model (gmacs-test-vcs--extract))
             (view (gmacs-test-call 'gmacs-model-view model))
             (sections (seq-filter
                        (lambda (s) (gmacs-test-vcs--heading-keyword
                                     (string-trim (plist-get s :title))))
                        (gmacs-test-vcs--sections model))))
        (should (equal "outline" (gmacs-test-model-category model)))
        (should (equal "gmacs-extractor-magit-status"
                       (gmacs-test-call 'gmacs-model-extractor model)))
        (should (equal 0.95 (gmacs-test-model-confidence model)))
        (should (equal (mapcar #'car headings)
                       (mapcar (lambda (s) (gmacs-test-vcs--heading-keyword
                                            (string-trim
                                             (plist-get s :title))))
                               sections)))
        (should (= 1 (length (delete-dups
                              (mapcar (lambda (s)
                                        (plist-get (gmacs-test-call
                                                    'gmacs-node-parent view
                                                    (plist-get s :id))
                                                   :id))
                                      sections)))))
        (cl-loop
         for section in sections
         for (phrase pos body) in headings
         do (ert-info ((format "section %S" phrase))
              (should (= pos (plist-get section :pos)))
              (when body
                (should (string-search
                         (gmacs-test-vcs--normal body)
                         (gmacs-test-vcs--normal
                          (gmacs-test-call 'gmacs-node-text section)))))))))))

(ert-deftest gmacs-test-vcs-magit-fixture-no-content-loss ()
  "Invariant I2 on the magit-status fixture through the magit extractor.
Harvesting sections must not drop the commit lines, file lines or diff
text magit shows under them."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-text
                          'gmacs-text-normalize 'gmacs-model-region
                          'gmacs-model-opaque-ranges 'gmacs-vcs-extract-magit)
  (gmacs-test-with-fixture "magit-status"
    (let ((model (gmacs-test-vcs--extract)))
      (should (equal "outline" (gmacs-test-model-category model)))
      (should-not (gmacs-test-vcs--content-loss model)))))

;;;; Live magit-status on a temporary repository

(ert-deftest gmacs-test-vcs-magit-live-sections ()
  "A real `magit-status' buffer yields its four sections with their files.
On a temporary repository with an untracked, an unstaged and a staged
change and some history: Untracked files, Unstaged changes, Staged
changes and Recent commits appear as section titles in that order, and
each section holds the file or commit that belongs to it.  The probe
declines a buffer that is not magit's without signalling.  Without magit
installed the test fails: section harvest from a real `magit-status' is
required (TESTING.org 7) and cannot be shown without it."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view
                          'gmacs-model-extractor 'gmacs-node-walk
                          'gmacs-node-text 'gmacs-vcs-probe-magit)
  (progn
    (with-temp-buffer
      (should-not (gmacs-test-call 'gmacs-vcs-probe-magit
                                   (current-buffer))))
    (gmacs-test-vcs--require-magit)
    (gmacs-test-vcs-with-repo repo
      (gmacs-test-vcs--build-history repo)
      (let* ((state (gmacs-test-vcs--make-status-state repo))
             (buffer (gmacs-test-vcs--magit-status-buffer repo)))
        (with-current-buffer buffer
          (let ((phrases (mapcar #'car (gmacs-test-vcs--buffer-headings)))
                (wanted '("Untracked files" "Unstaged changes"
                          "Staged changes" "Recent commits")))
            (unless (equal wanted (seq-intersection phrases wanted))
              (ert-fail (list "Test setup: magit-status did not show the \
four expected sections" :shown phrases)))
            (should (equal 0.95 (gmacs-test-call 'gmacs-vcs-probe-magit
                                                 buffer)))
            (let* ((model (gmacs-test-vcs--extract))
                   (sections (gmacs-test-vcs--sections model))
                   (by-phrase
                    (lambda (phrase)
                      (seq-find (lambda (s)
                                  (string-prefix-p
                                   phrase (string-trim (plist-get s :title))))
                                sections)))
                   (text-of (lambda (phrase)
                              (gmacs-test-call 'gmacs-node-text
                                               (funcall by-phrase phrase)))))
              (should (equal "outline" (gmacs-test-model-category model)))
              (should (equal "gmacs-extractor-magit-status"
                             (gmacs-test-call 'gmacs-model-extractor model)))
              (should (equal wanted
                             (seq-intersection
                              (delq nil
                                    (mapcar (lambda (s)
                                              (gmacs-test-vcs--heading-keyword
                                               (string-trim
                                                (plist-get s :title))))
                                            sections))
                              wanted)))
              (should (string-search (plist-get state :untracked)
                                     (funcall text-of "Untracked files")))
              (should (string-search (plist-get state :unstaged)
                                     (funcall text-of "Unstaged changes")))
              (should (string-search (plist-get state :staged)
                                     (funcall text-of "Staged changes")))
              (should-not (string-search (plist-get state :staged)
                                         (funcall text-of "Unstaged changes")))
              (should (string-search "Edit c"
                                     (funcall text-of "Recent commits"))))))))))

(ert-deftest gmacs-test-vcs-magit-live-no-content-loss ()
  "Invariant I2 on a live `magit-status' buffer, hidden sections included.
magit hides diff bodies under collapsed sections; the text is still in
the buffer and must still be in the model.  Fails without magit, as
`gmacs-test-vcs-magit-live-sections' does."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-text
                          'gmacs-text-normalize 'gmacs-model-region
                          'gmacs-model-opaque-ranges 'gmacs-vcs-probe-magit)
  (progn
    (with-temp-buffer
      (should-not (gmacs-test-call 'gmacs-vcs-probe-magit
                                   (current-buffer))))
    (gmacs-test-vcs--require-magit)
    (gmacs-test-vcs-with-repo repo
      (gmacs-test-vcs--build-history repo)
      (gmacs-test-vcs--make-status-state repo)
      (with-current-buffer (gmacs-test-vcs--magit-status-buffer repo)
        (let ((model (gmacs-test-vcs--extract)))
          (should (equal "outline" (gmacs-test-model-category model)))
          (should-not (gmacs-test-vcs--content-loss model)))))))

;;;; git log charts

(ert-deftest gmacs-test-vcs-commit-activity-counts ()
  "`gmacs-vcs-commit-activity' counts commits per day over 90 days.
A deterministic history: two commits 10 days ago, one 3 days ago, two
yesterday, and one 200 days ago that lies outside the window."
  (gmacs-test-require-api 'gmacs-vcs-commit-activity)
  (gmacs-test-vcs-with-repo repo
    (let* ((history (gmacs-test-vcs--build-history repo))
           (chart (gmacs-test-call 'gmacs-vcs-commit-activity repo)))
      (should chart)
      (gmacs-test-vcs--check-activity chart 90 (plist-get history :activity)
                                      (plist-get history :old-date)))))

(ert-deftest gmacs-test-vcs-commit-activity-days-window ()
  "DAYS narrows the window: over 5 days only the last three commits count."
  (gmacs-test-require-api 'gmacs-vcs-commit-activity)
  (gmacs-test-vcs-with-repo repo
    (let* ((history (gmacs-test-vcs--build-history repo))
           (chart (gmacs-test-call 'gmacs-vcs-commit-activity repo 5)))
      (should chart)
      (gmacs-test-vcs--check-activity chart 5 (plist-get history :recent)
                                      (gmacs-test-vcs--date 10)))))

(ert-deftest gmacs-test-vcs-commit-activity-outside-work-tree ()
  "Outside a git work tree the activity chart is nil; in a subdirectory of
one it is the repository's chart."
  (gmacs-test-require-api 'gmacs-vcs-commit-activity)
  (gmacs-test-vcs-with-repo repo
    (let ((plain (expand-file-name "../plain/" repo))
          (sub (expand-file-name "sub/" repo)))
      (make-directory plain)
      (make-directory sub)
      (should-not (gmacs-test-call 'gmacs-vcs-commit-activity plain))
      (gmacs-test-vcs--commit repo 2 "One" '(("sub/f.txt" . "f\n")))
      (let ((chart (gmacs-test-call 'gmacs-vcs-commit-activity sub 7)))
        (should chart)
        (gmacs-test-vcs--check-activity
         chart 7 `((,(gmacs-test-vcs--date 2) . 1))
         (gmacs-test-vcs--date 30))))))

(ert-deftest gmacs-test-vcs-file-churn-totals ()
  "`gmacs-vcs-file-churn' sums added plus removed lines per path, exactly.
old.txt 20, a.txt 10+2+2, c.txt 5+3+3, b.txt 3+4, over the whole history."
  (gmacs-test-require-api 'gmacs-vcs-file-churn)
  (gmacs-test-vcs-with-repo repo
    (let* ((history (gmacs-test-vcs--build-history repo))
           (chart (gmacs-test-call 'gmacs-vcs-file-churn repo)))
      (should chart)
      (gmacs-test-vcs--check-chart-shape chart "bar" "Lines changed")
      (should (equal (gmacs-test-vcs--sorted-pairs (plist-get history :churn))
                     (gmacs-test-vcs--sorted-pairs
                      (gmacs-test-vcs--points
                       (car (gmacs-test-vcs--series chart)))))))))

(ert-deftest gmacs-test-vcs-file-churn-top-n ()
  "N keeps only the N paths with the most churn: old.txt and a.txt for 2."
  (gmacs-test-require-api 'gmacs-vcs-file-churn)
  (gmacs-test-vcs-with-repo repo
    (gmacs-test-vcs--build-history repo)
    (let ((chart (gmacs-test-call 'gmacs-vcs-file-churn repo 2)))
      (should chart)
      (gmacs-test-vcs--check-chart-shape chart "bar" "Lines changed")
      (should (equal (gmacs-test-vcs--sorted-pairs
                      '(("old.txt" . 20) ("a.txt" . 14)))
                     (gmacs-test-vcs--sorted-pairs
                      (gmacs-test-vcs--points
                       (car (gmacs-test-vcs--series chart)))))))))

(ert-deftest gmacs-test-vcs-git-runs-through-process-file ()
  "Both chart functions run git via `process-file' with an argument list.
API.org 10.10: never a shell string.  Every recorded call must be git
with string arguments, and no shell-command entry point may be used."
  (gmacs-test-require-api 'gmacs-vcs-commit-activity 'gmacs-vcs-file-churn)
  (gmacs-test-vcs-with-repo repo
    (gmacs-test-vcs--build-history repo)
    (let* ((calls nil)
           (shell-calls nil)
           (record (lambda (program &optional _infile _buffer _display
                                    &rest args)
                     (push (cons program args) calls)))
           (record-shell (lambda (&rest args) (push args shell-calls)))
           (shell-fns '(shell-command shell-command-to-string
                                      call-process-shell-command
                                      process-file-shell-command
                                      start-process-shell-command
                                      start-file-process-shell-command)))
      (unwind-protect
          (progn
            (advice-add 'process-file :before record)
            (dolist (fn shell-fns) (advice-add fn :before record-shell))
            (should (gmacs-test-call 'gmacs-vcs-commit-activity repo))
            (should (gmacs-test-call 'gmacs-vcs-file-churn repo)))
        (advice-remove 'process-file record)
        (dolist (fn shell-fns) (advice-remove fn record-shell)))
      (should-not shell-calls)
      (should calls)
      (dolist (call calls)
        (ert-info ((format "%S" call))
          (should (equal "git" (file-name-nondirectory (car call))))
          (should (seq-every-p #'stringp (cdr call)))))
      (should (seq-some (lambda (call) (member "--numstat" (cdr call)))
                        calls)))))

;;;; Table to chart

(ert-deftest gmacs-test-vcs-chartable-p-column-typing ()
  "A table is chartable exactly when it has a number column and a text or
date column.  No number column means no chart is offered."
  (gmacs-test-require-api 'gmacs-vcs-chartable-p 'gmacs-node-table
                          'gmacs-column 'gmacs-row)
  (let ((cases
         `((t   (("n" "Name" "text") ("v" "Size" "number"))
                ((("a" "1") (:null 1))))
           (t   (("d" "Day" "date") ("v" "Commits" "number"))
                ((("2026-11-01" "3") (1793491200 3))))
           (nil (("v" "Size" "number") ("w" "Weight" "number"))
                ((("1" "2") (1 2))))
           (nil (("n" "Name" "text") ("d" "Day" "date"))
                ((("a" "2026-11-01") (:null 1793491200))))
           (nil (("n" "Name" "text") ("s" "Status" "text"))
                ((("a" "ok") (:null :null)))))))
    (dolist (case cases)
      (let ((table (gmacs-test-vcs--table (nth 1 case) (nth 2 case))))
        (ert-info ((format "columns %S" (nth 1 case)))
          (if (car case)
              (should (gmacs-test-call 'gmacs-vcs-chartable-p table))
            (should-not (gmacs-test-call 'gmacs-vcs-chartable-p table))))))))

(ert-deftest gmacs-test-vcs-table-to-chart-bar-from-text-column ()
  "Text plus number makes a bar chart plotted from :values, not from cells.
The cells say \"1.2k\" and \"2.5k\"; the values say 1200 and 2500.  A
chart that reparsed display text would plot 1.2 and 2.5."
  (gmacs-test-require-api 'gmacs-vcs-table-to-chart 'gmacs-node-table
                          'gmacs-column 'gmacs-row)
  (let* ((table (gmacs-test-vcs--table
                 '(("name" "Process" "text") ("rss" "Memory" "number"))
                 '((("emacs" "1.2k") (:null 1200))
                   (("git" "300") (:null 300))
                   (("ssh" "2.5k") (:null 2500)))))
         (chart (gmacs-test-call 'gmacs-vcs-table-to-chart table)))
    (gmacs-test-vcs--check-chart-shape chart "bar" '("Memory" "rss"))
    (should (equal "r/tbl" (plist-get chart :sourceTableId)))
    (should (equal (gmacs-test-vcs--sorted-pairs
                    '(("emacs" . 1200) ("git" . 300) ("ssh" . 2500)))
                   (gmacs-test-vcs--sorted-pairs
                    (gmacs-test-vcs--points
                     (car (gmacs-test-vcs--series chart))))))))

(ert-deftest gmacs-test-vcs-table-to-chart-line-from-date-column ()
  "Date plus number makes a line chart, the DESIGN.org 12 rule.
Each point's x is that row's date (its cell or its Unix-seconds value)
and its y the row's numeric value."
  (gmacs-test-require-api 'gmacs-vcs-table-to-chart 'gmacs-node-table
                          'gmacs-column 'gmacs-row)
  (let* ((rows (cl-loop for (day . secs) in gmacs-test-vcs--day-seconds
                        for n from 4 by 3
                        collect (list (list day (number-to-string n))
                                      (list secs n))))
         (table (gmacs-test-vcs--table
                 '(("day" "Day" "date") ("commits" "Commits" "number"))
                 rows))
         (chart (gmacs-test-call 'gmacs-vcs-table-to-chart table))
         (points (gmacs-test-vcs--dated-points
                  (car (gmacs-test-vcs--series chart)))))
    (gmacs-test-vcs--check-chart-shape chart "line" '("Commits" "commits"))
    (should (equal "r/tbl" (plist-get chart :sourceTableId)))
    (should (equal '(("2026-11-01" . 4.0) ("2026-11-02" . 7.0)
                     ("2026-11-03" . 10.0))
                   (gmacs-test-vcs--sorted-pairs points)))))

(ert-deftest gmacs-test-vcs-table-to-chart-kind-override ()
  "An explicit KIND overrides the inferred one, both ways."
  (gmacs-test-require-api 'gmacs-vcs-table-to-chart 'gmacs-node-table
                          'gmacs-column 'gmacs-row)
  (let ((text-table (gmacs-test-vcs--table
                     '(("n" "Name" "text") ("v" "Size" "number"))
                     '((("a" "1") (:null 1)) (("b" "2") (:null 2)))))
        (date-table (gmacs-test-vcs--table
                     '(("d" "Day" "date") ("v" "Size" "number"))
                     '((("2026-11-01" "1") (1793491200 1))))))
    (should (equal "line" (plist-get (gmacs-test-call 'gmacs-vcs-table-to-chart
                                                      text-table "line")
                                     :kind)))
    (should (equal "bar" (plist-get (gmacs-test-call 'gmacs-vcs-table-to-chart
                                                     date-table "bar")
                                    :kind)))))

(ert-deftest gmacs-test-vcs-table-to-chart-tolerates-missing-values ()
  "A row whose numeric value is :null does not break the chart.
Real tables (proced, CSV) have blanks; the chart still plots every row
that has a number, and every plotted y is a number."
  (gmacs-test-require-api 'gmacs-vcs-table-to-chart 'gmacs-node-table
                          'gmacs-column 'gmacs-row)
  (let* ((table (gmacs-test-vcs--table
                 '(("n" "Name" "text") ("v" "Size" "number"))
                 '((("a" "5") (:null 5))
                   (("b" "") (:null :null))
                   (("c" "7") (:null 7)))))
         (chart (gmacs-test-call 'gmacs-vcs-table-to-chart table))
         (points (gmacs-test-vcs--points (car (gmacs-test-vcs--series chart)))))
    (should (equal "chart" (plist-get chart :type)))
    (should (seq-every-p (lambda (p) (numberp (cdr p))) points))
    (should (= 5 (or (cdr (assoc "a" points)) -1)))
    (should (= 7 (or (cdr (assoc "c" points)) -1)))))

(ert-deftest gmacs-test-vcs-table-chart-from-tabulated-fixtures ()
  "Tables the procedural layer types can be charted consistently.
For each tabulated fixture: `gmacs-vcs-chartable-p' agrees with the
inferred column types, and a chart built from a chartable table points
back at it and plots only numbers present in its :values."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view 'gmacs-node-walk
                          'gmacs-procedural-extract 'gmacs-vcs-chartable-p
                          'gmacs-vcs-table-to-chart)
  (dolist (name '("tabulated-proced" "tabulated-packages"))
    (ert-info (name)
      (gmacs-test-with-fixture name
        (let* ((model (gmacs-test-vcs--extract))
               (table (car (gmacs-test-vcs--nodes
                            (gmacs-test-call 'gmacs-model-view model)
                            "table"))))
          (should table)
          (let* ((types (mapcar (lambda (c) (plist-get c :type))
                                (plist-get table :columns)))
                 (expected (and (member "number" types)
                                (or (member "text" types)
                                    (member "date" types))
                                t))
                 (numbers (seq-filter
                           #'numberp
                           (apply #'append
                                  (mapcar (lambda (r)
                                            (append (plist-get r :values) nil))
                                          (plist-get table :rows))))))
            (ert-info ((format "column types %S" types))
              (should (eq expected
                          (and (gmacs-test-call 'gmacs-vcs-chartable-p table)
                               t)))
              (when expected
                (let ((chart (gmacs-test-call 'gmacs-vcs-table-to-chart
                                              table)))
                  (should (equal "chart" (plist-get chart :type)))
                  (should (equal (plist-get table :id)
                                 (plist-get chart :sourceTableId)))
                  (dolist (series (gmacs-test-vcs--series chart))
                    (dolist (point (gmacs-test-vcs--points series))
                      (should (cl-member (cdr point) numbers :test #'=)))))))))))))

;;;; Column typing inferred from a live tabulated list

(defun gmacs-test-vcs--call-with-tabulated (format entries fn)
  "Call FN in a fresh `tabulated-list-mode' buffer showing ENTRIES.
FORMAT is a list of (NAME WIDTH SORT) column specs; ENTRIES a list of
(ID CELLS), CELLS a list of strings.  The buffer is always killed."
  (let ((buffer (generate-new-buffer " *gmacs-test-vcs-table*")))
    (unwind-protect
        (with-current-buffer buffer
          (delay-mode-hooks (tabulated-list-mode))
          (setq tabulated-list-format (vconcat format))
          (setq tabulated-list-entries
                (mapcar (lambda (e) (list (car e) (vconcat (cadr e))))
                        entries))
          (setq tabulated-list-sort-key nil)
          (tabulated-list-init-header)
          (tabulated-list-print)
          (funcall fn))
      (gmacs-test-vcs--kill-buffer buffer))))

(defun gmacs-test-vcs--extracted-table ()
  "Extract the current buffer and return its single table node."
  (let* ((model (gmacs-test-vcs--extract))
         (tables (gmacs-test-vcs--nodes
                  (gmacs-test-call 'gmacs-model-view model) "table")))
    (should (equal "table" (gmacs-test-model-category model)))
    (should (= 1 (length tables)))
    (car tables)))

(defun gmacs-test-vcs--column-types (table)
  "Return the :type of every column of TABLE, as a list."
  (mapcar (lambda (c) (plist-get c :type))
          (append (plist-get table :columns) nil)))

(defun gmacs-test-vcs--column-values (table index)
  "Return the :values entry at INDEX of every row of TABLE, as a list."
  (mapcar (lambda (row) (aref (plist-get row :values) index))
          (append (plist-get table :rows) nil)))

(ert-deftest gmacs-test-vcs-column-typing-text-number-bar ()
  "Inferred typing: names are text, counts are numbers, so a bar chart.
A tabulated list of names and sizes is extracted by the real cascade;
the size column must be typed \"number\" with each row's :values the
parsed number, which makes the table chartable as a bar of those sizes.
Typing the sizes as text would offer no chart; typing names as numbers
would plot nonsense."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view 'gmacs-node-walk
                          'gmacs-procedural-step-tabulated
                          'gmacs-vcs-chartable-p 'gmacs-vcs-table-to-chart)
  (gmacs-test-vcs--call-with-tabulated
   '(("Name" 10 t) ("Size" 8 t))
   '((emacs ("emacs" "4500")) (git ("git" "12")) (ssh ("ssh" "300")))
   (lambda ()
     (let ((table (gmacs-test-vcs--extracted-table)))
       (should (equal '("text" "number") (gmacs-test-vcs--column-types table)))
       (should (equal '(:null :null :null)
                      (gmacs-test-vcs--column-values table 0)))
       (should (equal '(4500.0 12.0 300.0)
                      (mapcar #'float (gmacs-test-vcs--column-values table 1))))
       (should (gmacs-test-call 'gmacs-vcs-chartable-p table))
       (let ((chart (gmacs-test-call 'gmacs-vcs-table-to-chart table)))
         (gmacs-test-vcs--check-chart-shape chart "bar" '("Size"))
         (should (equal (plist-get table :id) (plist-get chart :sourceTableId)))
         (should (equal (gmacs-test-vcs--sorted-pairs
                         '(("emacs" . 4500) ("git" . 12) ("ssh" . 300)))
                        (gmacs-test-vcs--sorted-pairs
                         (gmacs-test-vcs--points
                          (car (gmacs-test-vcs--series chart)))))))))))

(ert-deftest gmacs-test-vcs-column-typing-date-number-line ()
  "Inferred typing: ISO dates are dates, so date plus number is a line.
The date column's :values are Unix seconds on the cell's own day
(API.org 4.2 note on rows), and the default chart kind is \"line\"."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view 'gmacs-node-walk
                          'gmacs-procedural-step-tabulated
                          'gmacs-vcs-chartable-p 'gmacs-vcs-table-to-chart)
  (gmacs-test-vcs--call-with-tabulated
   '(("Day" 12 t) ("Commits" 8 t))
   '((d1 ("2026-11-01" "4")) (d2 ("2026-11-02" "7")) (d3 ("2026-11-03" "10")))
   (lambda ()
     (let ((table (gmacs-test-vcs--extracted-table)))
       (should (equal '("date" "number") (gmacs-test-vcs--column-types table)))
       (should (equal '("2026-11-01" "2026-11-02" "2026-11-03")
                      (mapcar #'gmacs-test-vcs--day
                              (gmacs-test-vcs--column-values table 0))))
       (should (gmacs-test-call 'gmacs-vcs-chartable-p table))
       (let ((chart (gmacs-test-call 'gmacs-vcs-table-to-chart table)))
         (gmacs-test-vcs--check-chart-shape chart "line" '("Commits"))
         (should (equal '(("2026-11-01" . 4.0) ("2026-11-02" . 7.0)
                          ("2026-11-03" . 10.0))
                        (gmacs-test-vcs--sorted-pairs
                         (gmacs-test-vcs--dated-points
                          (car (gmacs-test-vcs--series chart)))))))))))

(ert-deftest gmacs-test-vcs-column-typing-no-number-no-chart ()
  "Inferred typing: an all-text table is not chartable, so no chart is
offered.  Typing the word column \"ok\"/\"failed\" as a number, or the
predicate ignoring column types, turns this red."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view 'gmacs-node-walk
                          'gmacs-procedural-step-tabulated
                          'gmacs-vcs-chartable-p)
  (gmacs-test-vcs--call-with-tabulated
   '(("Job" 10 t) ("Status" 8 t))
   '((a ("build" "ok")) (b ("test" "failed")) (c ("deploy" "ok")))
   (lambda ()
     (let ((table (gmacs-test-vcs--extracted-table)))
       (should (equal '("text" "text") (gmacs-test-vcs--column-types table)))
       (should-not (gmacs-test-call 'gmacs-vcs-chartable-p table))))))

;;;; The DESIGN.org 12 gate

(ert-deftest gmacs-test-vcs-gate-no-chart-in-default-models ()
  "Until DESIGN.org 12 is approved, no default view model carries a chart.
API.org 10.10 gate: the chart functions exist, but a diff buffer, the
magit-status fixture and a live magit-status buffer on a repository with
history all extract without a single chart node anywhere in the view.
This is the one place the gate is asserted for these buffers, so an
implementation that treats DESIGN.org 12 as approved goes red here and
nowhere else."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view 'gmacs-node-walk
                          'gmacs-vcs-commit-activity 'gmacs-vcs-file-churn
                          'gmacs-vcs-chartable-p 'gmacs-vcs-table-to-chart)
  (with-temp-buffer
    (insert (gmacs-test-vcs--join gmacs-test-vcs--diff-lines))
    (let ((model (gmacs-test-vcs--extract)))
      (should (equal "diff" (gmacs-test-model-category model)))
      (should-not (gmacs-test-vcs--charts model))))
  (gmacs-test-with-fixture "magit-status"
    (let ((model (gmacs-test-vcs--extract)))
      (should (equal "outline" (gmacs-test-model-category model)))
      (should-not (gmacs-test-vcs--charts model))))
  (gmacs-test-vcs--require-magit)
  (progn
    (gmacs-test-vcs-with-repo repo
      (gmacs-test-vcs--build-history repo)
      (with-current-buffer (gmacs-test-vcs--magit-status-buffer repo)
        (let ((model (gmacs-test-vcs--extract)))
          (should (equal "outline" (gmacs-test-model-category model)))
          (should-not (gmacs-test-vcs--charts model)))))))

(ert-deftest gmacs-test-vcs-gate-no-chart-in-table-model ()
  "Until DESIGN.org 12 is approved, a chartable table stays a table.
API.org 10.10: the table chart toggle is gated too, so a tabulated list
whose columns are text plus number extracts as a \"table\" model with no
chart node, even though `gmacs-vcs-chartable-p' would accept it."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-view 'gmacs-node-walk
                          'gmacs-procedural-step-tabulated
                          'gmacs-vcs-chartable-p)
  (gmacs-test-vcs--call-with-tabulated
   '(("Name" 10 t) ("Size" 8 t))
   '((emacs ("emacs" "4500")) (git ("git" "12")))
   (lambda ()
     (let ((model (gmacs-test-vcs--extract)))
       (should (equal "table" (gmacs-test-model-category model)))
       (should-not (gmacs-test-vcs--charts model))))))

;;;; Regression: a missing value is left out of the chart

(ert-deftest gmacs-test-vcs-table-to-chart-omits-missing-values ()
  "A cell that is not numeric yields no point, never a point at zero.
API.org 4.2: a row's :values entry is :null when the cell is not
numeric.  Plotting it as 0 would draw a bar of height 0 for a cell that
holds \"x\".  Each series drops only its own missing rows, and a real 0
is still plotted."
  (gmacs-test-require-api 'gmacs-vcs-table-to-chart 'gmacs-node-table
                          'gmacs-column 'gmacs-row)
  (let* ((table (gmacs-test-vcs--table
                 '(("n" "Name" "text") ("v" "V" "number") ("w" "W" "number"))
                 '((("a" "1" "5") (:null 1 5))
                   (("b" "2" "x") (:null 2 :null))
                   (("c" "" "0") (:null :null 0)))))
         (chart (gmacs-test-call 'gmacs-vcs-table-to-chart table))
         (series (gmacs-test-vcs--series chart))
         (v (gmacs-test-vcs--points (nth 0 series)))
         (w (gmacs-test-vcs--points (nth 1 series))))
    (should (= 2 (length series)))
    (should (equal (gmacs-test-vcs--sorted-pairs '(("a" . 1) ("b" . 2)))
                   (gmacs-test-vcs--sorted-pairs v)))
    (should (equal (gmacs-test-vcs--sorted-pairs '(("a" . 5) ("c" . 0)))
                   (gmacs-test-vcs--sorted-pairs w)))
    (should-not (assoc "c" v))
    (should-not (assoc "b" w))))

;;;; Regression: the live magit tests are not satisfied without magit

(ert-deftest gmacs-test-vcs-live-magit-tests-fail-without-magit ()
  "Without magit, the tests that need a live magit fail; they do not pass.
They used to reduce to one probe refusal on a temporary buffer and pass,
which reported section harvest as tested on a machine that never ran it.
magit's absence is simulated by making it unavailable to the helper."
  (cl-letf (((symbol-function 'gmacs-test-vcs--magit-available-p) #'ignore))
    (should-error (gmacs-test-vcs--require-magit) :type 'ert-test-failed)
    (dolist (name '(gmacs-test-vcs-magit-live-sections
                    gmacs-test-vcs-magit-live-no-content-loss
                    gmacs-test-vcs-probe-magit-claims-only-magit-status))
      (ert-info ((symbol-name name))
        (let ((failure (should-error (funcall (ert-test-body
                                               (ert-get-test name)))
                                     :type 'ert-test-failed)))
          (should (string-search "magit is not installed"
                                 (format "%S" failure))))))))

(provide 'gmacs-test-vcs)

;;; gmacs-test-vcs.el ends here
