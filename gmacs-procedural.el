;;; gmacs-procedural.el --- The procedural cascade, the priority-0 extractor for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; The baseline extractor.  It is not a raw-text fallback: it is a generic
;; inference layer that derives a usable view model from arbitrary buffer
;; content (DESIGN.org section 5).
;;
;; The core idea is to harvest, not to guess.  Most modes already declare
;; their own structure, so the cascade prefers structure the mode author
;; declared over structure inferred from text.  Seven steps are tried in
;; order and the first that yields a result wins:
;;
;;   1. `gmacs-procedural-step-tabulated'  declared columns    "table"   1.00
;;   2. `gmacs-procedural-step-comint'     process + prompts   "chat"    0.75
;;   3. `gmacs-procedural-step-imenu'      the imenu index     "outline" 0.80
;;   4. `gmacs-procedural-step-outline'    outline headings    "outline" 0.70
;;   5. `gmacs-procedural-step-prog'       prog-mode or faces  "code"    0.70
;;   6. `gmacs-procedural-step-regexp'     text shape          varies    0.40
;;   7. `gmacs-procedural-step-generic'    paragraphs          "generic" 0.10
;;
;; Every step works on the region it is given and never on the whole
;; buffer, because font-lock and text scanning cost real time on the single
;; thread the GUI shares with the editor.  The one exception is the imenu
;; index, which some modes can only compute over the whole buffer; it runs
;; under `with-timeout' and is cached per buffer and modification tick.
;;
;; The formatter is permitted to misclassify; it is never permitted to
;; silently drop content (TESTING.org invariant I2).  Every step builds its
;; nodes so that their text, as `gmacs-node-text' concatenates it,
;; reproduces the region modulo whitespace, and `gmacs-procedural-extract'
;; verifies that before accepting a step's result.  A step whose result
;; would lose text is skipped and the cascade continues, so the worst case
;; is the lossless generic view, never vanished text.
;;
;; The extractor registers itself at priority 0 under the name
;; `gmacs-extractor-procedural' and its probe always claims with 0.10, so
;; every buffer resolves to exactly one extractor (API.org section 5.5).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'imenu)
(require 'gmacs-core)

;;;; Declarations
;;
;; Settings are `defcustom' in gmacs-settings.el, which this file does not
;; require; they are read through `gmacs--procedural-setting'.  The other
;; variables belong to optional packages and are only read when bound.

(defvar gmacs-imenu-timeout)
(defvar tabulated-list-format)
(defvar comint-last-prompt)
(defvar comint-prompt-regexp)
(defvar comint-use-prompt-regexp)
(defvar outline-search-function)
(defvar outline-regexp)
(defvar outline-level)
(defvar outline-minor-mode)
(defvar proced-grammar-alist)

(declare-function gmacs-code-language "gmacs-code" (buffer))

;;;; Constants

(defconst gmacs--procedural-name 'gmacs-extractor-procedural
  "The registered name of the procedural extractor.")

(defconst gmacs--procedural-imenu-max-buffer-size 250000
  "Largest buffer, in characters, for which imenu is asked to rescan.
Above this size only an index imenu itself already holds is used, and
otherwise step 3 declines and step 4 reads the region's outline
headings.  `with-timeout' only fires when the index function yields,
and Org's and Lisp's never do: measured, they index about 400,000
characters a second, so this keeps one cold rescan near half a second.")

(defconst gmacs--procedural-imenu-backoff-factor 60
  "Multiplier from a slow rescan's duration to the wait before the next.
A rescan that ran past `gmacs-imenu-timeout' marks its buffer slow; until
this many times that rescan's duration has passed, edits do not trigger
another and the last index is served instead.")

(defconst gmacs--procedural-imenu-backoff-range '(30.0 . 600.0)
  "The (MIN . MAX) seconds a slow buffer waits between imenu rescans.")

(defconst gmacs--procedural-shape-max-lines 4000
  "Most lines `gmacs-procedural-detect-shape' examines.")

(defconst gmacs--procedural-terminal-modes
  '(term-mode eat-mode vterm-mode eshell-mode)
  "Major modes that are terminals or shells by nature.
Their buffers are line streams whether or not a process is attached,
so step 2 claims them.")

(defconst gmacs--procedural-not-outline-modes
  '(diff-mode)
  "Major modes whose buffers steps 3 and 4 never read as an outline.
A patch is not a document with headings: its imenu index and outline
regexp list files and hunks, and step 6 renders it as a diff.  Code is
deliberately not listed: DESIGN.org section 5 puts the imenu and
outline steps before the code step, so a program whose mode declares
its definitions reads as an outline of them, each body a code block.")

(defconst gmacs--procedural-prompt-faces
  '(comint-highlight-prompt eshell-prompt)
  "Faces a shell-like mode puts on its prompts.")

(defconst gmacs--procedural-heading-face-regexp
  (concat "\\`\\(?:org-level-\\|outline-\\|markdown-header-face-\\|"
          "info-title-\\|shr-h\\|gnus-header-\\)\\([1-8]\\)\\'")
  "Regexp matching the name of a numbered heading face.
The digit, when present, is the heading level.")

(defconst gmacs--procedural-heading-faces
  '(markdown-header-face magit-section-heading info-menu-header
    shortdoc-heading help-for-help-header)
  "Unnumbered faces a mode puts on its headings; they read as level 1.")

(defconst gmacs--procedural-code-face-classes
  '("gmacs-face--keyword" "gmacs-face--string" "gmacs-face--comment"
    "gmacs-face--doc" "gmacs-face--function" "gmacs-face--variable"
    "gmacs-face--type" "gmacs-face--constant" "gmacs-face--builtin"
    "gmacs-face--preprocessor" "gmacs-face--number" "gmacs-face--property"
    "gmacs-face--punctuation" "gmacs-face--negation")
  "Gmacs face classes that only appear in fontified source code.")

(defconst gmacs--procedural-code-face-ratio 0.25
  "Fraction of non-blank region characters in code faces that reads as code.")

(defconst gmacs--procedural-code-face-minimum 40
  "Fewest code-faced characters before faces alone can read as code.")

(defconst gmacs--procedural-language-alist
  '(("emacs-lisp" . "elisp")
    ("lisp-interaction" . "elisp")
    ("lisp-data" . "lisp")
    ("js-json" . "json")
    ("json" . "json")
    ("js" . "javascript")
    ("js2" . "javascript")
    ("javascript" . "javascript")
    ("typescript" . "typescript")
    ("c++" . "cpp")
    ("sh" . "shell")
    ("bash" . "shell")
    ("nxml" . "xml")
    ("mhtml" . "html")
    ("html" . "html"))
  "Map from a stripped major-mode name to a language string.
Used only when gmacs-code.el, which owns the full table, is not loaded.")

(defconst gmacs--procedural-number-regexp
  (concat "\\`[-+]?\\(?:[0-9]+\\(?:,[0-9][0-9][0-9]\\)*\\(?:\\.[0-9]*\\)?"
          "\\|\\.[0-9]+\\)\\'")
  "Regexp matching a table cell that is a plain number.")

(defconst gmacs--procedural-duration-regexp
  (concat "\\`\\(?:\\([0-9]+\\)-\\)?\\(?:\\([0-9]+\\):\\)?"
          "\\([0-9]+\\):\\([0-5][0-9]\\)\\(?:\\.[0-9]+\\)?\\'")
  "Regexp matching a table cell that is a [[DD-]HH:]MM:SS duration.")

(defconst gmacs--procedural-date-regexp
  (concat "\\`\\([0-9]\\{4\\}\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)"
          "\\(?:[T ]\\([0-9][0-9]\\):\\([0-9][0-9]\\)"
          "\\(?::\\([0-9][0-9]\\)\\)?\\)?\\'")
  "Regexp matching a table cell that is an ISO 8601 date or date-time.")

(defconst gmacs--procedural-whitespace-chars '(?\s ?\t ?\n ?\r ?\f ?\v)
  "The characters `gmacs-text-normalize' treats as whitespace.")

;;;; Settings and small helpers

(defun gmacs--procedural-setting (symbol default)
  "Return the value of SYMBOL when it is bound, otherwise DEFAULT."
  (if (boundp symbol) (symbol-value symbol) default))

(defun gmacs--procedural-buffer (buffer)
  "Return the live buffer named or designated by BUFFER, or nil."
  (let ((buf (cond ((bufferp buffer) buffer)
                   ((stringp buffer) (get-buffer buffer))
                   (t nil))))
    (and (buffer-live-p buf) buf)))

(defmacro gmacs--procedural-with-buffer (buffer &rest body)
  "Evaluate BODY with BUFFER current, point and match data preserved.
Returns nil, without evaluating BODY, when BUFFER is not a live buffer.

`inhibit-field-text-motion' is bound to t: comint and agent-shell mark
prompts and output as fields, and a field-constrained
`line-end-position' stops at a prompt's end mid-line.  Every line walk
in this file, and the shared `gmacs-lines-in-region' it calls, must see
whole lines or characters at field boundaries would be dropped."
  (declare (indent 1) (debug (form body)))
  (let ((buf (make-symbol "buf")))
    `(let ((,buf (gmacs--procedural-buffer ,buffer)))
       (when ,buf
         (with-current-buffer ,buf
           (let ((inhibit-field-text-motion t))
             (save-excursion
               (save-match-data
                 ,@body))))))))

(defun gmacs--procedural-mode-p (modes)
  "Return non-nil when the current major mode derives from one of MODES.
Each mode is tested on its own, which reads the same on every Emacs
from 29.1 on whatever `derived-mode-p' calling convention it prefers."
  (cl-some (lambda (mode) (derived-mode-p mode)) modes))

(defun gmacs--procedural-bounds (region)
  "Return (BEG . END) for REGION, validated against the current buffer.
REGION is a (:start N :end N :bufferEnd N) plist.  A missing or
malformed REGION falls back to `gmacs-region-for-buffer'.  Positions are
clamped to the accessible portion and ordered."
  (let* ((reg (if (and (proper-list-p region) (plist-member region :start))
                  region
                (gmacs-region-for-buffer (current-buffer))))
         (start (plist-get reg :start))
         (end (plist-get reg :end))
         (lo (point-min))
         (hi (point-max)))
    (setq start (if (integerp start) (max lo (min hi start)) lo))
    (setq end (if (integerp end) (max lo (min hi end)) hi))
    (if (<= start end) (cons start end) (cons end start))))

(defun gmacs--procedural-whitespace-p (char)
  "Return non-nil when CHAR is whitespace to `gmacs-text-normalize'."
  (memq char gmacs--procedural-whitespace-chars))

(defun gmacs--procedural-blank-p (beg end)
  "Return non-nil when the buffer text from BEG to END is all whitespace."
  (save-excursion
    (goto-char beg)
    (skip-chars-forward " \t\n\r\f\v" end)
    (>= (point) end)))

(defun gmacs--procedural-result (view category confidence)
  "Return the extraction result for VIEW, CATEGORY and CONFIDENCE.
Actions are left empty so that `gmacs-extract' fills in the keymap
harvest."
  (gmacs-extraction :view view :category category :confidence confidence))

(defun gmacs--procedural-document (beg children)
  "Return the root document node at BEG holding the list CHILDREN."
  (gmacs-node-document :id gmacs-root-id :pos beg :children (vconcat children)))

(defun gmacs--procedural-lines (beg end parent-id)
  "Return the line nodes from BEG to END under PARENT-ID, as a list."
  (if (< beg end)
      (append (gmacs-lines-in-region beg end parent-id) nil)
    nil))

;;;; Content accounting

(defun gmacs--procedural-lossless-p (view beg end)
  "Return non-nil when VIEW accounts for all the text from BEG to END.
This is invariant I2 applied to one step's result: the normalised text
of the view must equal the normalised text of the region."
  (equal (gmacs-text-normalize (gmacs-node-text view))
         (gmacs-text-normalize (buffer-substring-no-properties beg end))))

;;;; Blocks: paragraphs, lines and fenced code

(defconst gmacs--procedural-fence-regexp
  (concat "[ \t]*\\(?:\\(?1:```+\\|~~~+\\)[ \t]*\\(?2:[^ \t\n`{]*\\)"
          "\\|\\(?1:#\\+begin_\\(?:src\\|example\\)\\)"
          "\\(?:[ \t]+\\(?2:[^ \t\n]+\\)\\)?\\)")
  "Regexp, matched at the start of a line, opening a fenced code block.
Group 1 is the fence and group 2 the language, when one is given.")

(defconst gmacs--procedural-structured-line-regexp
  "\\(?:[ \t]\\|[-*+|#:>]\\|[0-9]+[.)][ \t]\\)"
  "Regexp, matched at the start of a line, for lines that are not prose.
Lists, tables, keywords, quotes and indented text keep their line
breaks, so a block containing one is emitted as lines, not a paragraph.")

(defun gmacs--procedural-fence-close-regexp (fence)
  "Return the regexp closing a code block opened by FENCE."
  (if (string-prefix-p "#+" fence)
      "[ \t]*#\\+end_\\(?:src\\|example\\)\\b"
    (concat "[ \t]*" (regexp-quote (substring fence 0 3))
            (regexp-quote (substring fence 0 1)) "*[ \t]*$")))

(defun gmacs--procedural-code-block (start end language parent-id)
  "Return a code node for START to END under PARENT-ID in LANGUAGE."
  (let ((id (gmacs-make-id parent-id (gmacs-pos-key start))))
    (gmacs-node-code :id id :pos start
                     :language (if (and (stringp language)
                                        (not (string-empty-p language)))
                                   (downcase language)
                                 :null)
                     :spans (gmacs-spans-in-region start end id))))

(defun gmacs--procedural-text-block (start end parent-id)
  "Return the nodes for the text block START to END under PARENT-ID.
Prose becomes one paragraph, whose renderer reflows it; a block with
any structured line becomes one line node per line, keeping its breaks."
  (let ((structured nil))
    (save-excursion
      (goto-char start)
      (while (and (not structured) (< (point) end))
        (when (looking-at-p gmacs--procedural-structured-line-regexp)
          (setq structured t))
        (forward-line 1)))
    (if structured
        (gmacs--procedural-lines start end parent-id)
      (let ((id (gmacs-make-id parent-id (gmacs-pos-key start))))
        (list (gmacs-node-paragraph
               :id id :pos start
               :spans (gmacs-spans-in-region start end id)))))))

(defun gmacs--procedural-blocks (beg end parent-id)
  "Return the body nodes covering BEG to END under PARENT-ID, as a list.
Blank lines separate blocks.  Fenced code (Markdown fences, Org source
and example blocks) becomes a code node; other blocks become paragraphs
or lines.  Every block boundary falls on a line break, so the nodes
account for the whole range."
  (let ((nodes nil)
        (block-start nil))
    (save-excursion
      (goto-char beg)
      (cl-flet ((flush (upto)
                  ;; UPTO is where the next block or blank line starts;
                  ;; the line break before it belongs to neither.
                  (when block-start
                    (let ((stop (if (and (> upto block-start)
                                         (eq (char-before upto) ?\n))
                                    (1- upto)
                                  upto)))
                      (setq nodes (nconc (nreverse
                                          (gmacs--procedural-text-block
                                           block-start stop parent-id))
                                         nodes)))
                    (setq block-start nil))))
        (while (< (point) end)
          (let* ((bol (point))
                 (eol (min end (pos-eol))))
            (cond
             ((gmacs--procedural-blank-p bol eol)
              (flush bol)
              (goto-char (min end (1+ eol))))
             ((let ((case-fold-search t))
                (looking-at gmacs--procedural-fence-regexp))
              (let ((close (gmacs--procedural-fence-close-regexp
                            (match-string-no-properties 1)))
                    (language (match-string-no-properties 2))
                    (finish nil))
                (flush bol)
                (forward-line 1)
                (while (and (not finish) (< (point) end))
                  (when (let ((case-fold-search t)) (looking-at-p close))
                    (setq finish (min end (pos-eol))))
                  (forward-line 1))
                (let ((stop (or finish end)))
                  (push (gmacs--procedural-code-block bol stop language parent-id)
                        nodes)
                  (goto-char (min end (1+ stop))))))
             (t
              (unless block-start (setq block-start bol))
              (goto-char (min end (1+ eol)))))
            ;; Every branch advances; this guards a pathological buffer.
            (when (<= (point) bol) (goto-char end))))
        (flush end)))
    (nreverse nodes)))

;;;; Outlines: headings into nested sections
;;
;; A heading is (POS . LEVEL), or (POS LEVEL . NAME) when the mode named
;; it (an imenu entry's name).  `gmacs--procedural-heading-level' and
;; `gmacs--procedural-heading-name' read either shape.

(defconst gmacs--procedural-heading-marker-regexp
  "\\`[ \t]*[^[:alnum:] \t\n]+[ \t]+[^ \t\n]"
  "Regexp matching a heading line that opens with a run of markers.
Org's stars, the \"=\" or \"#\" of other outline syntaxes, a comment
leader or a shell prompt: punctuation only, then whitespace, then the
heading's words.  Its match end, less one, is where the title starts.")

(defconst gmacs--procedural-heading-tags-regexp
  "[ \t]+\\(?::[[:alnum:]_@#%]+\\)+:[ \t]*\\'"
  "Regexp matching Org tags, such as \" :work:urgent:\", ending a heading.")

(defun gmacs--procedural-heading-level (heading)
  "Return the level of HEADING, a (POS . LEVEL) or (POS LEVEL . NAME)."
  (let ((rest (cdr heading)))
    (if (consp rest) (car rest) rest)))

(defun gmacs--procedural-heading-name (heading)
  "Return the name of HEADING, a (POS LEVEL . NAME), or nil."
  (let ((rest (cdr heading)))
    (and (consp rest) (stringp (cdr rest)) (cdr rest))))

(defun gmacs--procedural-heading-name-bounds (name bol eol)
  "Return (START . END) of NAME's first occurrence from BOL to EOL, or nil.
When NAME begins or ends with a symbol character the match must not
continue a longer symbol, so an index entry \"def\" is not found inside
\"defun\"."
  (when (and (stringp name) (not (string-empty-p name)))
    (save-excursion
      (goto-char bol)
      (let* ((case-fold-search nil)
             (symbolish (lambda (char)
                          (memq (char-syntax char) '(?w ?_))))
             (regexp (concat (if (funcall symbolish (aref name 0)) "\\_<" "")
                             (regexp-quote name)
                             (if (funcall symbolish (aref name (1- (length name))))
                                 "\\_>" ""))))
        (and (condition-case nil (re-search-forward regexp eol t) (error nil))
             (cons (match-beginning 0) (match-end 0)))))))

(defun gmacs--procedural-heading-parts (bol end &optional name)
  "Return (TITLE-START TITLE-END TITLE) for the heading line at BOL.
The line is clipped to END.  TITLE is the buffer text from TITLE-START
to TITLE-END, with no blank at either edge.

When NAME, the heading's imenu name, occurs on the line, TITLE is that
occurrence: a Lisp definition is titled by its symbol and an Org
heading by its text without TODO keyword, priority or tags, exactly as
the mode's own index names it.  Otherwise TITLE runs from after the
leading markers (Org's stars, \"#\", \"=\") to the end of the line, less
any Org tags.

Nothing is dropped: `gmacs--procedural-outline-view' emits the text
from BOL to TITLE-START as a line node immediately before the section,
and the text from TITLE-END to the end of the line opens the section's
body, so the view still accounts for every character in document
order.  A line that is nothing but markers keeps its markers as its
title."
  (save-excursion
    (goto-char bol)
    (let* ((eol (max bol (min end (pos-eol))))
           (named (gmacs--procedural-heading-name-bounds name bol eol))
           (text (buffer-substring-no-properties bol eol))
           (offset (if (string-match gmacs--procedural-heading-marker-regexp
                                     text)
                       (1- (match-end 0))
                     (progn (string-match "\\`[ \t]*" text) (match-end 0))))
           (start (+ bol offset)))
      (if named
          ;; A name that itself carries the markers, as the generic imenu
          ;; expressions' "* Introduction" does, is titled after them.
          (let ((title-start (if (< start (cdr named))
                                 (max start (car named))
                               (car named))))
            (list title-start (cdr named)
                  (buffer-substring-no-properties title-start (cdr named))))
        (let* ((rest (substring text offset))
               (stop (if (and (string-match gmacs--procedural-heading-tags-regexp
                                            rest)
                              (> (match-beginning 0) 0))
                         (+ start (match-beginning 0))
                       eol)))
          (goto-char stop)
          (skip-chars-backward " \t\r" start)
          (setq stop (point))
          (list start stop (buffer-substring-no-properties start stop)))))))

(defun gmacs--procedural-collapsed-p (eol)
  "Return non-nil when the body after a heading ending at EOL is hidden."
  (and (< eol (point-max))
       (condition-case nil (invisible-p eol) (error nil))))

(defun gmacs--procedural-normalize-headings (headings beg end)
  "Return HEADINGS as sorted, de-duplicated (BOL LEVEL . NAME) in BEG..END.
HEADINGS is a list of (POS . LEVEL) or (POS LEVEL . NAME).  Each
position is moved to the start of its line; a heading whose line starts
before BEG, or at or after END, or whose text is blank, is dropped.
When two headings share a line the shallower level wins, and the first
name given for the line is kept."
  (let ((table (make-hash-table :test 'eql))
        (result nil))
    (save-excursion
      (dolist (heading headings)
        (let ((pos (car heading))
              (level (gmacs--procedural-heading-level heading))
              (name (gmacs--procedural-heading-name heading)))
          (when (and (integerp pos) (>= pos (point-min)) (<= pos (point-max)))
            (goto-char pos)
            (let ((bol (pos-bol)))
              (when (and (>= bol beg) (< bol end)
                         (not (gmacs--procedural-blank-p
                               bol (min end (pos-eol)))))
                (let ((lvl (if (and (integerp level) (> level 0)) level 1))
                      (old (gethash bol table)))
                  (puthash bol (cons (if old (min (car old) lvl) lvl)
                                     (or (cdr old) name))
                           table))))))))
    (maphash (lambda (bol entry) (push (cons bol entry) result)) table)
    (sort result (lambda (a b) (< (car a) (car b))))))

(defun gmacs--procedural-body (beg end parent-id code)
  "Return the body nodes covering BEG to END under PARENT-ID, as a list.
When CODE is non-nil the range is source code and becomes one code node
whose language is CODE (a string, or `:null'), so indentation and line
breaks survive; a blank range yields nothing.  Otherwise the range is
split into paragraphs, lines and fenced blocks by
`gmacs--procedural-blocks'."
  (cond
   ((>= beg end) nil)
   ((not code) (gmacs--procedural-blocks beg end parent-id))
   ((gmacs--procedural-blank-p beg end) nil)
   (t (list (gmacs--procedural-code-block beg end
                                          (and (stringp code) code)
                                          parent-id)))))

(defun gmacs--procedural-outline-view (beg end headings &optional code)
  "Return a document node for BEG to END organised under HEADINGS.
HEADINGS is a list of (POS . LEVEL) or (POS LEVEL . NAME).  Text
before the first heading stays at document level; each heading opens a
section holding the body up to the next heading, and deeper headings
nest inside shallower ones.

A section's title is its heading's name or words (see
`gmacs--procedural-heading-parts'); the text before the title, when
there is any, becomes a line node placed just before the section, and
the rest of the heading line after the title (Org tags, a Lisp
arglist) opens the body.  Titles,
markers and bodies together therefore account for every character, in
document order.  CODE, when non-nil, makes every body a code node in
that language (see `gmacs--procedural-body')."
  (let* ((marks (gmacs--procedural-normalize-headings headings beg end))
         ;; Each frame is (LEVEL ID BOL TITLE COLLAPSED . CHILDREN-REVERSED).
         (root (list 0 gmacs-root-id beg nil nil))
         (stack (list root)))
    (cl-labels
        ((frame-children (frame) (nthcdr 5 frame))
         (add-child (frame node)
           (setcdr (nthcdr 4 frame) (cons node (frame-children frame))))
         (close-frame (frame)
           (gmacs-node-section
            :id (nth 1 frame) :pos (nth 2 frame) :level (nth 0 frame)
            :title (nth 3 frame) :collapsed (nth 4 frame)
            :children (vconcat (reverse (frame-children frame)))))
         (pop-until (level)
           (while (and (cdr stack) (>= (car (car stack)) level))
             (let ((frame (pop stack)))
               (add-child (car stack) (close-frame frame))))))
      (let ((first (car (car marks))))
        (dolist (node (gmacs--procedural-body beg (if first (max beg first) end)
                                              gmacs-root-id code))
          (add-child root node)))
      (while marks
        (let* ((mark (pop marks))
               (bol (car mark))
               (level (gmacs--procedural-heading-level mark))
               (eol (save-excursion (goto-char bol)
                                    (min end (pos-eol))))
               (next (if marks (car (car marks)) end))
               (parts (gmacs--procedural-heading-parts
                       bol end (gmacs--procedural-heading-name mark)))
               (title-start (nth 0 parts))
               (title-end (nth 1 parts))
               (title (nth 2 parts)))
          (pop-until level)
          (let* ((parent (car stack))
                 (id (gmacs-make-id (nth 1 parent)
                                    (if (string-empty-p title)
                                        (gmacs-pos-key bol)
                                      title)))
                 (frame (list level id bol title
                              (gmacs--procedural-collapsed-p eol))))
            (unless (gmacs--procedural-blank-p bol title-start)
              (let ((marker-id (gmacs-make-id (nth 1 parent) (gmacs-pos-key bol))))
                (add-child parent
                           (gmacs-node-line
                            :id marker-id :pos bol
                            :spans (gmacs-spans-in-region bol title-start
                                                          marker-id)))))
            ;; The rest of the heading line, after the title, opens the
            ;; body: Org tags, a Lisp arglist, a Python signature.
            (dolist (node (if (gmacs--procedural-blank-p title-end eol)
                              (gmacs--procedural-body (min next (1+ eol)) next
                                                      id code)
                            (gmacs--procedural-body title-end next id code)))
              (add-child frame node))
            (push frame stack))))
      (pop-until 1)
      (gmacs-node-document :id gmacs-root-id :pos beg
                           :children (vconcat (reverse (frame-children root)))))))

;;;; Step 1: tabulated lists

(defun gmacs--procedural-proced-label (key)
  "Return the column label proced uses for the attribute KEY."
  (or (and (boundp 'proced-grammar-alist)
           (let ((grammar (assq key proced-grammar-alist)))
             (and (stringp (nth 1 grammar))
                  (substring-no-properties (nth 1 grammar)))))
      (capitalize (format "%s" key))))

(defun gmacs--procedural-table-source ()
  "Return (PROPERTY LABELER INITIAL-KEYS) for the current buffer, or nil.
PROPERTY is the text property that names each cell's column, LABELER a
function from that property's value to a column label, and INITIAL-KEYS
the declared column order, if the mode declares one.

`tabulated-list-mode' and its derivatives declare their columns in
`tabulated-list-format' and mark every printed cell with
`tabulated-list-column-name'.  `proced' declares its columns in
`proced-grammar-alist' and marks every field with `proced-key'."
  (cond
   ((or (gmacs--procedural-mode-p '(tabulated-list-mode))
        (and (local-variable-p 'tabulated-list-format)
             (vectorp tabulated-list-format)
             (> (length tabulated-list-format) 0)))
    (list 'tabulated-list-column-name
          (lambda (value) (if (stringp value) (substring-no-properties value)
                            (format "%s" value)))
          (and (boundp 'tabulated-list-format)
               (vectorp tabulated-list-format)
               (delq nil (mapcar (lambda (column)
                                   (and (consp column) (stringp (car column))
                                        (substring-no-properties (car column))))
                                 tabulated-list-format)))))
   ((gmacs--procedural-mode-p '(proced-mode))
    (list 'proced-key #'gmacs--procedural-proced-label nil))
   (t nil)))

(defun gmacs--procedural-property-runs (bol eol property)
  "Return the runs of PROPERTY from BOL to EOL as (VALUE START END).
Adjacent runs whose values are `equal' are merged: a captured or copied
buffer has a distinct string object per interval, which
`next-single-property-change' would otherwise treat as a boundary."
  (let ((pos bol)
        (runs nil))
    (while (< pos eol)
      (let ((value (get-text-property pos property))
            (next (or (next-single-property-change pos property nil eol) eol)))
        (when (<= next pos) (setq next eol))
        (if (and runs (equal (car (car runs)) value))
            (setcar (cddr (car runs)) next)
          (push (list value pos next) runs))
        (setq pos next)))
    (nreverse runs)))

(defun gmacs--procedural-row-segments (bol eol property)
  "Return the cells of the line BOL..EOL as (KEY START END), or nil.
Unkeyed text, such as padding, joins the keyed cell before it; text
before the first keyed cell joins the first.  Returns nil when the line
has no keyed text at all, so it is not a row."
  (let ((segments nil)
        (pending nil))
    (dolist (run (gmacs--procedural-property-runs bol eol property))
      (cond
       ((car run)
        (push (list (car run) (or pending (nth 1 run)) (nth 2 run)) segments)
        (setq pending nil))
       (segments (setcar (cddr (car segments)) (nth 2 run)))
       (t (setq pending (or pending (nth 1 run))))))
    (when segments
      ;; Trailing unkeyed text after the last cell joins it.
      (setcar (cddr (car segments)) eol))
    (nreverse segments)))

(defun gmacs--procedural-parse-date (text)
  "Return TEXT, an ISO 8601 date or date-time, as Unix seconds, or nil."
  (when (string-match gmacs--procedural-date-regexp text)
    (condition-case nil
        (let ((year (string-to-number (match-string 1 text)))
              (month (string-to-number (match-string 2 text)))
              (day (string-to-number (match-string 3 text)))
              (hour (string-to-number (or (match-string 4 text) "0")))
              (minute (string-to-number (or (match-string 5 text) "0")))
              (second (string-to-number (or (match-string 6 text) "0"))))
          (and (<= 1 month 12) (<= 1 day 31) (<= hour 23) (<= minute 59)
               (<= second 60)
               (floor (float-time
                       (encode-time (list second minute hour day month year
                                          nil -1 nil))))))
      (error nil))))

(defun gmacs--procedural-duration (text)
  "Return TEXT, a duration such as \"05:04:00\" or \"1-02:03:04\", in seconds.
Returns nil when TEXT is not a [[DD-]HH:]MM:SS duration, the shape ps,
proced and most process listings print elapsed and CPU time in."
  (when (string-match gmacs--procedural-duration-regexp text)
    (let ((days (match-string 1 text))
          (hours (match-string 2 text))
          (minutes (string-to-number (match-string 3 text)))
          (seconds (string-to-number (match-string 4 text))))
      (+ (* 86400 (if days (string-to-number days) 0))
         (* 3600 (if hours (string-to-number hours) 0))
         (* 60 minutes)
         seconds))))

(defun gmacs--procedural-number-p (text)
  "Return non-nil when TEXT is a plain number or a duration."
  (or (string-match-p gmacs--procedural-number-regexp text)
      (and (gmacs--procedural-duration text) t)))

(defun gmacs--procedural-parse-number (text)
  "Return the number TEXT denotes, or `:null' when JSON cannot carry it.
A plain number ignores thousands separators; a duration is in seconds.
A cell of hundreds of digits parses to an infinite float or a bignum,
which `gmacs-json-encode' refuses, so it becomes `:null' instead: the
cell's text still shows it, and the model still serialises."
  (let ((number (or (gmacs--procedural-duration text)
                    (string-to-number (replace-regexp-in-string "," "" text t t)))))
    (cond
     ((and (floatp number)
           (or (isnan number) (= number 1.0e+INF) (= number -1.0e+INF)))
      :null)
     ((and (integerp number) (not (fixnump number))) :null)
     (t number))))

(defun gmacs--procedural-column-type (cells index)
  "Return the column type of column INDEX over the list of cell vectors CELLS.
\"number\" or \"date\" when every non-empty cell parses as one and at
least one does; \"text\" otherwise."
  (let ((numbers t) (dates t) (seen nil))
    (dolist (row cells)
      (let ((text (aref row index)))
        (unless (string-empty-p text)
          (setq seen t)
          (unless (gmacs--procedural-number-p text) (setq numbers nil))
          (unless (and dates (gmacs--procedural-parse-date text))
            (setq dates nil)))))
    (cond ((not seen) "text")
          (numbers "number")
          (dates "date")
          (t "text"))))

(defun gmacs--procedural-column-keys (names labels)
  "Return a list of unique column keys for the columns NAMES and LABELS.
NAMES are the values the mode marks its cells with: a symbol such as
proced's `pcpu' is the column's own identifier and becomes the key; a
string name, as `tabulated-list-mode' uses, is the label itself."
  (let ((seen (make-hash-table :test 'equal))
        (keys nil)
        (index 0))
    (cl-loop
     for name in names
     for label in labels
     do
      (let* ((source (if (and name (symbolp name)) (symbol-name name) label))
             (base (if (string-empty-p (string-trim source))
                       (format "c%d" index)
                     (gmacs-id-sanitize source)))
             (key base)
             (n 2))
        (while (gethash key seen)
          (setq key (format "%s-%d" base n)
                n (1+ n)))
        (puthash key t seen)
        (push key keys)
        (setq index (1+ index))))
    (nreverse keys)))

(defun gmacs--procedural-row-cells (segments column-index width)
  "Return the cell strings of a row from SEGMENTS as a vector of WIDTH.
COLUMN-INDEX maps a segment key to its column.  A segment that is out
of column order, repeats a column, or abuts the previous one with no
whitespace between them is appended to the previous cell instead, so
the cells joined by tabs always reproduce the line modulo whitespace."
  (let ((cells (make-vector width ""))
        (last -1)
        (previous-end nil))
    (dolist (segment segments)
      (let* ((start (nth 1 segment))
             (end (nth 2 segment))
             (text (buffer-substring-no-properties start end))
             (index (gethash (nth 0 segment) column-index))
             (glued (and previous-end
                         (> start (point-min))
                         (< start (point-max))
                         (not (gmacs--procedural-whitespace-p
                               (char-before start)))
                         (not (gmacs--procedural-whitespace-p
                               (char-after start))))))
        (if (or (< last 0) (and (integerp index) (> index last) (not glued)))
            (let ((target (if (and (integerp index) (> index last)) index 0)))
              (aset cells target text)
              (setq last target))
          (aset cells last (concat (aref cells last) text)))
        (setq previous-end end)))
    (dotimes (i width)
      (aset cells i (string-trim (aref cells i))))
    cells))

(defun gmacs--procedural-table-node (rows parent-id labeler initial-keys)
  "Return a table node for ROWS under PARENT-ID.
ROWS is a list of (BOL . SEGMENTS) in buffer order.  LABELER maps a
key to its column label, and INITIAL-KEYS gives the declared column
order, to which keys seen only in the rows are appended."
  (let ((keys (copy-sequence initial-keys))
        (column-index (make-hash-table :test 'equal)))
    (dolist (row rows)
      (dolist (segment (cdr row))
        (unless (member (car segment) keys)
          (setq keys (append keys (list (car segment)))))))
    (let ((index 0))
      (dolist (key keys)
        (puthash key index column-index)
        (setq index (1+ index))))
    (let* ((width (max 1 (length keys)))
           (labels (if keys (mapcar labeler keys) (list "")))
           (cells (mapcar (lambda (row)
                            (gmacs--procedural-row-cells (cdr row) column-index
                                                         width))
                          rows))
           (types (let ((result nil))
                    (dotimes (i width)
                      (push (gmacs--procedural-column-type cells i) result))
                    (nreverse result)))
           (first-text (cl-position "text" types :test #'equal))
           (table-pos (if rows (car (car rows)) (point)))
           (table-id (gmacs-make-id parent-id "tbl"))
           (row-index 0)
           (row-nodes nil))
      (cl-mapc
       (lambda (row row-cells)
         (let* ((key-text (and first-text (aref row-cells first-text)))
                (key (if (and key-text (not (string-empty-p key-text)))
                         key-text
                       (format "r%d" row-index)))
                (values (let ((result nil))
                          (dotimes (i width)
                            (let ((text (aref row-cells i))
                                  (type (nth i types)))
                              (push (cond
                                     ((string-empty-p text) :null)
                                     ((equal type "number")
                                      (gmacs--procedural-parse-number text))
                                     ((equal type "date")
                                      (or (gmacs--procedural-parse-date text) :null))
                                     (t :null))
                                    result)))
                          (vconcat (nreverse result)))))
           (push (gmacs-row :id (gmacs-make-id table-id key)
                            :pos (car row)
                            :cells row-cells
                            :values values)
                 row-nodes)
           (setq row-index (1+ row-index))))
       rows cells)
      (gmacs-node-table
       :id table-id :pos table-pos :sortable t
       :columns (vconcat (cl-mapcar (lambda (key label type)
                                      (ignore key)
                                      (gmacs-column :key key :label label :type type))
                                    (gmacs--procedural-column-keys
                                     (or keys (list nil)) labels)
                                    labels types))
       :rows (vconcat (nreverse row-nodes))))))

(defun gmacs-procedural-step-tabulated (buffer region)
  "Cascade step 1: read the columns a tabulated mode declared.
BUFFER is a buffer or buffer name and REGION a (:start N :end N
:bufferEnd N) plist.  Returns an extraction result of category
\"table\" with confidence 1.0, or nil when BUFFER declares no columns.

`tabulated-list-mode' derivatives (the package list, the buffer list,
bookmark lists and a long tail of third-party modes) and `proced' mark
every printed cell with the column it belongs to, so a sortable table
comes out with no guessing.  Only whole lines inside REGION become
rows; a line cut by the region's edge, or any line that is not a row,
is kept as a line node so no text is lost."
  (gmacs--procedural-with-buffer buffer
    (let ((source (gmacs--procedural-table-source)))
      (when source
        (let* ((bounds (gmacs--procedural-bounds region))
               (beg (car bounds))
               (end (cdr bounds))
               (property (nth 0 source))
               (labeler (nth 1 source))
               (initial (nth 2 source))
               (children nil)
               (rows nil)
               (loose-start nil)
               (row-count 0))
          (cl-flet ((flush-loose (upto)
                      (when loose-start
                        (setq children (nconc (nreverse (gmacs--procedural-lines
                                                         loose-start upto
                                                         gmacs-root-id))
                                              children))
                        (setq loose-start nil)))
                    (flush-rows ()
                      (when rows
                        (push (gmacs--procedural-table-node
                               (nreverse rows) gmacs-root-id labeler initial)
                              children)
                        (setq rows nil))))
            (goto-char beg)
            (while (< (point) end)
              (let* ((bol (point))
                     (line-start (pos-bol))
                     (line-end (pos-eol))
                     (eol (min end line-end))
                     (segments (and (= line-start bol) (<= line-end end)
                                    (gmacs--procedural-row-segments
                                     bol eol property))))
                (cond
                 (segments
                  (flush-loose (max beg (1- bol)))
                  (push (cons bol segments) rows)
                  (setq row-count (1+ row-count)))
                 ((and rows (gmacs--procedural-blank-p bol eol)) nil)
                 (t
                  (flush-rows)
                  (unless loose-start (setq loose-start bol))))
                (goto-char (min end (1+ eol)))
                (when (<= (point) bol) (goto-char end))))
            (flush-rows)
            (flush-loose end))
          (when (or (> row-count 0) (eq property 'tabulated-list-column-name))
            (when (zerop row-count)
              ;; An empty listing is still a table: show its declared columns.
              (goto-char beg)
              (setq children
                    (append children
                            (list (gmacs--procedural-table-node
                                   nil gmacs-root-id labeler initial)))))
            (gmacs--procedural-result
             (gmacs--procedural-document beg (nreverse children))
             "table" 1.0)))))))

;;;; Step 2: comint and terminals

(defun gmacs--procedural-prompt-at-p (pos)
  "Return non-nil when buffer position POS is part of a prompt."
  (or (eq (get-char-property pos 'field) 'prompt)
      (cl-some (lambda (face) (memq face gmacs--procedural-prompt-faces))
               (gmacs-faces-at pos))))

(defun gmacs--procedural-prompt-lines (beg end)
  "Return the sorted line starts, within BEG..END, of lines holding a prompt.
Prompts are read from what the mode declared: prompt faces and fields,
`comint-last-prompt', and `comint-prompt-regexp' only when the user set
`comint-use-prompt-regexp', because otherwise that regexp is a guess
comint itself does not trust."
  (let ((starts nil)
        (pos beg))
    (cl-flet ((add (p)
                (when (and (integerp p) (>= p beg) (< p end))
                  (save-excursion
                    (goto-char p)
                    (let ((bol (pos-bol)))
                      (when (>= bol beg) (cl-pushnew bol starts)))))))
      (while (< pos end)
        (let ((next (or (next-char-property-change pos end) end)))
          (when (gmacs--procedural-prompt-at-p pos) (add pos))
          (setq pos (if (> next pos) next end))))
      (when (and (local-variable-p 'comint-last-prompt)
                 (consp comint-last-prompt))
        (let ((start (car comint-last-prompt)))
          (add (if (markerp start) (marker-position start) start))))
      (when (and (bound-and-true-p comint-use-prompt-regexp)
                 (stringp (bound-and-true-p comint-prompt-regexp)))
        (save-excursion
          (goto-char beg)
          (while (< (point) end)
            (when (condition-case nil (looking-at-p comint-prompt-regexp)
                    (error nil))
              (add (point)))
            (forward-line 1)
            (when (eobp) (goto-char end))))))
    (sort starts #'<)))

(defun gmacs--procedural-turn (chat-id start end role)
  "Return a ROLE turn under CHAT-ID covering START to END, or nil if empty."
  (when (< start end)
    (let ((id (gmacs-make-id chat-id (gmacs-pos-key start))))
      (gmacs-turn :id id :pos start :role role
                  :children (vconcat (gmacs--procedural-lines start end id))))))

(defun gmacs--procedural-chat-view (beg end prompts)
  "Return a document holding a chat for BEG to END split at PROMPTS.
PROMPTS is a sorted list of line starts.  Each prompt line is a user
turn; the output from the line after it up to the next prompt is an
assistant turn; output before the first prompt is an assistant turn."
  (let* ((chat-id (gmacs-make-id gmacs-root-id "chat"))
         (turns nil)
         (cursor beg))
    (while prompts
      (let* ((bol (pop prompts))
             (eol (save-excursion (goto-char bol) (min end (pos-eol))))
             (next (or (car prompts) end)))
        (when (> bol cursor)
          (push (gmacs--procedural-turn chat-id cursor (max cursor (1- bol))
                                        "assistant")
                turns))
        (push (gmacs--procedural-turn chat-id bol eol "user") turns)
        (push (gmacs--procedural-turn chat-id (min next (1+ eol))
                                      (if (and prompts (> next (1+ eol)))
                                          (1- next)
                                        next)
                                      "assistant")
              turns)
        (setq cursor next)))
    (when (< cursor end)
      (push (gmacs--procedural-turn chat-id cursor end "assistant") turns))
    (gmacs--procedural-document
     beg (list (gmacs-node-chat :id chat-id :pos beg
                                :turns (vconcat (delq nil (nreverse turns))))))))

(defun gmacs--procedural-comint-p ()
  "Return non-nil when the current buffer is a comint stream or a terminal."
  (or (gmacs--procedural-mode-p gmacs--procedural-terminal-modes)
      (and (let ((process (get-buffer-process (current-buffer))))
             (and process (process-live-p process)))
           (or (gmacs--procedural-mode-p '(comint-mode))
               (local-variable-p 'comint-prompt-regexp)
               (and (local-variable-p 'comint-last-prompt)
                    comint-last-prompt)))))

(defun gmacs-procedural-step-comint (buffer region)
  "Cascade step 2: a live process with prompts reads as a conversation.
BUFFER is a buffer or buffer name and REGION a (:start N :end N
:bufferEnd N) plist.  Returns nil unless BUFFER has a live process and
is a comint buffer (or declares comint prompts), or is a terminal or
shell mode.  When prompts are found the result is category \"chat\"
with confidence 0.75: each prompt line is a user turn and the output
after it an assistant turn.  With no prompt in REGION the result is the
\"line\" stream DESIGN.org section 5 allows for this step, also 0.75."
  (gmacs--procedural-with-buffer buffer
    (when (gmacs--procedural-comint-p)
      (let* ((bounds (gmacs--procedural-bounds region))
             (beg (car bounds))
             (end (cdr bounds))
             (prompts (gmacs--procedural-prompt-lines beg end)))
        (if prompts
            (gmacs--procedural-result
             (gmacs--procedural-chat-view beg end prompts) "chat" 0.75)
          (gmacs--procedural-result
           (gmacs--procedural-document
            beg (gmacs--procedural-lines beg end gmacs-root-id))
           "line" 0.75))))))

;;;; Step 3: imenu

(cl-defstruct (gmacs--procedural-imenu-entry
               (:constructor gmacs--procedural-imenu-entry-create)
               (:copier nil))
  "One buffer's cached imenu index.
TICK is the buffer's `buffer-chars-modified-tick' and MODE its
`major-mode' when INDEX was computed.  INDEX is the symbol `failed'
when imenu timed out or signalled.  ELAPSED is the wall-clock seconds
the computation took and STAMP the `float-time' it finished at; SLOW is
non-nil when ELAPSED ran past `gmacs-imenu-timeout'."
  tick mode index elapsed stamp slow)

(defvar gmacs--procedural-imenu-cache
  (make-hash-table :test 'eq :weakness 'key)
  "Cache of imenu indexes, keyed weakly by buffer.
Each value is a `gmacs--procedural-imenu-entry'.  A failed index is not
retried until the buffer changes, and a slow one not until its back-off
has passed (see `gmacs-procedural-imenu-index').  Weak keys let killed
buffers fall out with no hook.")

(defvar gmacs--procedural-imenu-flat-cache
  (make-hash-table :test 'eq :weakness 'key)
  "Cache of flattened imenu headings, keyed weakly by buffer.
Each value is (INDEX . VECTOR): VECTOR is INDEX's headings sorted by
position, as `gmacs--procedural-imenu-flatten' builds it, so that a
render with an unchanged index walks only the headings in its region.")

(defun gmacs--procedural-imenu-timeout ()
  "Return `gmacs-imenu-timeout' as a positive number of seconds."
  (let ((timeout (gmacs--procedural-setting 'gmacs-imenu-timeout 0.5)))
    (if (and (numberp timeout) (> timeout 0)) timeout 0.5)))

(defun gmacs--procedural-imenu-clean (index)
  "Return INDEX without imenu's \"*Rescan*\" pseudo-entry."
  (let ((rescan (and (boundp 'imenu--rescan-item) (car-safe imenu--rescan-item))))
    (cl-remove-if (lambda (item)
                    (or (not (consp item))
                        (and rescan (equal (car item) rescan))))
                  index)))

(defun gmacs--procedural-imenu-compute ()
  "Compute the current buffer's imenu index under the timeout.
Returns the index, nil when imenu found nothing, or the symbol `failed'
when the index function timed out or signalled."
  (let ((timeout (gmacs--procedural-imenu-timeout)))
    (condition-case err
        (let ((timed-out nil)
              (index nil))
          (setq index
                (with-timeout (timeout
                               (setq timed-out t)
                               nil)
                  (save-excursion
                    (save-restriction
                      (widen)
                      (save-match-data
                        (funcall imenu-create-index-function))))))
          (cond
           (timed-out
            (gmacs-log 'info "imenu timed out in %s after %ss; degrading"
                       (buffer-name) timeout)
            'failed)
           ((listp index) (gmacs--procedural-imenu-clean index))
           (t 'failed)))
      (error
       (gmacs-log 'debug "imenu unavailable in %s: %s" (buffer-name)
                  (error-message-string err))
       'failed))))

(defun gmacs--procedural-imenu-backing-off-p (entry now)
  "Return non-nil when ENTRY's buffer is slow and must not rescan at NOW.
The wait is `gmacs--procedural-imenu-backoff-factor' times the slow
rescan's duration, clamped to `gmacs--procedural-imenu-backoff-range'."
  (and (gmacs--procedural-imenu-entry-slow entry)
       (let* ((elapsed (or (gmacs--procedural-imenu-entry-elapsed entry) 0))
              (stamp (or (gmacs--procedural-imenu-entry-stamp entry) 0))
              (wait (min (cdr gmacs--procedural-imenu-backoff-range)
                         (max (car gmacs--procedural-imenu-backoff-range)
                              (* gmacs--procedural-imenu-backoff-factor
                                 elapsed)))))
         (< (- now stamp) wait))))

(defun gmacs--procedural-imenu-serve (entry existing)
  "Return the index ENTRY holds, or EXISTING when ENTRY's index failed."
  (let ((index (gmacs--procedural-imenu-entry-index entry)))
    (if (eq index 'failed) existing index)))

(defun gmacs-procedural-imenu-index (buffer)
  "Return BUFFER's imenu index alist, or nil.
The index function runs inside `with-timeout' (`gmacs-imenu-timeout',
default 0.5 seconds) and the result is cached keyed by BUFFER and its
`buffer-chars-modified-tick', because some modes rescan the whole buffer
to build an index and the cascade must degrade rather than hang.

`with-timeout' only fires when the index function yields, and Org's and
Lisp's never do, so wall-clock time is the real budget.  Every rescan
is timed; one that ran past the timeout marks BUFFER slow, and for a
back-off proportional to its duration (half a minute to ten minutes)
edits do not trigger another rescan: the last index is served instead,
its markers still tracking the text.  A buffer larger than
`gmacs--procedural-imenu-max-buffer-size' is never rescanned.

When the index function fails, times out, or BUFFER is too large to
rescan, the index imenu itself last computed for BUFFER is used, if
any.  When imenu already holds an index for BUFFER and a fresh one is
computed, imenu's copy is replaced by it, exactly as an imenu rescan
would, so index functions that recycle their markers (Org's does) leave
imenu consistent.  Never signals."
  (condition-case err
      (gmacs--procedural-with-buffer buffer
        (let* ((tick (buffer-chars-modified-tick))
               (now (float-time))
               (entry (let ((cached (gethash (current-buffer)
                                             gmacs--procedural-imenu-cache)))
                        (and cached
                             (eq (gmacs--procedural-imenu-entry-mode cached)
                                 major-mode)
                             cached)))
               (existing (and (local-variable-p 'imenu--index-alist)
                              (gmacs--procedural-imenu-clean imenu--index-alist))))
          (cond
           ((and entry (eql (gmacs--procedural-imenu-entry-tick entry) tick))
            (gmacs--procedural-imenu-serve entry existing))
           ((and entry (gmacs--procedural-imenu-backing-off-p entry now))
            ;; The tick is left stale so the next render after the
            ;; back-off rescans.
            (gmacs--procedural-imenu-serve entry existing))
           (t
            (let* ((computable (and (<= (buffer-size)
                                        gmacs--procedural-imenu-max-buffer-size)
                                    (functionp imenu-create-index-function)))
                   (index (if computable (gmacs--procedural-imenu-compute) 'failed))
                   (finished (float-time))
                   (elapsed (if computable (- finished now) 0.0))
                   (slow (>= elapsed (gmacs--procedural-imenu-timeout))))
              (when slow
                (gmacs-log 'info "imenu took %.2fs in %s; not rescanning it on every edit"
                           elapsed (buffer-name)))
              (puthash (current-buffer)
                       (gmacs--procedural-imenu-entry-create
                        :tick tick :mode major-mode :index index
                        :elapsed elapsed :stamp finished :slow slow)
                       gmacs--procedural-imenu-cache)
              (cond
               ((eq index 'failed) existing)
               (t
                (when (and index existing)
                  (setq imenu--index-alist index))
                (or index existing))))))))
    (error
     (gmacs-log 'warn "Reading the imenu index failed: %s"
                (error-message-string err))
     nil)))

(defun gmacs-procedural-clear-cache (&optional buffer)
  "Forget cached imenu indexes and return t.
With BUFFER, a buffer or buffer name, forget only that buffer's index;
otherwise forget every buffer's."
  (if buffer
      (let ((buf (cond ((bufferp buffer) buffer)
                       ((stringp buffer) (get-buffer buffer)))))
        (when buf
          (remhash buf gmacs--procedural-imenu-cache)
          (remhash buf gmacs--procedural-imenu-flat-cache)))
    (clrhash gmacs--procedural-imenu-cache)
    (clrhash gmacs--procedural-imenu-flat-cache))
  t)

(defun gmacs--procedural-imenu-position (value)
  "Return the buffer position imenu VALUE designates, or nil."
  (cond
   ((integerp value) value)
   ((markerp value) (and (eq (marker-buffer value) (current-buffer))
                         (marker-position value)))
   ((overlayp value) (and (eq (overlay-buffer value) (current-buffer))
                          (overlay-start value)))
   ((and (consp value) (not (functionp value)))
    ;; A special item (POSITION FUNCTION ARGS...).
    (gmacs--procedural-imenu-position (car value)))
   (t nil)))

(defun gmacs--procedural-imenu-name (name)
  "Return NAME, an imenu entry name, as a plain string, or nil."
  (and (stringp name)
       (let ((plain (string-trim (substring-no-properties name))))
         (and (not (string-empty-p plain)) plain))))

(defun gmacs--procedural-imenu-headings (index)
  "Return the headings in the imenu INDEX as (VALUE LEVEL . NAME).
VALUE is the marker, overlay or integer imenu recorded, kept unresolved
so that a marker still tracks its heading after edits; NAME is the
entry's name.  Nesting depth gives the level.  A submenu contributes its
own heading when its title carries a position (Org attaches the
heading's marker to the title as `org-imenu-marker'), and an entry whose name
is a starred pseudo-label such as Python's \"*class definition*\" stands
for its submenu at the submenu's level."
  (let ((headings nil))
    (cl-labels
        ((walk (items depth)
           (dolist (item items)
             (when (consp item)
               (if (imenu--subalist-p item)
                   (let* ((name (car item))
                          (value (and (stringp name) (> (length name) 0)
                                      (get-text-property 0 'org-imenu-marker
                                                         name))))
                     (when (gmacs--procedural-imenu-position value)
                       (push (cons value (cons depth
                                               (gmacs--procedural-imenu-name name)))
                             headings))
                     (when (< depth 16)
                       (walk (cdr item) (1+ depth))))
                 (let ((value (cdr item))
                       (name (car item)))
                   (when (gmacs--procedural-imenu-position value)
                     (push (cons value
                                 (cons (if (and (stringp name) (> depth 1)
                                                (string-match-p "\\`\\*.*\\*\\'"
                                                                name))
                                           (1- depth)
                                         depth)
                                       (gmacs--procedural-imenu-name name)))
                           headings))))))))
      (walk index 1))
    (nreverse headings)))

(defun gmacs--procedural-imenu-flatten (index)
  "Return the headings of the imenu INDEX as a vector sorted by position.
Each element is (VALUE LEVEL . NAME) as `gmacs--procedural-imenu-headings'
returns it.  Markers keep their relative order as the text changes, so
the vector stays sorted for as long as the index is served."
  (let ((headings (mapcar (lambda (heading)
                            (cons (gmacs--procedural-imenu-position (car heading))
                                  heading))
                          (gmacs--procedural-imenu-headings index))))
    (vconcat (mapcar #'cdr (sort headings (lambda (a b) (< (car a) (car b))))))))

(defun gmacs--procedural-imenu-flat (index)
  "Return the sorted heading vector for INDEX, the current buffer's index.
The vector is cached per buffer and rebuilt only when INDEX is a
different object from the one it was built from."
  (let ((cached (gethash (current-buffer) gmacs--procedural-imenu-flat-cache)))
    (if (and cached (eq (car cached) index))
        (cdr cached)
      (let ((flat (gmacs--procedural-imenu-flatten index)))
        (puthash (current-buffer) (cons index flat)
                 gmacs--procedural-imenu-flat-cache)
        flat))))

(defun gmacs--procedural-imenu-region-headings (flat beg end)
  "Return the headings of the sorted vector FLAT whose lines are in BEG..END.
The result is a list of (POS LEVEL . NAME) with POS an integer.  A
binary search finds the first heading at or after BEG, so the cost is
the number of headings in the region, not in the buffer."
  (let* ((count (length flat))
         (limit (save-excursion (goto-char end) (pos-eol)))
         (lo 0)
         (hi count)
         (headings nil))
    (cl-flet ((pos-at (i) (or (gmacs--procedural-imenu-position
                               (car (aref flat i)))
                              0)))
      (while (< lo hi)
        (let ((mid (/ (+ lo hi) 2)))
          (if (< (pos-at mid) beg)
              (setq lo (1+ mid))
            (setq hi mid))))
      (while (and (< lo count) (<= (pos-at lo) limit))
        (let ((heading (aref flat lo)))
          (push (cons (pos-at lo) (cdr heading)) headings))
        (setq lo (1+ lo))))
    (nreverse headings)))

(defun gmacs--procedural-outline-levels (headings)
  "Return HEADINGS with each level read from the mode's outline, if it has one.
HEADINGS is a list of (POS . LEVEL) or (POS LEVEL . NAME) whose levels
come from imenu nesting.  When the buffer has its own `outline-regexp'
and a heading's line matches it, the mode's `outline-level' decides that
heading's level instead: an index may be flat (the generic imenu
expressions list Org headings of every depth side by side) while the
outline the mode declares is not.  Callers pass only the headings of
the region, so this costs one regexp match per visible heading."
  (if (not (and (local-variable-p 'outline-regexp)
                (stringp outline-regexp)
                (not (string-empty-p outline-regexp))
                (functionp (bound-and-true-p outline-level))))
      headings
    (save-excursion
      (mapcar (lambda (heading)
                (let ((pos (car heading)))
                  (if (not (and (integerp pos) (<= (point-min) pos (point-max))))
                      heading
                    (goto-char pos)
                    (goto-char (pos-bol))
                    (let ((level (condition-case nil
                                     (and (looking-at outline-regexp)
                                          (funcall outline-level))
                                   (error nil))))
                      (if (and (integerp level) (> level 0))
                          (cons pos (cons level
                                          (gmacs--procedural-heading-name heading)))
                        heading)))))
              headings))))

(defun gmacs--procedural-body-code ()
  "Return the code language for outline bodies in this buffer, or nil.
Non-nil only in a `prog-mode' derivative, where section bodies are
source code: then the language string, or `:null' when it is unknown."
  (and (gmacs--procedural-mode-p '(prog-mode))
       (gmacs--procedural-language)))

(defun gmacs--procedural-outline-eligible-p ()
  "Return non-nil when steps 3 and 4 may read the buffer as an outline."
  (not (gmacs--procedural-mode-p
        (append gmacs--procedural-not-outline-modes
                gmacs--procedural-terminal-modes))))

(defun gmacs-procedural-step-imenu (buffer region)
  "Cascade step 3: the imenu index is the buffer's declared structure.
BUFFER is a buffer or buffer name and REGION a (:start N :end N
:bufferEnd N) plist.  Returns an extraction result of category
\"outline\" with confidence 0.80, or nil when BUFFER has no usable
index.  Patches and terminals are left to the steps made for them.

The index is read with `gmacs-procedural-imenu-index', so it is bounded
by `gmacs-imenu-timeout' and cached, and its headings are kept sorted by
position, so a render walks only the headings inside REGION.  Each one
opens a section titled by its imenu name; in a program each body is a
code node.  The region is claimed even when no heading falls inside it,
so the category of a document stays stable as the window scrolls."
  (gmacs--procedural-with-buffer buffer
    (when (gmacs--procedural-outline-eligible-p)
      (let* ((index (gmacs-procedural-imenu-index (current-buffer)))
             (flat (and index (gmacs--procedural-imenu-flat index))))
        (when (and flat (> (length flat) 0))
          (let* ((bounds (gmacs--procedural-bounds region))
                 (beg (car bounds))
                 (end (cdr bounds)))
            (gmacs--procedural-result
             (gmacs--procedural-outline-view
              beg end
              (gmacs--procedural-outline-levels
               (gmacs--procedural-imenu-region-headings flat beg end))
              (gmacs--procedural-body-code))
             "outline" 0.8)))))))

;;;; Step 4: outline

(defun gmacs--procedural-outline-regexp-headings (beg end)
  "Return the (POS . LEVEL) headings `outline-regexp' finds in BEG..END.
`outline-search-function' is used instead when the mode set one and no
regexp.  The level comes from the mode's own `outline-level'."
  (let ((headings nil)
        (regexp (and (boundp 'outline-regexp) (stringp outline-regexp)
                     (not (string-empty-p outline-regexp))
                     (concat "^\\(?:" outline-regexp "\\)")))
        (search (and (not (local-variable-p 'outline-regexp))
                     (functionp (bound-and-true-p outline-search-function))
                     outline-search-function)))
    (when (or regexp search)
      (save-excursion
        (goto-char beg)
        (unless (bolp) (forward-line 1))
        (while (< (point) end)
          (let ((bol (point)))
            (when (condition-case nil
                      (if search
                          (funcall search nil nil nil t)
                        (looking-at regexp))
                    (error nil))
              (let ((level (condition-case nil
                               (save-excursion
                                 (goto-char bol)
                                 (if (functionp (bound-and-true-p outline-level))
                                     (funcall outline-level)
                                   1))
                             (error 1))))
                (push (cons bol (if (and (integerp level) (> level 0)) level 1))
                      headings)))
            (goto-char bol)
            (forward-line 1)
            (when (<= (point) bol) (goto-char end))))))
    (nreverse headings)))

(defun gmacs--procedural-heading-face-level (faces)
  "Return the heading level FACES declare, or nil."
  (cl-some (lambda (face)
             (let ((name (symbol-name face)))
               (cond
                ((string-match gmacs--procedural-heading-face-regexp name)
                 (string-to-number (match-string 1 name)))
                ((memq face gmacs--procedural-heading-faces) 1)
                (t nil))))
           faces))

(defun gmacs--procedural-face-headings (beg end)
  "Return the (POS . LEVEL) headings that heading faces mark in BEG..END.
A line is a heading when the face on its first non-blank character is
a heading face: `org-level-N', `outline-N', `markdown-header-face-N',
`info-title-N', `shr-hN', `magit-section-heading' and kin.  This is how
modes that do not use `outline-regexp' still declare their headings."
  (let ((headings nil))
    (save-excursion
      (goto-char beg)
      (unless (bolp) (forward-line 1))
      (while (< (point) end)
        (let ((bol (point)))
          (skip-chars-forward " \t" (min end (pos-eol)))
          (when (and (< (point) end) (not (eolp)))
            (let ((level (gmacs--procedural-heading-face-level
                          (gmacs-faces-at (point)))))
              (when level (push (cons bol level) headings))))
          (goto-char bol)
          (forward-line 1)
          (when (<= (point) bol) (goto-char end)))))
    (nreverse headings)))

(defun gmacs-procedural-step-outline (buffer region)
  "Cascade step 4: outline headings the mode declared.
BUFFER is a buffer or buffer name and REGION a (:start N :end N
:bufferEnd N) plist.  Returns an extraction result of category
\"outline\" with confidence 0.70, or nil.

Claims an `outline-mode' derivative or a buffer with
`outline-minor-mode' on, whatever REGION holds, and otherwise a buffer
whose own `outline-regexp', or whose heading faces, mark at least one
heading inside REGION.  In a program each body is a code node.  Patches
and terminals are left to the steps made for them."
  (gmacs--procedural-with-buffer buffer
    (when (gmacs--procedural-outline-eligible-p)
      (let* ((bounds (gmacs--procedural-bounds region))
             (beg (car bounds))
             (end (cdr bounds))
             (declared (or (gmacs--procedural-mode-p '(outline-mode))
                           (bound-and-true-p outline-minor-mode)))
             (regexp-headings (and (or declared
                                       (local-variable-p 'outline-regexp)
                                       (local-variable-p 'outline-search-function))
                                   (gmacs--procedural-outline-regexp-headings
                                    beg end)))
             (headings (or regexp-headings
                           (gmacs--procedural-face-headings beg end))))
        (when (or declared headings)
          (gmacs--procedural-result
           (gmacs--procedural-outline-view beg end headings
                                           (gmacs--procedural-body-code))
           "outline" 0.7))))))

;;;; Step 5: code

(defun gmacs--procedural-language ()
  "Return the language string for the current buffer, or `:null'.
Defers to `gmacs-code-language' when gmacs-code.el is loaded, so both
modules name a language identically."
  (let ((delegated (and (fboundp 'gmacs-code-language)
                        (condition-case nil
                            (gmacs-code-language (current-buffer))
                          (error nil)))))
    (if (or (stringp delegated) (eq delegated :null))
        delegated
      (let* ((name (symbol-name major-mode))
             (stripped (replace-regexp-in-string
                        "\\(?:-ts\\)?-mode\\'" "" name t t)))
        (cond
         ((assoc stripped gmacs--procedural-language-alist)
          (cdr (assoc stripped gmacs--procedural-language-alist)))
         ((or (string-empty-p stripped) (equal stripped name)
              (member stripped '("fundamental" "prog" "text" "special")))
          :null)
         (t (downcase stripped)))))))

(defun gmacs--procedural-code-faced-p (beg end)
  "Return non-nil when code faces dominate the text from BEG to END."
  (let ((pos beg)
        (coded 0)
        (total 0))
    (while (< pos end)
      (let* ((next (or (next-char-property-change pos end) end))
             (next (if (> next pos) next end))
             (text (buffer-substring-no-properties pos next))
             (solid (- (length text)
                       (cl-count-if #'gmacs--procedural-whitespace-p text))))
        (setq total (+ total solid))
        (when (and (> solid 0)
                   (member (gmacs-face-class (gmacs-faces-at pos))
                           gmacs--procedural-code-face-classes))
          (setq coded (+ coded solid)))
        (setq pos next)))
    (and (>= coded gmacs--procedural-code-face-minimum)
         (> total 0)
         (>= (/ (float coded) total) gmacs--procedural-code-face-ratio))))

(defun gmacs--procedural-code-view (beg end language)
  "Return a document holding one LANGUAGE code node for BEG to END."
  (gmacs--procedural-document
   beg (and (< beg end)
            (list (gmacs--procedural-code-block beg end language
                                                gmacs-root-id)))))

(defun gmacs-procedural-step-prog (buffer region)
  "Cascade step 5: source code.
BUFFER is a buffer or buffer name and REGION a (:start N :end N
:bufferEnd N) plist.  Returns an extraction result of category \"code\"
with confidence 0.70 when BUFFER's mode derives from `prog-mode', or
when code faces (keywords, strings, comments, names) cover a quarter of
the region's text, as in `conf-mode' and other modes that fontify code
without deriving from `prog-mode'.  Returns nil otherwise.  The region
becomes one code node whose spans carry the font-lock faces."
  (gmacs--procedural-with-buffer buffer
    (let* ((bounds (gmacs--procedural-bounds region))
           (beg (car bounds))
           (end (cdr bounds)))
      (when (or (gmacs--procedural-mode-p '(prog-mode))
                (gmacs--procedural-code-faced-p beg end))
        (let ((language (gmacs--procedural-language)))
          (gmacs--procedural-result
           (gmacs--procedural-code-view beg end
                                        (if (stringp language) language nil))
           "code" 0.7))))))

;;;; Step 6: text shape

(defconst gmacs--procedural-log-line-regexp
  (concat "\\`[ \t]*\\[?\\(?:"
          ;; 2026-12-03 10:00:00, 2026-12-03T10:00:00Z, 2026/12/03 10:00
          "[0-9]\\{4\\}[-/][0-9][0-9][-/][0-9][0-9][T ]?[0-9][0-9]:[0-9][0-9]"
          ;; Dec  3 10:00:00 (syslog)
          "\\|[A-Z][a-z][a-z] [ 0-9]?[0-9] [0-9][0-9]:[0-9][0-9]:[0-9][0-9]"
          ;; 03/Dec/2026:10:00:00 (common log format, after the client)
          "\\|[^ \n]+ [^ \n]+ [^ \n]+ \\[[0-9][0-9]/[A-Z][a-z][a-z]/[0-9]\\{4\\}:"
          ;; 10:00:00 or 10:00:00.123
          "\\|[0-9][0-9]:[0-9][0-9]:[0-9][0-9]"
          ;; INFO, WARN, ERROR... as the first word
          "\\|\\(?:TRACE\\|DEBUG\\|INFO\\|NOTICE\\|WARN\\(?:ING\\)?\\|ERROR"
          "\\|FATAL\\|CRITICAL\\)\\b"
          "\\)")
  "Regexp matching a line that starts like a log entry.")

(defconst gmacs--procedural-hunk-regexp
  "\\`@@ -[0-9]+\\(?:,[0-9]+\\)? \\+[0-9]+\\(?:,[0-9]+\\)? @@"
  "Regexp matching a unified diff hunk header line.")

(defun gmacs--procedural-shape-lines (text)
  "Return at most `gmacs--procedural-shape-max-lines' lines of TEXT."
  (let ((lines (split-string text "\r?\n")))
    (if (> (length lines) gmacs--procedural-shape-max-lines)
        (cl-subseq lines 0 gmacs--procedural-shape-max-lines)
      lines)))

(defun gmacs--procedural-diff-shape-p (lines)
  "Return non-nil when LINES read as a unified diff."
  (let ((hunks 0) (headers 0) (previous nil))
    (dolist (line lines)
      (cond
       ((string-match-p gmacs--procedural-hunk-regexp line)
        (setq hunks (1+ hunks)))
       ((string-prefix-p "diff --git " line)
        (setq headers (1+ headers)))
       ((and previous (string-prefix-p "+++ " line)
             (string-prefix-p "--- " previous))
        (setq headers (1+ headers))))
      (setq previous line))
    (or (and (> hunks 0) (> headers 0))
        (>= hunks 2))))

(defun gmacs--procedural-json-document-p (text)
  "Return non-nil when TEXT, trimmed, is one whole JSON document."
  (let ((trimmed (string-trim text)))
    (and (> (length trimmed) 1)
         (memq (aref trimmed 0) '(?\{ ?\[))
         (condition-case nil
             (progn (gmacs-json-decode trimmed) t)
           (error nil)))))

(defun gmacs--procedural-json-fragment-p (text lines)
  "Return non-nil when TEXT, split into LINES, reads as part of a JSON document.
A region of a large JSON file is cut at its edges, so it does not
decode; it still opens with a brace or bracket and has at least two
\"key\": lines.  Only asked after Markdown has been ruled out."
  (let ((trimmed (string-trim text)))
    (and (> (length trimmed) 1)
         (memq (aref trimmed 0) '(?\{ ?\[))
         (>= (cl-count-if (lambda (line)
                            (string-match-p "\\`[ \t]*\"[^\"\n]*\"[ \t]*:" line))
                          lines)
             2))))

(defun gmacs--procedural-xml-declared-p (text)
  "Return non-nil when TEXT opens with an XML declaration or a doctype."
  (let ((trimmed (string-trim-left text)))
    (or (string-prefix-p "<?xml" trimmed)
        (let ((case-fold-search t))
          (string-prefix-p "<!doctype" trimmed)))))

(defun gmacs--procedural-xml-shape-p (text)
  "Return non-nil when TEXT opens with an element and holds three tags.
Only asked after Markdown has been ruled out, because a README often
opens with a centred HTML banner."
  (let ((trimmed (string-trim text)))
    (and (> (length trimmed) 2)
         (string-match-p "\\`<[A-Za-z][-A-Za-z0-9_:.]*[ \t\n>/]" trimmed)
         (let ((tags 0) (start 0))
           (while (and (< tags 3)
                       (string-match "</?[A-Za-z][-A-Za-z0-9_:.]*" trimmed start))
             (setq tags (1+ tags) start (match-end 0)))
           (>= tags 3)))))

(defun gmacs--procedural-markdown-shape-p (lines)
  "Return non-nil when LINES read as Markdown.
A lone \"# word\" line is as likely a shell or config comment, so a
heading only counts when it is not part of a run of #-lines, and one
heading needs a second Markdown signal: a fence, a link or a list."
  (let ((headings 0) (fences 0) (links 0) (items 0)
        (previous nil) (in-fence nil)
        (rest lines))
    (while rest
      (let ((line (car rest))
            (next (cadr rest)))
        (cond
         ((string-match-p "\\`[ \t]*\\(?:```\\|~~~\\)" line)
          (setq fences (1+ fences) in-fence (not in-fence)))
         (in-fence nil)
         ((and (string-match-p "\\`#\\{1,6\\}[ \t]+[^ \t\n]" line)
               (not (and previous (string-prefix-p "#" previous)))
               (not (and next (string-prefix-p "#" next))))
          (setq headings (1+ headings)))
         ((string-match-p "\\`[ \t]*\\(?:[-*+]\\|[0-9]+[.)]\\)[ \t]+[^ \t\n]" line)
          (setq items (1+ items))))
        (unless in-fence
          (when (string-match-p "\\[[^]\n]+\\]([^) \n]+)" line)
            (setq links (1+ links))))
        (setq previous line rest (cdr rest))))
    (or (>= headings 2)
        (and (= headings 1) (or (>= fences 2) (> links 0) (>= items 2)))
        (and (>= fences 2) (> links 0)))))

(defun gmacs--procedural-log-shape-p (lines)
  "Return non-nil when LINES read as a timestamped log."
  (let ((matched 0) (solid 0))
    (dolist (line lines)
      (unless (string-match-p "\\`[ \t]*\\'" line)
        (setq solid (1+ solid))
        (when (string-match-p gmacs--procedural-log-line-regexp line)
          (setq matched (1+ matched)))))
    (and (>= matched 2)
         (> solid 0)
         (or (>= (/ (float matched) solid) 0.5)
             (and (>= matched 5) (>= (/ (float matched) solid) 0.3))))))

(defun gmacs-procedural-detect-shape (text)
  "Return the shape of TEXT: `diff', `markdown', `json', `xml', `log' or `prose'.
Pure: it reads only TEXT, so step 6 of the cascade is testable with no
buffer.  The tests run from the most to the least conclusive: a unified
diff; TEXT that decodes whole as JSON; TEXT that opens with an XML
declaration or doctype; Markdown; then the weaker JSON and XML signals
(a cut-off JSON fragment, markup that merely opens with a tag), which
come after Markdown because a README may open with an HTML banner or
quote a JSON example; then a timestamped log.  `prose' is the answer
when nothing more specific fits, and for anything that is not a string."
  (if (not (stringp text))
      'prose
    (let* ((plain (substring-no-properties text))
           (lines (gmacs--procedural-shape-lines plain)))
      (cond
       ((gmacs--procedural-diff-shape-p lines) 'diff)
       ((gmacs--procedural-json-document-p plain) 'json)
       ((gmacs--procedural-xml-declared-p plain) 'xml)
       ((gmacs--procedural-markdown-shape-p lines) 'markdown)
       ((gmacs--procedural-json-fragment-p plain lines) 'json)
       ((gmacs--procedural-xml-shape-p plain) 'xml)
       ((gmacs--procedural-log-shape-p lines) 'log)
       (t 'prose)))))

(defun gmacs--procedural-markdown-headings (beg end)
  "Return the (POS . LEVEL) ATX headings in BEG..END, skipping fenced code."
  (let ((headings nil)
        (in-fence nil))
    (save-excursion
      (goto-char beg)
      (unless (bolp) (forward-line 1))
      (while (< (point) end)
        (let ((bol (point)))
          (cond
           ((looking-at-p "[ \t]*\\(?:```\\|~~~\\)")
            (setq in-fence (not in-fence)))
           ((and (not in-fence)
                 (looking-at "\\(#\\{1,6\\}\\)[ \t]+[^ \t\n]"))
            (push (cons bol (length (match-string 1))) headings)))
          (forward-line 1)
          (when (<= (point) bol) (goto-char end)))))
    (nreverse headings)))

;;;; Log lines

(defconst gmacs--procedural-log-stamp-regexp
  (concat "\\[?\\(?:"
          ;; 2026-12-03, 2026-12-03 10:00:00.123, 2026-12-03T10:00:00Z
          "[0-9]\\{4\\}[-/][0-9][0-9][-/][0-9][0-9]"
          "\\(?:[T ][0-9][0-9]:[0-9][0-9]\\(?::[0-9][0-9]\\(?:[.,][0-9]+\\)?\\)?"
          "\\(?:Z\\|[+-][0-9][0-9]:?[0-9][0-9]\\)?\\)?"
          ;; Dec  3 10:00:00 (syslog)
          "\\|[A-Z][a-z][a-z] [ 0-9]?[0-9] [0-9][0-9]:[0-9][0-9]:[0-9][0-9]"
          ;; 10:00:00 or 10:00:00.123
          "\\|[0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\(?:[.,][0-9]+\\)?"
          "\\)\\]?[ \t]*")
  "Regexp matching the timestamp that opens a log line, with its blanks.")

(defconst gmacs--procedural-log-level-regexp
  (concat "\\(?:TRACE\\|DEBUG\\|INFO\\|NOTICE\\|WARN\\(?:ING\\)?"
          "\\|ERROR\\|FATAL\\|CRITICAL\\)\\b")
  "Regexp matching the severity word of a log line.")

(defun gmacs--procedural-log-level-face (level)
  "Return the Gmacs face class for the log severity word LEVEL, or nil."
  (cond
   ((member level '("WARN" "WARNING")) "gmacs-face--warning")
   ((member level '("ERROR" "FATAL" "CRITICAL")) "gmacs-face--error")
   (t nil)))

(defun gmacs--procedural-log-spans (line)
  "Return the spans for the log LINE node, a line node from the harvester.
When the line opens with a timestamp or a severity word and the buffer
gave those characters no face of its own, they become their own spans:
the timestamp muted, a warning or error severity coloured.  The rest of
the line keeps its harvested spans.  Lines with faces already, or with
neither marker, keep their spans unchanged."
  (let* ((bol (gmacs-node-pos line))
         (spans (gmacs-node-get line :spans))
         (eol (+ bol (length (gmacs-node-text line))))
         (id (gmacs-node-id line)))
    (save-excursion
      (goto-char bol)
      (let* ((stamp-end (and (looking-at gmacs--procedural-log-stamp-regexp)
                             (> (match-end 0) bol)
                             (<= (match-end 0) eol)
                             (match-end 0)))
             (level-start (or stamp-end bol))
             (level-end (progn
                          (goto-char level-start)
                          (and (looking-at gmacs--procedural-log-level-regexp)
                               (<= (match-end 0) eol)
                               (match-end 0))))
             (marked-end (or level-end stamp-end)))
        (if (or (null marked-end)
                (let ((pos bol) (faced nil))
                  (while (and (not faced) (< pos marked-end))
                    (setq faced (gmacs-faces-at pos)
                          pos (1+ pos)))
                  faced))
            spans
          (vconcat
           (delq nil
                 (list (and stamp-end
                            (gmacs-span :id (gmacs-make-id id (format "s%d" bol))
                                        :pos bol
                                        :text (buffer-substring-no-properties
                                               bol stamp-end)
                                        :face "gmacs-face--muted"))
                       (and level-end
                            (gmacs-span :id (gmacs-make-id
                                             id (format "s%d" level-start))
                                        :pos level-start
                                        :text (buffer-substring-no-properties
                                               level-start level-end)
                                        :face (gmacs--procedural-log-level-face
                                               (buffer-substring-no-properties
                                                level-start level-end))))))
           (gmacs-spans-in-region marked-end eol id)))))))

(defun gmacs--procedural-log-lines (beg end parent-id)
  "Return the line nodes from BEG to END under PARENT-ID for a log, as a list.
The lines are the shared harvester's; each has its timestamp and
severity picked out by `gmacs--procedural-log-spans'."
  (mapcar (lambda (line)
            (gmacs-node-put line :spans (gmacs--procedural-log-spans line)))
          (gmacs--procedural-lines beg end parent-id)))

(defun gmacs-procedural-step-regexp (buffer region)
  "Cascade step 6: infer the shape of the region's text.
BUFFER is a buffer or buffer name and REGION a (:start N :end N
:bufferEnd N) plist.  Classifies the region with
`gmacs-procedural-detect-shape' and returns, with confidence 0.40:

  diff      category \"diff\", one line node per line, faces kept
  markdown  category \"outline\", sections from # headings
  json      category \"code\", a json code node
  xml       category \"code\", an xml code node
  log       category \"line\", one line node per line, its timestamp
            muted and its severity coloured

and nil for prose, which leaves it to the generic step."
  (gmacs--procedural-with-buffer buffer
    (let* ((bounds (gmacs--procedural-bounds region))
           (beg (car bounds))
           (end (cdr bounds))
           (shape (gmacs-procedural-detect-shape
                   (buffer-substring-no-properties beg end))))
      (pcase shape
        ('diff
         (gmacs--procedural-result
          (gmacs--procedural-document
           beg (gmacs--procedural-lines beg end gmacs-root-id))
          "diff" 0.4))
        ('markdown
         (gmacs--procedural-result
          (gmacs--procedural-outline-view
           beg end (gmacs--procedural-markdown-headings beg end))
          "outline" 0.4))
        ('json
         (gmacs--procedural-result
          (gmacs--procedural-code-view beg end "json") "code" 0.4))
        ('xml
         (gmacs--procedural-result
          (gmacs--procedural-code-view beg end "xml") "code" 0.4))
        ('log
         (gmacs--procedural-result
          (gmacs--procedural-document
           beg (gmacs--procedural-log-lines beg end gmacs-root-id))
          "line" 0.4))
        (_ nil)))))

;;;; Step 7: generic

(defun gmacs-procedural-step-generic (buffer region)
  "Cascade step 7: the floor.  Never returns nil.
BUFFER is a buffer or buffer name and REGION a (:start N :end N
:bufferEnd N) plist.  Returns an extraction result of category
\"generic\" with confidence 0.10.  The region is split at blank lines
into blocks: prose becomes paragraphs, which the browser reflows, and a
block with list items, indentation or other structured lines keeps its
line breaks as line nodes; every node carries its font-lock spans.
Signals `gmacs-error' only when BUFFER is not a live buffer, which is
not a buffer anything could describe."
  (or (gmacs--procedural-with-buffer buffer
        (let* ((bounds (gmacs--procedural-bounds region))
               (beg (car bounds))
               (end (cdr bounds)))
          (gmacs--procedural-result
           (gmacs--procedural-document
            beg (gmacs--procedural-blocks beg end gmacs-root-id))
           "generic" 0.1)))
      (gmacs-error "Gmacs: no live buffer %S to describe" buffer)))

;;;; The cascade

(defconst gmacs--procedural-steps
  '(gmacs-procedural-step-tabulated
    gmacs-procedural-step-comint
    gmacs-procedural-step-imenu
    gmacs-procedural-step-outline
    gmacs-procedural-step-prog
    gmacs-procedural-step-regexp
    gmacs-procedural-step-generic)
  "The cascade of DESIGN.org section 5, in order.")

(defun gmacs-procedural-steps ()
  "Return the ordered list of cascade step functions.
Each takes (BUFFER REGION) and returns an extraction result or nil; the
first non-nil result wins.  A third party may advise or rebind this
function to add, remove or reorder steps; Gmacs itself never reorders
the cascade at runtime."
  (copy-sequence gmacs--procedural-steps))

(defun gmacs--procedural-run-step (step buffer region)
  "Return STEP's extraction result for BUFFER and REGION, or nil.
A step that signals, or returns something that is not an extraction
result, is logged and treated as having declined, so one broken
heuristic degrades the view instead of failing the render."
  (condition-case err
      (let ((result (funcall step buffer region)))
        (cond
         ((null result) nil)
         ((and (consp result)
               (keywordp (car result))
               (consp (plist-get result :view))
               (stringp (plist-get result :category)))
          result)
         (t (gmacs-log 'warn "Procedural step %s returned a malformed result" step)
            nil)))
    (error
     (gmacs-log 'warn "Procedural step %s failed in %s: %s" step
                (if (bufferp buffer) (buffer-name buffer) buffer)
                (error-message-string err))
     nil)))

(defun gmacs-procedural-probe (buffer)
  "Claim BUFFER, as the procedural extractor claims every buffer.
Returns 0.10 always.  The procedural extractor is registered at
priority 0, so it handles a buffer only when no other extractor
claimed it, and every buffer resolves to exactly one extractor."
  (ignore buffer)
  0.1)

(defun gmacs-procedural-extract (buffer region)
  "Return the extraction result of the procedural cascade for BUFFER.
REGION is a (:start N :end N :bufferEnd N) plist; only that region is
read.  The steps of `gmacs-procedural-steps' are tried in order and the
first result whose text accounts for the whole region wins.  A result
that would lose text is discarded and the cascade continues, because
the formatter may misclassify but must never drop the user's content;
`gmacs-procedural-step-generic' is always tried last, so this returns a
result for any live buffer."
  (let ((buf (gmacs--procedural-buffer buffer)))
    (unless buf
      (gmacs-error "Gmacs: no live buffer %S to describe" buffer))
    (with-current-buffer buf
      (let* ((bounds (gmacs--procedural-bounds region))
             (reg (list :start (car bounds) :end (cdr bounds)
                        :bufferEnd (point-max)))
             (steps (let ((list (gmacs-procedural-steps)))
                      (if (memq 'gmacs-procedural-step-generic list)
                          list
                        (append list '(gmacs-procedural-step-generic)))))
             (winner nil))
        (while (and steps (not winner))
          (let* ((step (pop steps))
                 (result (gmacs--procedural-run-step step buf reg)))
            (when result
              (if (save-excursion
                    (gmacs--procedural-lossless-p (plist-get result :view)
                                                  (car bounds) (cdr bounds)))
                  (setq winner result)
                (gmacs-log 'debug "Procedural step %s would lose text in %s; skipped"
                           step (buffer-name buf))))))
        (or winner
            (gmacs-procedural-step-generic buf reg))))))

;;;; Registration

(gmacs-register-extractor gmacs--procedural-name
                          :probe #'gmacs-procedural-probe
                          :extract #'gmacs-procedural-extract
                          :priority 0
                          :category "generic"
                          :label "Automatic (procedural)")

(provide 'gmacs-procedural)

;;; gmacs-procedural.el ends here
