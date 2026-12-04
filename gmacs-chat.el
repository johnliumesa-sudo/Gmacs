;;; gmacs-chat.el --- Chat extractors for agent-shell, eat and comint  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; Three extractors that turn a conversation buffer into a "chat" view
;; model (DESIGN.org D4, API.org sections 5 and 10.8):
;;
;;   `gmacs-extractor-agent-shell'  priority 110  agent-shell buffers
;;   `gmacs-extractor-eat'          priority 105  eat terminal buffers
;;   `gmacs-extractor-comint-chat'  priority  70  comint shells and REPLs
;;
;; All three share one segmentation engine, `gmacs-chat-segment-turns',
;; and differ only in the BOUNDARY-FN that decides where a turn starts
;; and which role it has.  Each turn's text is then split into
;; paragraph, line and code nodes by one block segmenter, which
;; recognises fenced code (with its language), indented code, and the
;; code panels agent-shell's own markdown renderer leaves behind after it
;; has deleted the fences.
;;
;; What each package leaves in its buffer, and so what is read here:
;;
;; - agent-shell (a shell-maker, hence comint, derivative).  Every agent
;;   message, thought, tool call, permission request and status block is
;;   a "fragment" whose text carries an `agent-shell-ui-state' alist with
;;   a `:qualified-id' of the form NAMESPACE-BLOCK, where NAMESPACE is the
;;   request count and BLOCK is e.g. "MSGID-agent_message_chunk",
;;   "N-agent_thought_chunk", a tool call id, or "permission-ID".  The
;;   fragment's header and body are tagged by `agent-shell-ui-section'.
;;   Thoughts and tool calls are folded under "activity group" header
;;   fragments (`:kind' `group'); a header opens the turn of its first
;;   member rather than forming a turn of its own.  User turns are
;;   comint prompts: `comint-prompt-regexp' and the
;;   `comint-highlight-prompt' / `agent-shell-prompt' faces, followed by
;;   shell-maker's invisible end-of-prompt marker.
;;
;; - eat.  A terminal grid with no conversation structure of its own.
;;   When it runs Claude Code the transcript has recognisable markers
;;   ("> " user lines, "⏺ " assistant and tool lines, box chrome); when
;;   it runs a shell, eat's shell integration tags prompts with the
;;   `eat--shell-prompt-begin' text property.
;;
;; - comint.  Prompts carry `comint-highlight-prompt', old input carries
;;   `field' `input', output carries `field' `output'; with
;;   `comint-use-prompt-regexp' only the regexp is available.
;;
;; None of eat, agent-shell, shell-maker or comint is required: every
;; probe starts with a feature or mode guard and every foreign variable
;; is read through `boundp'/`symbol-value' (API.org section 1, "Optional
;; dependencies are soft").  Foreign text properties are read as data,
;; which needs nothing loaded.
;;
;; Invariant I2 (no content loss) is respected by construction: the turns
;; tile the region, every non-blank line of a turn lands in exactly one
;; child node, and only whitespace is ever dropped.  Fence lines and
;; agent-shell's code-panel chrome are kept as muted spans inside the
;; code node rather than discarded.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gmacs-core)

;; Foreign variables, declared special so they can be read with
;; `symbol-value' guards without requiring their packages.
(defvar comint-prompt-regexp)
(defvar comint-use-prompt-regexp)
(defvar comint-last-prompt)

;;;; Constants

(defconst gmacs-chat--blank-regexp "\\`[ \t\r\f\v]*\\'"
  "Regexp matching a line holding only whitespace.
The character class is exactly the one `gmacs-text-normalize'
collapses, so dropping such a line can never change I2's outcome.")

(defconst gmacs-chat--non-blank-regexp "[^ \t\n\r\f\v]"
  "Regexp matching any character `gmacs-text-normalize' does not collapse.")

(defconst gmacs-chat--prompt-faces '(comint-highlight-prompt agent-shell-prompt)
  "Faces that mark a comint or agent-shell prompt.")

(defconst gmacs-chat--fence-regexp "\\`[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\)\\(.*\\)\\'"
  "Regexp matching an opening code fence line.
Group 1 is the fence run, group 2 the info string.")

(defconst gmacs-chat--indented-regexp "\\`\\(?: \\{4,\\}\\|\t\\)"
  "Regexp matching a line indented enough to be indented code.")

(defconst gmacs-chat--table-regexp
  "\\`[ \t]*\\(?:[│┃|┌┐├┤└┘╭╮╰╯┏┓┗┛┡┢╞╡╘╛╒╕┬┴┼]\\|[─━═]\\{3,\\}\\)"
  "Regexp matching a line of a table or box drawing.
In markdown style such lines become monospace line nodes so their
column alignment survives.")

(defconst gmacs-chat--list-regexp
  "\\`[ \t]*\\(?:[-*+•◦▪‣]\\|[0-9]\\{1,9\\}[.)]\\)[ \t]"
  "Regexp matching a markdown list item, which starts a new paragraph.")

(defconst gmacs-chat--heading-regexp "\\`[ \t]*#\\{1,6\\}[ \t]"
  "Regexp matching an unrendered markdown heading line.")

(defconst gmacs-chat--role-scan-limit 2000
  "Most lines `gmacs-chat-role-at' scans backwards in a terminal buffer.
Bounds the cost of the scan on the single thread the GUI shares with
the editor.")

(defconst gmacs-chat--flavor-scan-limit 40000
  "Most characters scanned either side of a position to recognise Claude Code.")

(defconst gmacs-chat--key-max 24
  "Length beyond which a package turn id is shortened with a hash.
`gmacs-id-sanitize' truncates every key to this length, which would
make long ids that share a prefix (a tool call and its plan, say)
collide; shortening them here keeps them distinct and deterministic.")

;;;; Small helpers

(defun gmacs-chat--muted-face ()
  "Return the Gmacs face class used for fence and panel chrome."
  (or (gmacs-face-class 'shadow) :null))

(defun gmacs-chat--eol (pos)
  "Return the end of the line holding POS, ignoring field boundaries.
`line-end-position' stops at a field boundary, which in comint is the
end of the prompt, so it would cut the user's input off its line."
  (save-excursion (goto-char pos) (pos-eol)))

(defun gmacs-chat--blank-string-p (string)
  "Return non-nil when STRING holds only whitespace."
  (string-match-p gmacs-chat--blank-regexp string))

(defun gmacs-chat--blank-range-p (beg end)
  "Return non-nil when the buffer text from BEG to END is all whitespace."
  (save-excursion
    (goto-char beg)
    (not (re-search-forward gmacs-chat--non-blank-regexp end t))))

(defun gmacs-chat--collapse-ws (string)
  "Return STRING with whitespace runs collapsed to one space and trimmed.
Uses the same character class as `gmacs-text-normalize'."
  (string-trim (replace-regexp-in-string "[ \t\n\r\f\v]+" " " string t t)
               "[ \t\n\r\f\v]+" "[ \t\n\r\f\v]+"))

(defun gmacs-chat--turn-key (id)
  "Return a sibling key for the package turn identifier ID.
Short ids are returned unchanged.  Longer ones keep a readable prefix
and gain an eight-character hash of the whole, so the key stays unique
and stable after `gmacs-id-sanitize' truncates it."
  (let ((sanitized (gmacs-id-sanitize id)))
    (if (<= (length id) gmacs-chat--key-max)
        id
      (concat (substring sanitized 0 (min 15 (length sanitized)))
              "-" (substring (secure-hash 'sha1 id) 0 8)))))

(defun gmacs-chat--region-bounds (buffer region)
  "Return (START . END) for REGION in BUFFER, clamped to its accessible part.
An invalid REGION falls back to `gmacs-region-for-buffer'."
  (with-current-buffer buffer
    (let* ((reg (if (and (consp region)
                         (integerp (plist-get region :start))
                         (integerp (plist-get region :end)))
                    region
                  (gmacs-region-for-buffer buffer)))
           (start (max (point-min) (min (point-max) (plist-get reg :start))))
           (end (max (point-min) (min (point-max) (plist-get reg :end)))))
      (cons (min start end) (max start end)))))

(defun gmacs-chat--prompt-face-p (pos)
  "Return non-nil when the character at POS has a prompt face."
  (and (< pos (point-max))
       (cl-some (lambda (face) (memq face gmacs-chat--prompt-faces))
                (gmacs-faces-at pos))))

(defun gmacs-chat--skip-markers (pos limit)
  "Return the first position from POS before LIMIT not in a shell-maker marker.
shell-maker inserts an invisible \"<shell-maker-end-of-prompt>\"
marker ahead of some prompts; it is content, but it must not hide the
prompt that follows it."
  (let ((p pos))
    (while (and (< p limit) (get-text-property p 'shell-maker--marker))
      (setq p (next-single-property-change p 'shell-maker--marker nil limit)))
    p))

(defun gmacs-chat--regexp-prompt-p (pos)
  "Return non-nil when `comint-prompt-regexp' matches at POS.
A trivial regexp, which comint's default \"^\" is, never matches."
  (let ((regexp (and (boundp 'comint-prompt-regexp)
                     (symbol-value 'comint-prompt-regexp))))
    (and (stringp regexp)
         (not (member regexp '("" "^")))
         (save-excursion
           (goto-char pos)
           (condition-case nil
               (and (looking-at regexp) (> (match-end 0) (match-beginning 0)))
             (error nil))))))

(defun gmacs-chat--last-prompt-start ()
  "Return the start of `comint-last-prompt' in the current buffer, or nil."
  (let ((prompt (and (boundp 'comint-last-prompt)
                     (symbol-value 'comint-last-prompt))))
    (and (consp prompt)
         (let ((start (car prompt)))
           (cond ((markerp start) (marker-position start))
                 ((integerp start) start))))))

(defconst gmacs-chat--comint-authors
  '((shell-mode . "Shell")
    (inferior-python-mode . "Python")
    (inferior-emacs-lisp-mode . "IELM")
    (inferior-lisp-mode . "Lisp")
    (inferior-scheme-mode . "Scheme")
    (inferior-octave-mode . "Octave")
    (inferior-ruby-mode . "Ruby")
    (sql-interactive-mode . "SQL")
    (gud-mode . "Debugger")
    (comint-mode . "Output"))
  "Display authors for comint output, by major mode.
Looked up along the mode's parent chain, nearest first.")

(defun gmacs-chat--mode-author (mode)
  "Return the display author of output in a buffer whose major mode is MODE.
The nearest entry of `gmacs-chat--comint-authors' along MODE's parent
chain wins; a mode with no entry is named after itself, so
`inferior-haskell-mode' gives \"Haskell\".

The author is derived from the mode rather than from the process, so
a live buffer and a captured copy of it, which has no process, read
the same."
  (let ((m mode)
        (found nil)
        (guard 0))
    (while (and m (symbolp m) (not found) (< guard 50))
      (setq found (cdr (assq m gmacs-chat--comint-authors)))
      (setq m (get m 'derived-mode-parent))
      (setq guard (1+ guard)))
    (or found
        (let* ((name (if (and mode (symbolp mode)) (symbol-name mode) ""))
               (name (replace-regexp-in-string
                      "\\`inferior-\\|-\\(?:interaction-\\|repl-\\)?mode\\'" "" name))
               (name (string-trim (replace-regexp-in-string "-" " " name))))
          (if (string-empty-p name)
              "Output"
            (concat (upcase (substring name 0 1)) (substring name 1)))))))

;;;; Block segmentation: paragraph, line and code nodes

(defun gmacs-chat--lines (beg end)
  "Return a vector of (BOL . EOL) for every line intersecting BEG to END.
Each pair is clipped to the range; EOL excludes the newline."
  (let ((lines nil)
        (inhibit-field-text-motion t))
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (let ((bol (point))
              (eol (min end (pos-eol))))
          (push (cons bol eol) lines)
          (forward-line 1)
          (when (<= (point) bol)
            (goto-char end)))))
    (vconcat (nreverse lines))))

(defun gmacs-chat--fence-language (info)
  "Return the language named by the fence INFO string, or nil.
The first word, downcased, without a leading dot or braces."
  (when (and (stringp info)
             (string-match "\\`[ \t{.]*\\([A-Za-z0-9_+#.-]+\\)" info))
    (let ((language (downcase (match-string 1 info))))
      (unless (member language '("" "snippet")) language))))

(defun gmacs-chat--fence-open (text)
  "Return (FENCE . LANGUAGE) when TEXT is an opening code fence, else nil."
  (when (string-match gmacs-chat--fence-regexp text)
    (let ((fence (match-string 1 text))
          (info (match-string 2 text)))
      (unless (and (eq (aref fence 0) ?`) (string-match-p "`" info))
        (cons fence (gmacs-chat--fence-language info))))))

(defun gmacs-chat--fence-close-p (text fence)
  "Return non-nil when TEXT closes a block opened by the run FENCE."
  (and (string-match "\\`[ \t]*\\(`+\\|~+\\)[ \t]*\\'" text)
       (let ((run (match-string 1 text)))
         (and (eq (aref run 0) (aref fence 0))
              (>= (length run) (length fence))))))

(defun gmacs-chat--panel-p (bol eol)
  "Return non-nil when the line BOL to EOL is part of an agent-shell code panel."
  (let ((limit (min (point-max) (max eol (1+ bol)))))
    (and (< bol limit)
         (text-property-not-all bol limit
                                'agent-shell-markdown-source-block-rendered nil))))

(defun gmacs-chat--heading-p (text bol)
  "Return non-nil when TEXT, the line at BOL, is a markdown heading.
An unrendered \"# \" heading, or a rendered one whose face is a
markdown header face."
  (or (string-match-p gmacs-chat--heading-regexp text)
      (let ((first (and (string-match "[^ \t]" text) (+ bol (match-beginning 0)))))
        (and first
             (cl-some (lambda (face)
                        (string-match-p "markdown-header-[1-6]\\'"
                                        (symbol-name face)))
                      (gmacs-faces-at first))))))

(defun gmacs-chat--panel-language (body-start head)
  "Return the language of an agent-shell code panel, or nil.
Read from the original fenced source the renderer stores on the body
at BODY-START, else from the \"LANG ⧉\" label in the HEAD text."
  (let ((source (and body-start
                     (get-text-property body-start 'agent-shell-markdown-source))))
    (or (and (stringp source)
             (let ((open (gmacs-chat--fence-open
                          (car (split-string source "\n")))))
               (cdr open)))
        (and (stringp head)
             (string-match "\\([^ \t\n]+\\)[ \t]+⧉" head)
             (gmacs-chat--fence-language (match-string 1 head))))))

(defun gmacs-chat--segments (beg end style)
  "Return the block segments of the buffer text from BEG to END.
STYLE is `plain', `markdown' or `terminal':

  plain     fenced and indented code; paragraphs split at blank lines.
  markdown  fenced code and agent-shell code panels; paragraphs also
            split at list items and headings; table lines become line
            segments.
  terminal  fenced code only; everything else becomes line segments.

Each segment is (KIND BEG END LANGUAGE HEAD-END TAIL-START), KIND being
`paragraph', `lines' or `code'.  For code, HEAD-END is where the body
starts (after the opening fence or panel label) and TAIL-START where
it ends (before the closing fence).  Blank lines between segments are
the only text not covered."
  (let* ((lines (gmacs-chat--lines beg end))
         (count (length lines))
         (texts (vconcat (mapcar (lambda (line)
                                   (buffer-substring-no-properties
                                    (car line) (cdr line)))
                                 lines)))
         (markdown (eq style 'markdown))
         (segments nil)
         (i 0))
    (cl-labels
        ((bol (k) (car (aref lines k)))
         (eol (k) (cdr (aref lines k)))
         (blank (k) (gmacs-chat--blank-string-p (aref texts k)))
         (fence (k) (gmacs-chat--fence-open (aref texts k)))
         (panel (k) (and markdown (gmacs-chat--panel-p (bol k) (eol k))))
         (table (k) (and markdown (string-match-p gmacs-chat--table-regexp
                                                  (aref texts k))))
         (heading (k) (and markdown (gmacs-chat--heading-p (aref texts k) (bol k))))
         (listp* (k) (and markdown (string-match-p gmacs-chat--list-regexp
                                                   (aref texts k))))
         (indented (k) (and (eq style 'plain)
                            (string-match-p gmacs-chat--indented-regexp
                                            (aref texts k))))
         (emit (kind from to &optional language head tail)
           (push (list kind (bol from) (eol to) language
                       (or head (bol from)) (or tail (eol to)))
                 segments)))
      (while (< i count)
        (cond
         ((blank i) (setq i (1+ i)))
         ;; An agent-shell code panel: fences already stripped by the
         ;; renderer, body tagged by text properties.
         ((panel i)
          (let ((j i))
            (while (and (< j count) (panel j)) (setq j (1+ j)))
            (let* ((from (bol i))
                   (to (eol (1- j)))
                   (body-start (text-property-any
                                from to 'agent-shell-markdown-source-block-body t))
                   (body-end (and body-start
                                  (next-single-property-change
                                   body-start 'agent-shell-markdown-source-block-body
                                   nil to))))
              (emit 'code i (1- j)
                    (gmacs-chat--panel-language
                     body-start
                     (buffer-substring-no-properties from (or body-start to)))
                    (or body-start from)
                    (or body-end to))
              (setq i j))))
         ;; A fenced block.  Unclosed fences run to the end of the turn
         ;; (a reply still streaming), except in a terminal, where a stray
         ;; fence in program output must not swallow the rest.
         ((fence i)
          (let* ((open (fence i))
                 (k (1+ i)))
            (while (and (< k count)
                        (not (gmacs-chat--fence-close-p (aref texts k) (car open))))
              (setq k (1+ k)))
            (cond
             ((< k count)
              (emit 'code i k (cdr open) (bol (1+ i)) (bol k))
              (setq i (1+ k)))
             ((eq style 'terminal)
              (emit 'lines i i)
              (setq i (1+ i)))
             (t
              (emit 'code i (1- count) (cdr open)
                    (if (< (1+ i) count) (bol (1+ i)) (eol i))
                    (eol (1- count)))
              (setq i count)))))
         ;; Indented code: only after a blank line or at the start, so it
         ;; never interrupts a paragraph.
         ((and (indented i) (or (= i 0) (blank (1- i))))
          (let ((j i))
            (while (and (< j count) (or (blank j) (indented j)))
              (setq j (1+ j)))
            (while (blank (1- j)) (setq j (1- j)))
            (emit 'code i (1- j) nil (bol i) (eol (1- j)))
            (setq i j)))
         ;; Terminal output: every run of lines up to the next fence.
         ((eq style 'terminal)
          (let ((j (1+ i)))
            (while (and (< j count) (not (fence j)))
              (setq j (1+ j)))
            (while (blank (1- j)) (setq j (1- j)))
            (emit 'lines i (1- j))
            (setq i j)))
         ((table i)
          (let ((j (1+ i)))
            (while (and (< j count) (table j)) (setq j (1+ j)))
            (emit 'lines i (1- j))
            (setq i j)))
         (t
          (let ((j (1+ i)))
            (unless (heading i)
              (while (and (< j count)
                          (not (blank j))
                          (not (fence j))
                          (not (panel j))
                          (not (table j))
                          (not (listp* j))
                          (not (heading j)))
                (setq j (1+ j))))
            (emit 'paragraph i (1- j))
            (setq i j))))))
    (nreverse segments)))

(defun gmacs-chat--chrome-span (beg end parent-id)
  "Return a muted span for the code chrome from BEG to END under PARENT-ID."
  (gmacs-span :id (gmacs-make-id parent-id (format "s%d" beg))
              :pos beg
              :text (buffer-substring-no-properties beg end)
              :face (gmacs-chat--muted-face)))

(defun gmacs-chat--code-node (segment parent-id)
  "Return the code node for the code SEGMENT under PARENT-ID.
The opening fence or panel label and the closing fence are kept, as
muted spans, so no source text is lost; the body keeps its faces."
  (pcase-let* ((`(,_kind ,beg ,end ,language ,head ,tail) segment)
               (head (max beg (min head end)))
               (tail (max head (min tail end)))
               (id (gmacs-make-id parent-id (gmacs-pos-key beg)))
               (spans nil))
    (when (> head beg)
      (push (vector (gmacs-chat--chrome-span beg head id)) spans))
    (when (> tail head)
      (push (gmacs-spans-in-region head tail id) spans))
    (when (> end tail)
      (push (vector (gmacs-chat--chrome-span tail end id)) spans))
    (gmacs-node-code :id id
                     :pos beg
                     :language language
                     :spans (apply #'vconcat (nreverse spans)))))

(defun gmacs-chat--line-nodes (beg end parent-id)
  "Return a list of line nodes, one per line from BEG to END, under PARENT-ID.
The same shape `gmacs-lines-in-region' gives, with spans from
`gmacs-spans-in-region', but lines are found with `pos-eol', which
ignores fields: comint's prompt and input are separate fields of one
line, and a field-constrained line end would drop the input."
  (mapcar (lambda (line)
            (let ((id (gmacs-make-id parent-id (gmacs-pos-key (car line)))))
              (gmacs-node-line :id id
                               :pos (car line)
                               :spans (gmacs-spans-in-region (car line) (cdr line) id))))
          (append (gmacs-chat--lines beg end) nil)))

(defun gmacs-chat--blocks (beg end parent-id style)
  "Return a vector of child nodes for the buffer text from BEG to END.
Nodes are paragraph, line and code nodes under PARENT-ID, built by
the segmenter in STYLE (see `gmacs-chat--segments') with spans from
`gmacs-spans-in-region'."
  (let ((nodes nil))
    (dolist (segment (gmacs-chat--segments beg end style))
      (pcase-let ((`(,kind ,from ,to . ,_) segment))
        (pcase kind
          ('code (push (gmacs-chat--code-node segment parent-id) nodes))
          ('lines (dolist (line (gmacs-chat--line-nodes from to parent-id))
                    (push line nodes)))
          (_ (let ((id (gmacs-make-id parent-id (gmacs-pos-key from))))
               (push (gmacs-node-paragraph
                      :id id :pos from
                      :spans (gmacs-spans-in-region from to id))
                     nodes))))))
    (vconcat (nreverse nodes))))

(defun gmacs-chat--shift-nodes (nodes delta parent-id)
  "Move NODES, built at temp-buffer positions, by DELTA and re-derive ids.
NODES are the paragraph and code nodes of `gmacs-chat--blocks' under
PARENT-ID; their own and their spans' ids are rebuilt from the shifted
positions, so they are exactly what building in place would give."
  (vconcat
   (mapcar
    (lambda (node)
      (let* ((pos (+ (gmacs-node-pos node) delta))
             (id (gmacs-make-id parent-id (gmacs-pos-key pos))))
        (gmacs-node-put node :pos pos)
        (gmacs-node-put node :id id)
        (gmacs-node-set-children
         node
         (vconcat
          (mapcar (lambda (span)
                    (let ((span-pos (+ (gmacs-node-pos span) delta)))
                      (gmacs-node-put span :pos span-pos)
                      (gmacs-node-put span :id (gmacs-make-id
                                                id (format "s%d" span-pos)))))
                  (gmacs-node-children node))))))
    nodes)))

(defun gmacs-chat-detect-code-blocks (text start parent-id)
  "Split TEXT into a vector of \"paragraph\" and \"code\" nodes.
TEXT is the text of a turn, which begins at buffer position START;
every node and span position is START plus the offset into TEXT, and
ids are derived from PARENT-ID by the API.org section 4.5 recipe.

Recognised: triple-backtick (or tilde) fences with an optional
language tag, which becomes the code node's :language, and indented
blocks of four or more spaces, or a tab, that follow a blank line.
Fence lines are kept inside the code node as muted spans, so no text
is dropped; paragraphs are separated by blank lines.

When the current buffer holds TEXT at START its faces, overlays and
links are used; otherwise TEXT's own text properties are."
  (unless (stringp text)
    (gmacs-error "Gmacs: chat text must be a string, got %S" text))
  (unless (and (integerp start) (> start 0))
    (gmacs-error "Gmacs: chat start must be a positive integer, got %S" start))
  (unless (stringp parent-id)
    (gmacs-error "Gmacs: chat parent id must be a string, got %S" parent-id))
  (let ((end (+ start (length text))))
    (if (and (<= (point-min) start)
             (<= end (point-max))
             (string= text (buffer-substring-no-properties start end)))
        (gmacs-chat--blocks start end parent-id 'plain)
      (let ((nodes (with-temp-buffer
                     (insert text)
                     (gmacs-chat--blocks (point-min) (point-max) parent-id 'plain))))
        (if (= start 1)
            nodes
          (gmacs-chat--shift-nodes nodes (1- start) parent-id))))))

;;;; The segmentation engine

(defvar gmacs-chat--turn-body-function nil
  "Function building a turn's children, or nil for the default.
Called as (FN BEG END TURN-ID INFO) with the turn's range, its id and
the plist its BOUNDARY-FN returned; returns a vector of nodes.  Each
extractor let-binds it around `gmacs-chat-segment-turns'; nil means
plain paragraphs and code.")

(defun gmacs-chat--default-body (beg end turn-id _info)
  "Return paragraph and code nodes for BEG to END under TURN-ID."
  (gmacs-chat--blocks beg end turn-id 'plain))

(defun gmacs-chat--clean-boundary (value pos)
  "Return VALUE, a BOUNDARY-FN result at POS, as a valid plist or nil.
A role that is not one of `gmacs-turn-roles' makes it nil; an author
that is not a string, a time that is not an integer and a key that is
not a non-empty string are dropped."
  (when (and (consp value) (keywordp (car value)))
    (let* ((raw (plist-get value :role))
           (role (cond ((stringp raw) raw)
                       ((and raw (symbolp raw)) (symbol-name raw)))))
      (if (not (member role gmacs-turn-roles))
          (progn
            (gmacs-log 'debug "Chat boundary at %d has invalid role %S" pos raw)
            nil)
        (let ((author (plist-get value :author))
              (time (plist-get value :time))
              (key (plist-get value :key)))
          (append (list :role role
                        :author (and (stringp author) (not (string-empty-p author))
                                     (substring-no-properties author))
                        :time (and (integerp time) time)
                        :key (and (stringp key) (not (string-empty-p key)) key))
                  ;; Extractor-private keys travel on to the body builder.
                  (cl-loop for (k v) on value by #'cddr
                           unless (memq k '(:role :author :time :key))
                           append (list k v))))))))

(defun gmacs-chat--call-boundary (boundary-fn pos)
  "Call BOUNDARY-FN at POS and return its cleaned result, or nil.
A signal from BOUNDARY-FN is logged and treated as no boundary."
  (condition-case err
      (gmacs-chat--clean-boundary
       (save-excursion (funcall boundary-fn pos)) pos)
    (error
     (gmacs-log 'warn "Chat boundary function failed at %d: %s"
                pos (error-message-string err))
     nil)))

(defun gmacs-chat--make-turn (beg end info parent-id)
  "Return the turn node for BEG to END described by INFO under PARENT-ID."
  (let* ((key (or (plist-get info :key) (gmacs-pos-key beg)))
         (id (gmacs-make-id parent-id key))
         (children (funcall (or gmacs-chat--turn-body-function
                                #'gmacs-chat--default-body)
                            beg end id info)))
    (gmacs-turn :id id
                :pos beg
                :role (plist-get info :role)
                :author (plist-get info :author)
                :time (plist-get info :time)
                :children children)))

(defun gmacs-chat-segment-turns (buffer region boundary-fn parent-id)
  "Return a vector of turn nodes for REGION of BUFFER, under PARENT-ID.
REGION is (:start N :end N :bufferEnd N).  BOUNDARY-FN is called with
BUFFER current, first at the region start and then at every following
line start inside the region, always in increasing order, so it may
keep state in a closure.  It returns (:role R :author A :time T) when a
turn starts there, else nil.  R is one of \"user\", \"assistant\",
\"system\" or \"tool\"; A is a string or nil; T is Unix seconds or nil.
It may also return :key, the source package's own turn identifier,
which then keys the turn id instead of the position; other keys are
passed through to the extractor's body builder.

Text before the first boundary forms a turn whose role is
`gmacs-chat-role-at' the region start, or \"system\".  Turns tile the
region exactly; a turn holding only whitespace is omitted.  Each turn's
children are paragraph, line and code nodes, so a code block in a turn
becomes a code node carrying its language.

This is the shared segmentation engine: the three extractors of this
file differ only in their BOUNDARY-FN."
  (if (not (buffer-live-p buffer))
      (vector)
    (with-current-buffer buffer
      (save-excursion
        (let* ((bounds (gmacs-chat--region-bounds buffer region))
               (start (car bounds))
               (end (cdr bounds))
               (inhibit-field-text-motion t)
               (starts nil))
          (when (< start end)
            (push (cons start
                        (or (gmacs-chat--call-boundary boundary-fn start)
                            (list :role (or (gmacs-chat-role-at start) "system"))))
                  starts)
            (goto-char start)
            (forward-line 1)
            (while (< (point) end)
              (let* ((pos (point))
                     (info (gmacs-chat--call-boundary boundary-fn pos)))
                (when info (push (cons pos info) starts))
                (goto-char pos)
                (forward-line 1)
                (when (<= (point) pos) (goto-char end)))))
          (setq starts (nreverse starts))
          (let ((turns nil))
            (while starts
              (let* ((this (pop starts))
                     (beg (car this))
                     (stop (if starts (car (car starts)) end)))
                (unless (gmacs-chat--blank-range-p beg stop)
                  (push (gmacs-chat--make-turn beg stop (cdr this) parent-id)
                        turns))))
            (vconcat (nreverse turns))))))))

;;;; agent-shell

(defun gmacs-chat--agent-shell-state ()
  "Return the current buffer's agent-shell state alist, or nil."
  (let ((state (and (boundp 'agent-shell--state)
                    (symbol-value 'agent-shell--state))))
    (and (consp state) state)))

(defun gmacs-chat--alist-get (key alist)
  "Return KEY's value in ALIST compared with `equal', or nil, never signalling.
ALIST may also be a hash table."
  (condition-case nil
      (cond
       ((hash-table-p alist) (gethash key alist))
       ((consp alist) (cdr (assoc key alist)))
       (t nil))
    (error nil)))

(defun gmacs-chat--agent-shell-agent-name ()
  "Return the display name of the current agent-shell buffer's agent, or nil.
Read from the agent config when the session state is present, else
from a buffer name such as \"1:Claude Agent @ project\"."
  (let* ((config (gmacs-chat--alist-get
                  :agent-config (gmacs-chat--agent-shell-state)))
         (name (or (gmacs-chat--alist-get :buffer-name config)
                   (gmacs-chat--alist-get :mode-line-name config))))
    (cond
     ((and (stringp name) (not (string-empty-p name)))
      (substring-no-properties name))
     ((string-match "\\`\\(?:[0-9]+:\\)?\\(.+?\\)[ -][Aa]gent @ " (buffer-name))
      (match-string 1 (buffer-name))))))

(defun gmacs-chat--agent-shell-block-id (qualified-id)
  "Return the block part of the agent-shell QUALIFIED-ID.
A qualified id is NAMESPACE-BLOCK, NAMESPACE being the request count or
one of agent-shell's fixed namespaces."
  (if (string-match "\\`\\(?:[0-9]+\\|out-of-turn\\|bootstrapping\\|global\\|nil\\)-\\(.+\\)\\'"
                    qualified-id)
      (match-string 1 qualified-id)
    qualified-id))

(defun gmacs-chat--label-text (beg end section)
  "Return the trimmed text of the SECTION label between BEG and END, or nil."
  (let ((start (text-property-any beg end 'agent-shell-ui-section section)))
    (when start
      (let* ((stop (next-single-property-change start 'agent-shell-ui-section nil end))
             (text (gmacs-chat--collapse-ws
                    (buffer-substring-no-properties start stop))))
        (unless (string-empty-p text) text)))))

(defun gmacs-chat--agent-shell-tool-author (block-id pos)
  "Return the author for the tool-call fragment BLOCK-ID starting at POS.
The tool's kind from the session state when it is known, else the
first word of the fragment's title label, else \"Tool\"."
  (let* ((calls (gmacs-chat--alist-get :tool-calls (gmacs-chat--agent-shell-state)))
         (call (gmacs-chat--alist-get block-id calls))
         (kind (gmacs-chat--alist-get :kind call))
         (title (and (< pos (point-max))
                     (gmacs-chat--label-text
                      pos (min (point-max) (+ pos 2000)) 'label-right))))
    (cond
     ((and (stringp kind) (not (string-empty-p kind))) (capitalize kind))
     ((and title (string-match "\\`[^ \t]*?\\([A-Za-z][A-Za-z0-9_-]*\\)" title))
      (match-string 1 title))
     (t "Tool"))))

(defconst gmacs-chat--agent-shell-system-blocks
  '("starting" "agent_capabilities" "available_commands_update"
    "available_modes" "available_models" "available_config_options"
    "unhandled-notification" "Error" "Unhandled Incoming Request"
    "out-of-turn-user-message-chunk" "restore_fallback" "resumed_session"
    "restore_truncated_history" "forked_session")
  "Block ids, without namespace, of agent-shell session status fragments.
Read off the `:block-id' arguments in agent-shell.el.")

(defconst gmacs-chat--agent-shell-system-regexp
  (concat "\\`\\(?:set-\\|failed-\\)"
          "\\|-\\(?:usage\\|stop-reason\\|pending-prompts\\|notices"
          "\\|steer-declined\\|steer-detached-turn\\)\\'")
  "Regexp matching the remaining agent-shell status block ids.
Mode, model and option changes, failures, and the per-request usage,
stop reason, queue and notice fragments.")

(defun gmacs-chat--agent-shell-classify (state pos agent)
  "Return the boundary plist for the agent-shell fragment STATE at POS.
AGENT is the agent's display name.  The role follows from the
fragment's qualified id: message chunks are the assistant, thoughts
and plans are the assistant's too, tool calls and permission requests
are tools, user message replays are the user, and bootstrapping and
status blocks are the system."
  (let* ((qualified-id (gmacs-chat--alist-get :qualified-id state))
         (qid (if (stringp qualified-id) qualified-id (format "%s" qualified-id)))
         (block (gmacs-chat--agent-shell-block-id qid))
         (role-author
          (cond
           ((eq (gmacs-chat--alist-get :kind state) 'group) '("tool" . "Activity"))
           ((member block gmacs-chat--agent-shell-system-blocks) '("system"))
           ((string-prefix-p "bootstrapping-" qid) '("system"))
           ((string-match-p gmacs-chat--agent-shell-system-regexp block) '("system"))
           ((equal block "attached-files") '("user"))
           ((string-suffix-p "user_message_chunk" block) '("user"))
           ((string-suffix-p "agent_message_chunk" block) (cons "assistant" agent))
           ((string-suffix-p "agent_thought_chunk" block) '("assistant" . "Thinking"))
           ((string-prefix-p "permission-" block) '("tool" . "Permission"))
           ((or (equal block "plan") (string-suffix-p "-plan" block))
            '("assistant" . "Plan"))
           (t (cons "tool" (gmacs-chat--agent-shell-tool-author block pos))))))
    (list :role (car role-author)
          :author (cdr role-author)
          :key (gmacs-chat--turn-key qid))))

(defun gmacs-chat--agent-shell-prompt-p (pos)
  "Return non-nil when the line starting at POS is an agent-shell prompt.
A prompt face or `comint-prompt-regexp' after any shell-maker marker."
  (let* ((eol (gmacs-chat--eol pos))
         (p (gmacs-chat--skip-markers pos eol)))
    (or (gmacs-chat--prompt-face-p p)
        (gmacs-chat--regexp-prompt-p p))))

;; Activity groups.  agent-shell folds a run of thoughts and tool calls
;; under a group header fragment (`:kind' `group'), and every member
;; fragment names that header in its `:group-id'.  The header is a
;; summary line, not something anyone said, so it is not a turn of its
;; own: it opens the turn of its first member, which then carries the
;; member's role, author and qualified id.

(defconst gmacs-chat--group-member-scan-limit 20000
  "Most characters scanned past a group header for its first member.")

(defun gmacs-chat--state-qid (pos)
  "Return the agent-shell qualified id of the fragment at POS, or nil."
  (let ((state (and (< pos (point-max))
                    (get-text-property pos 'agent-shell-ui-state))))
    (and (consp state)
         (let ((qid (gmacs-chat--alist-get :qualified-id state)))
           (cond ((stringp qid) qid)
                 (qid (format "%s" qid)))))))

(defun gmacs-chat--next-fragment (pos qid limit)
  "Return the position of the first fragment after POS whose id is not QID.
Text with no fragment state is skipped; the scan stops at LIMIT and
returns nil there."
  (let ((p pos)
        (found nil))
    (while (and (not found) p (< p limit))
      (setq p (next-single-property-change p 'agent-shell-ui-state nil limit))
      (when (< p limit)
        (let ((other (gmacs-chat--state-qid p)))
          (when (and other (not (equal other qid)))
            (setq found p)))))
    found))

(defun gmacs-chat--group-member (pos header-qid)
  "Return (POS . STATE) of the first member of the group HEADER-QID after POS.
Nil when the next fragment after the header does not belong to it."
  (let* ((limit (min (point-max) (+ pos gmacs-chat--group-member-scan-limit)))
         (next (gmacs-chat--next-fragment pos header-qid limit))
         (state (and next (get-text-property next 'agent-shell-ui-state))))
    (when (and (consp state)
               (equal (gmacs-chat--alist-get :group-id state) header-qid))
      (cons next state))))

(defun gmacs-chat--marker-line-p (pos eol)
  "Return non-nil when the line POS to EOL holds only shell-maker markers.
shell-maker writes an invisible \"<shell-maker-end-of-prompt>\" line
after each submitted prompt; it belongs to that prompt's turn."
  (let ((p (gmacs-chat--skip-markers pos eol)))
    (and (> p pos) (gmacs-chat--blank-range-p p eol))))

(defun gmacs-chat--agent-shell-boundary-fn ()
  "Return a fresh BOUNDARY-FN for the current agent-shell buffer.
Each fragment is a turn of its own, keyed by its qualified id, except
that an activity group header opens the turn of its first member; each
prompt line starts a user turn that continues over its input and the
shell-maker marker after it; any other non-blank text forms a system
turn."
  (let ((agent (gmacs-chat--agent-shell-agent-name))
        (current-key nil)
        (current-role nil))
    (lambda (pos)
      (let ((state (get-text-property pos 'agent-shell-ui-state))
            (qid (gmacs-chat--state-qid pos))
            (eol (gmacs-chat--eol pos)))
        (cond
         (qid
          (unless (equal qid current-key)
            (let* ((member (and (eq (gmacs-chat--alist-get :kind state) 'group)
                                (gmacs-chat--group-member pos qid)))
                   (info (if member
                             (gmacs-chat--agent-shell-classify
                              (cdr member) (car member) agent)
                           (gmacs-chat--agent-shell-classify state pos agent))))
              (setq current-key (if member
                                    (gmacs-chat--state-qid (car member))
                                  qid))
              (setq current-role (plist-get info :role))
              info)))
         ((gmacs-chat--blank-range-p pos eol) nil)
         ((gmacs-chat--marker-line-p pos eol) nil)
         ((gmacs-chat--agent-shell-prompt-p pos)
          (setq current-key (cons 'prompt pos))
          (setq current-role "user")
          (list :role "user"))
         ;; Continuation of a multi-line input.
         ((and (equal current-role "user")
               (not (eq (get-text-property pos 'field) 'output)))
          nil)
         ((eq current-key 'plain) nil)
         (t
          (setq current-key 'plain)
          (setq current-role "system")
          (list :role "system")))))))

(defun gmacs-chat--fragment-pieces (beg end)
  "Return the fragment pieces from BEG to END as a list of (START END QID).
A piece is a maximal run of one fragment's text; text outside any
fragment forms pieces with a nil QID, except that whitespace-only text
joins the piece before it."
  (let ((pieces nil)
        (p beg))
    (while (< p end)
      (let* ((qid (gmacs-chat--state-qid p))
             (q p))
        (while (and (< q end) (equal (gmacs-chat--state-qid q) qid))
          (setq q (next-single-property-change q 'agent-shell-ui-state nil end)))
        (if (and pieces
                 (or (equal qid (nth 2 (car pieces)))
                     (and (null qid) (gmacs-chat--blank-range-p p q))))
            (setcar pieces (list (nth 0 (car pieces)) q (nth 2 (car pieces))))
          (push (list p q qid) pieces))
        (setq p q)))
    (nreverse pieces)))

(defun gmacs-chat--fragment-section (beg end turn-id)
  "Return a section node for the fragment BEG to END under TURN-ID, or nil.
Nil unless the fragment has a header (a left or right label) before
its body.  The title is the header text, fold indicator and status
included; the section is collapsed when the fragment is."
  (let* ((body-start (text-property-any beg end 'agent-shell-ui-section 'body))
         (labelled (and body-start (> body-start beg)
                        (or (text-property-any beg body-start
                                               'agent-shell-ui-section 'label-left)
                            (text-property-any beg body-start
                                               'agent-shell-ui-section 'label-right))))
         (title (and labelled
                     (gmacs-chat--collapse-ws
                      (buffer-substring-no-properties beg body-start)))))
    (unless (or (null title) (string-empty-p title))
      (let ((section-id (gmacs-make-id turn-id title))
            (state (get-text-property beg 'agent-shell-ui-state)))
        (gmacs-node-section
         :id section-id
         :pos beg
         :level 4
         :title title
         :collapsed (or (and (gmacs-chat--alist-get :collapsed state) t)
                        (eq (get-text-property body-start 'invisible) t))
         :children (gmacs-chat--blocks body-start end section-id 'markdown))))))

(defun gmacs-chat--agent-shell-body (beg end turn-id _info)
  "Return the children of the agent-shell turn BEG to END with TURN-ID.
The turn is split into fragment pieces.  A fragment with a header and
a body becomes a section whose title is the header (fold indicator,
status and title labels) and whose collapsed state is the fragment's
own; any other piece, a group header or a prompt and its input
included, is split into markdown paragraphs, tables and code, as is
every section body."
  (let ((nodes nil))
    (dolist (piece (gmacs-chat--fragment-pieces beg end))
      (pcase-let* ((`(,from ,to ,qid) piece)
                   (section (and qid (gmacs-chat--fragment-section from to turn-id))))
        (if section
            (push (vector section) nodes)
          (push (gmacs-chat--blocks from to turn-id 'markdown) nodes))))
    (apply #'vconcat (nreverse nodes))))

;;;; comint

(defun gmacs-chat--comint-property-mode-p (start end)
  "Return non-nil when comint marked prompts and input with properties.
True unless `comint-use-prompt-regexp' is set or no text from START to
END carries a `field' property, in which case only the prompt regexp
can find prompts."
  (and (not (and (boundp 'comint-use-prompt-regexp)
                 (symbol-value 'comint-use-prompt-regexp)))
       (< start end)
       (text-property-not-all start end 'field nil)))

(defun gmacs-chat--comint-prompt-p (pos property-mode)
  "Return non-nil when the line starting at POS begins with a comint prompt.
With PROPERTY-MODE, by the prompt face or `comint-last-prompt';
otherwise by `comint-prompt-regexp'."
  (let ((p (gmacs-chat--skip-markers
            pos (gmacs-chat--eol pos))))
    (if property-mode
        (or (gmacs-chat--prompt-face-p p)
            (eql p (gmacs-chat--last-prompt-start)))
      (gmacs-chat--regexp-prompt-p p))))

(defun gmacs-chat--comint-boundary-fn (start end)
  "Return a fresh BOUNDARY-FN for the comint buffer region START to END.
A prompt line starts a user turn that continues over multi-line
input; the output that follows is one assistant turn, authored by the
process."
  (let ((property-mode (gmacs-chat--comint-property-mode-p start end))
        (author (gmacs-chat--mode-author major-mode))
        (current-role nil))
    (lambda (pos)
      (let ((eol (gmacs-chat--eol pos)))
        (cond
         ((gmacs-chat--blank-range-p pos eol) nil)
         ((gmacs-chat--comint-prompt-p pos property-mode)
          (setq current-role "user")
          (list :role "user"))
         ((eq (get-text-property pos 'field) 'input)
          (unless (equal current-role "user")
            (setq current-role "user")
            (list :role "user")))
         ((equal current-role "assistant") nil)
         (t
          (setq current-role "assistant")
          (list :role "assistant" :author author)))))))

;;;; eat

(defconst gmacs-chat--claude-tool-regexp
  "\\`[⏺●] \\([A-Za-z][A-Za-z0-9_:.-]*\\(?: [A-Z][A-Za-z]*\\)?\\)\\(?: (MCP)\\)?("
  "Regexp matching a Claude Code tool-call line; group 1 is the tool.")

(defconst gmacs-chat--claude-chrome-regexp
  "\\`\\(?:[╭┌]\\|[─━]\\{4,\\}\\|[ \t]*▐▛\\|[ \t]*\\? for shortcuts\\|[ \t]*⏵⏵\\)"
  "Regexp matching Claude Code interface chrome: boxes, rules, banner, hints.")

(defconst gmacs-chat--shell-prompt-regexp
  "\\`\\(?:([^)\n]\\{1,40\\}) \\)?[^ \t\n]\\{0,60\\}[$#%❯➜] "
  "Fallback prompt regexp for a shell in eat without shell integration.
A run of non-blank characters ending in a prompt character, such as
\"user@host:~/dir$ \", \"~/dir % \" or \"❯ \".")

(defun gmacs-chat--claude-p (start end)
  "Return non-nil when the current eat buffer is running Claude Code.
Decided by the process command line, then by Claude Code's transcript
markers between START and END."
  (let* ((process (get-buffer-process (current-buffer)))
         (command (and process (process-command process))))
    (or (and (consp command)
             (cl-some (lambda (arg) (and (stringp arg) (string-match-p "claude" arg)))
                      command))
        (save-excursion
          (goto-char start)
          (re-search-forward "^[⏺●] \\|Claude Code\\|^╭───" end t)))))

(defun gmacs-chat--claude-classify (text previous)
  "Return the boundary plist for the Claude Code line TEXT, or nil.
PREVIOUS is the text of the line before it, or nil.  Lines that carry
no marker continue the turn above them."
  (cond
   ((string-match gmacs-chat--claude-tool-regexp text)
    (list :role "tool" :author (match-string 1 text)))
   ((string-match-p "\\`[⏺●] Update Todos" text)
    (list :role "tool" :author "Todos"))
   ((string-match-p "\\`[⏺●] " text)
    (list :role "assistant" :author "Claude"))
   ((string-match-p "\\`>\\(?: \\|\\'\\)" text)
    ;; The composer sits between two rules; what is typed there is a
    ;; draft, not a sent message.
    (if (and previous (string-match-p "\\`[─━]\\{4,\\}" previous))
        (list :role "system" :author "Draft")
      (list :role "user")))
   ((string-match-p "\\`[✻✽✶✳✢∴·] .*\\(?:Thinking\\|Thought\\)" text)
    (list :role "assistant" :author "Thinking"))
   ((string-match-p "\\`[✻✽✶✳✢·] [^ \t\n]+…" text)
    (list :role "system" :author "Status"))
   ((string-match-p gmacs-chat--claude-chrome-regexp text)
    (list :role "system"))))

(defun gmacs-chat--eat-shell-prompt-p (bol eol integrated)
  "Return non-nil when the line BOL to EOL starts with a shell prompt.
With INTEGRATED, eat's shell integration marked prompts and only its
`eat--shell-prompt-begin' property counts; otherwise a fallback regexp."
  (if integrated
      (and (< bol (point-max))
           (text-property-any bol (min (point-max) (max eol (1+ bol)))
                              'eat--shell-prompt-begin t))
    (string-match-p gmacs-chat--shell-prompt-regexp
                    (buffer-substring-no-properties bol eol))))

(defun gmacs-chat--eat-boundary-fn (start end)
  "Return a fresh BOUNDARY-FN for the eat buffer region START to END.
Running Claude Code, each marker line starts a turn; running a shell,
each prompt starts a user turn and the output after it one assistant
turn."
  (let ((claude (gmacs-chat--claude-p start end))
        (integrated (and (< start end)
                         (text-property-not-all start end 'eat--shell-prompt-begin nil)))
        (previous nil)
        (current-role nil))
    (lambda (pos)
      (let* ((eol (gmacs-chat--eol pos))
             (text (buffer-substring-no-properties pos eol)))
        (prog1
            (cond
             (claude (gmacs-chat--claude-classify text previous))
             ((gmacs-chat--blank-string-p text) nil)
             ((gmacs-chat--eat-shell-prompt-p pos eol integrated)
              (setq current-role "user")
              (list :role "user"))
             ((equal current-role "assistant") nil)
             (t
              (setq current-role "assistant")
              (list :role "assistant" :author "Output")))
          (setq previous text))))))

(defun gmacs-chat--eat-role-at (pos)
  "Return the role in effect at POS in the current eat buffer, or nil.
Scans back at most `gmacs-chat--role-scan-limit' lines for the line
that started the turn."
  (let ((claude (gmacs-chat--claude-p
                 (max (point-min) (- pos gmacs-chat--flavor-scan-limit))
                 (min (point-max) (+ pos gmacs-chat--flavor-scan-limit))))
        (role nil)
        (lines 0))
    (save-excursion
      (goto-char pos)
      (goto-char (pos-bol))
      (while (and (null role) (< lines gmacs-chat--role-scan-limit))
        (let* ((bol (point))
               (eol (pos-eol))
               (text (buffer-substring-no-properties bol eol))
               (previous (and (> bol (point-min))
                              (save-excursion
                                (forward-line -1)
                                (buffer-substring-no-properties
                                 (point) (pos-eol))))))
          (setq role
                (if claude
                    (plist-get (gmacs-chat--claude-classify text previous) :role)
                  (cond
                   ((gmacs-chat--eat-shell-prompt-p
                     bol eol (text-property-any bol (min (point-max) (1+ eol))
                                                'eat--shell-prompt-begin t))
                    "user")
                   ((not (gmacs-chat--blank-string-p text)) "assistant"))))
          (setq lines (1+ lines))
          (when (or role (<= bol (point-min)))
            (setq lines gmacs-chat--role-scan-limit))
          (forward-line -1))))
    role))

;;;; Role at a position

(defun gmacs-chat-role-at (pos)
  "Return the chat role of the text at POS in the current buffer, or nil.
One of \"user\", \"assistant\", \"system\" or \"tool\".  Decided from
what the owning package left in the buffer: an agent-shell fragment's
qualified id (a group header takes its first member's); a comint
prompt face or `field' property, or a shell-maker marker, which ends
a submitted prompt; in an eat terminal, the nearest turn-starting
line above POS.  Never signals."
  (condition-case nil
      (when (and (integerp pos) (<= (point-min) pos) (< pos (point-max)))
        (let ((state (get-text-property pos 'agent-shell-ui-state))
              (field (get-text-property pos 'field)))
          (cond
           ((gmacs-chat--state-qid pos)
            (let ((member (and (eq (gmacs-chat--alist-get :kind state) 'group)
                               (gmacs-chat--group-member
                                pos (gmacs-chat--state-qid pos)))))
              (plist-get (if member
                             (gmacs-chat--agent-shell-classify
                              (cdr member) (car member) nil)
                           (gmacs-chat--agent-shell-classify state pos nil))
                         :role)))
           ((eq field 'input) "user")
           ((get-text-property pos 'shell-maker--marker) "user")
           ((gmacs-chat--prompt-face-p pos) "user")
           ((get-text-property pos 'eat--shell-prompt-begin) "user")
           ((eq field 'output)
            (if (derived-mode-p 'agent-shell-mode) "system" "assistant"))
           ((derived-mode-p 'eat-mode) (gmacs-chat--eat-role-at pos)))))
    (error nil)))

;;;; Extraction

(defun gmacs-chat--extract (buffer region boundary-fn-maker body-fn)
  "Return the chat extraction result for REGION of BUFFER.
BOUNDARY-FN-MAKER is called with the region's start and end, with
BUFFER current, to make the BOUNDARY-FN; BODY-FN builds each turn's
children (see `gmacs-chat--turn-body-function')."
  (with-current-buffer buffer
    (let* ((bounds (gmacs-chat--region-bounds buffer region))
           (start (car bounds))
           (chat-id (gmacs-make-id gmacs-root-id "chat"))
           (turns (let ((gmacs-chat--turn-body-function body-fn))
                    (gmacs-chat-segment-turns
                     buffer
                     (list :start start :end (cdr bounds) :bufferEnd (point-max))
                     (funcall boundary-fn-maker start (cdr bounds))
                     chat-id))))
      (gmacs-extraction
       :view (gmacs-node-document
              :id gmacs-root-id
              :pos start
              :children (vector (gmacs-node-chat :id chat-id :pos start :turns turns)))
       :category "chat"))))

(defun gmacs-chat--probe (buffer modes confidence &optional feature)
  "Return CONFIDENCE when BUFFER's mode derives from one of MODES, else nil.
With FEATURE, also require that it is loaded.  Never signals."
  (condition-case nil
      (and (buffer-live-p buffer)
           (or (null feature) (featurep feature))
           (with-current-buffer buffer (apply #'derived-mode-p modes))
           confidence)
    (error nil)))

(defun gmacs-chat-probe-agent-shell (buffer)
  "Return 0.95 when BUFFER is an agent-shell conversation, else nil.
Claims `agent-shell-mode' and the read-only viewport, which holds the
same fragments, only when agent-shell is loaded."
  (gmacs-chat--probe buffer '(agent-shell-mode agent-shell-viewport-view-mode)
                     0.95 'agent-shell))

(defun gmacs-chat-extract-agent-shell (buffer region)
  "Return the \"chat\" extraction result for the agent-shell BUFFER over REGION.
Each agent-shell fragment is one turn keyed by its qualified id, an
activity group header joining its first member's turn:
messages and thoughts are assistant turns, tool calls and permission
requests tool turns, status blocks system turns, prompts user turns.
A fragment with a header becomes a section that keeps its fold state,
and code panels become code nodes carrying their language."
  (gmacs-chat--extract buffer region
                       (lambda (_start _end) (gmacs-chat--agent-shell-boundary-fn))
                       #'gmacs-chat--agent-shell-body))

(defun gmacs-chat-probe-eat (buffer)
  "Return 0.90 when BUFFER is an eat terminal, else nil.
An eat buffer running a coding agent is both a terminal and a chat
\(DESIGN.org D4); chat is the better interface, and plain shells read
well as prompt and output turns too."
  (gmacs-chat--probe buffer '(eat-mode) 0.90 'eat))

(defun gmacs-chat--terminal-body (beg end turn-id _info)
  "Return line and code nodes for the terminal turn BEG to END under TURN-ID."
  (gmacs-chat--blocks beg end turn-id 'terminal))

(defun gmacs-chat-extract-eat (buffer region)
  "Return the \"chat\" extraction result for the eat BUFFER over REGION.
Running Claude Code, user, assistant, tool and interface-chrome turns
follow its transcript markers; running a shell, prompts are user turns
and their output assistant turns.  Turn text stays line by line."
  (gmacs-chat--extract buffer region #'gmacs-chat--eat-boundary-fn
                       #'gmacs-chat--terminal-body))

(defun gmacs-chat-probe-comint (buffer)
  "Return 0.75 when BUFFER is a comint conversation, else nil.
A `comint-mode' derivative with a live process, a recorded prompt, a
meaningful `comint-prompt-regexp' or comint's field properties."
  (condition-case nil
      (and (gmacs-chat--probe buffer '(comint-mode) t)
           (with-current-buffer buffer
             (or (get-buffer-process buffer)
                 (gmacs-chat--last-prompt-start)
                 (let ((regexp (and (boundp 'comint-prompt-regexp)
                                    (symbol-value 'comint-prompt-regexp))))
                   (and (stringp regexp) (not (member regexp '("" "^")))))
                 (text-property-not-all (point-min)
                                        (min (point-max) (+ (point-min) 65536))
                                        'field nil)))
           0.75)
    (error nil)))

(defun gmacs-chat-extract-comint (buffer region)
  "Return the \"chat\" extraction result for the comint BUFFER over REGION.
Each prompt and its input is a user turn; the output up to the next
prompt is one assistant turn authored by the process."
  (gmacs-chat--extract buffer region #'gmacs-chat--comint-boundary-fn
                       #'gmacs-chat--terminal-body))

(defun gmacs-chat-turns (model)
  "Return the vector of turn nodes of every chat node in MODEL.
MODEL is a model envelope, an extraction result or a view node.  Used
by the tests to assert on segmentation without walking the tree."
  (let ((root (or (and (consp model) (plist-get model :view)) model))
        (turns nil))
    (when (consp root)
      (gmacs-node-walk root
                       (lambda (node _depth)
                         (when (equal (gmacs-node-type node) "chat")
                           (push (gmacs-node-children node) turns)))))
    (apply #'vconcat (nreverse turns))))

;;;; Registration

(gmacs-register-extractor 'gmacs-extractor-agent-shell
                          :probe #'gmacs-chat-probe-agent-shell
                          :extract #'gmacs-chat-extract-agent-shell
                          :priority 110
                          :category "chat"
                          :label "Agent Shell conversation")

(gmacs-register-extractor 'gmacs-extractor-eat
                          :probe #'gmacs-chat-probe-eat
                          :extract #'gmacs-chat-extract-eat
                          :priority 105
                          :category "chat"
                          :label "Terminal (eat) conversation")

(gmacs-register-extractor 'gmacs-extractor-comint-chat
                          :probe #'gmacs-chat-probe-comint
                          :extract #'gmacs-chat-extract-comint
                          :priority 70
                          :category "chat"
                          :label "Shell or REPL conversation")

(provide 'gmacs-chat)

;;; gmacs-chat.el ends here
