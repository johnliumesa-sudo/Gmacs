;;; gmacs-vcs.el --- Magit, diff and git-log chart extractors for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; The version-control category of Gmacs (API.org section 10.10).
;;
;; Four things live here:
;;
;; - A unified-diff parser, `gmacs-vcs-parse-diff', which is pure on a
;;   string so it is testable with no repository, and the diff extractor
;;   built on it (`gmacs-extractor-diff', priority 20).  It understands
;;   "diff --git", "---"/"+++", "@@ -a,b +c,d @@" and the rename, copy,
;;   new-file, deleted-file, mode and binary headers.  Hunk membership is
;;   decided by the hunk's own line counts, so a removed line that happens
;;   to read "--- foo" is never mistaken for a file header.
;;
;; - The magit-status extractor (`gmacs-extractor-magit-status', priority
;;   100).  It walks the live `magit-root-section' tree into nested
;;   "section" nodes, using only `eieio-oref' on the documented slots, and
;;   falls back to a heading-by-blank-line reading of the text when no
;;   section tree is present (a captured fixture, or a magit that changed
;;   its internals).
;;
;; - Two charts computed from `git log' (DESIGN.org section 12): commit
;;   activity over time and per-file churn.  They are derived from git
;;   rather than from magit internals, so they work in any git work tree.
;;
;; - The generic table-to-chart conversion, mirroring the browser's local
;;   chart toggle so that the elisp and the browser agree on the column
;;   typing rule.
;;
;; Magit is a soft dependency (API.org section 1).  Nothing here requires
;; it; every magit symbol is reached through `fboundp' or
;; `bound-and-true-p', and on a machine without magit the magit extractor
;; simply never claims.
;;
;; Content accounting (invariant I2) -- a contract gap.  A diff node does
;; not carry the text of file headers, hunk headers or the +/- markers as
;; node text: they are represented structurally (:path, :status, :header,
;; :kind), and `gmacs-node-text' (API.org 4.8) does not emit those fields.
;; API.org 4.8 defines `gmacs-record-opaque-range' only for html nodes, so
;; strictly the contract has no way to account for diff structure.  Until
;; the contract owner either makes `gmacs-node-text' emit :path and
;; :header or extends 4.8 to diff structural ranges, the diff extractor
;; records exactly those header lines and marker columns as opaque, so
;; `gmacs-test-no-content-loss' can tell a structurally represented header
;; from lost text.  Every other character of the region is node text.
;; This is a recorded deviation, not settled behaviour.
;;
;; Git is run through `process-file' with an explicit argument list, never
;; a shell string, inside `with-timeout' (`gmacs-vcs-git-timeout', 5.0
;; seconds by default), as API.org 10.10 requires.  Because a local
;; `process-file' is `call-process', which runs no timers while it waits,
;; `with-timeout' alone could not interrupt it; for a local directory the
;; call is therefore routed through a handler scoped to that one
;; `process-file' call, which runs git asynchronously and kills it at the
;; deadline (see `gmacs--vcs-process-file-handler').  Successful results
;; are cached for a minute per directory; a failed git run (timeout,
;; oversized output) is never cached.  The chart pass of one render shares
;; a single deadline, so it costs at most one `gmacs-vcs-git-timeout', and
;; a repository where git is slow is skipped by the render path for ten
;; minutes.
;;
;; Paths that are not valid UTF-8 never reach a node as raw bytes: git's
;; quoted form is kept instead, so every model stays serialisable.
;;
;; DESIGN.org section 12 gate (API.org 10.10).  Section 12 is still pending
;; user approval (VERIFICATION.org), so no chart is emitted into a default
;; view model: the chart functions exist and are callable, but the magit
;; extractor emits charts only when the internal variable
;; `gmacs--vcs-charts-enabled' is non-nil, and it defaults to nil.  Turn it
;; on only once section 12 is approved and API.org 10.10 and 12 are
;; revised accordingly.  Even then charts are emitted only for a live
;; magit buffer in a local repository, never for a replayed fixture.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'gmacs-core)
(require 'gmacs-actions nil t)

;;;; Forward declarations

;; `gmacs-vcs-git-timeout' is named by API.org 10.10.  Like every
;; customization variable it belongs to gmacs-settings.el, so it is only
;; declared special here and read through `gmacs--vcs-git-timeout'.
(defvar gmacs-vcs-git-timeout)

;; Magit's buffer-local root section, read only through `bound-and-true-p'.
(defvar magit-root-section)

(declare-function eieio-oref "eieio-core" (obj slot))
(declare-function gmacs-actions-for-buffer "gmacs-actions" (buffer &optional pos))
(declare-function gmacs-actions-binding "gmacs-actions" (command buffer))
(declare-function gmacs-actions-curated "gmacs-actions" (category))
(declare-function gmacs-actions-register-curated "gmacs-actions" (category specs))

;;;; Internal configuration

(defvar gmacs--vcs-charts-enabled nil
  "Non-nil means the magit-status view model carries git-log charts.
This is the DESIGN.org section 12 gate of API.org 10.10: until section
12 is approved no default view model carries a chart, so it is nil.  It
is an internal variable rather than a `defcustom' because only
gmacs-settings.el may define customization variables.")

(defconst gmacs--vcs-root-id "r"
  "The id of the root document node, the literal of API.org 4.5.")

(defconst gmacs--vcs-chart-kinds '("bar" "line")
  "The chart kinds of API.org 4.2.")

(defconst gmacs--vcs-default-git-timeout 5.0
  "Seconds a git invocation may run when `gmacs-vcs-git-timeout' is unset.")

(defconst gmacs--vcs-git-max-output (* 16 1024 1024)
  "Largest git output, in characters, that Gmacs will read.
Git is killed beyond this, so a pathological repository cannot make the
daemon allocate without bound.")

(defconst gmacs--vcs-max-path-line 4096
  "Longest \"diff --git\" path field, in characters, that is parsed.
Longer ones are left to the \"---\"/\"+++\" headers, which keeps the
regexp matcher far from its backtracking limit.")

(defconst gmacs--vcs-slow-backoff 600.0
  "Seconds the magit extractor skips charts for a repository after git timed out.
A repository where git cannot answer within `gmacs-vcs-git-timeout' would
otherwise stall every render; an explicit call to a chart function still
runs git.")

(defconst gmacs--vcs-slow-render-seconds 1.0
  "Seconds of chart computation after which the render path backs off.
See `gmacs--vcs-slow-backoff'.")

(defconst gmacs--vcs-max-days 3650
  "Upper bound on the DAYS argument of `gmacs-vcs-commit-activity'.")

(defconst gmacs--vcs-max-top-n 200
  "Upper bound on the N argument of `gmacs-vcs-file-churn'.")

(defconst gmacs--vcs-cache-ttl 60.0
  "Seconds a git-derived chart is reused before git is run again.")

(defconst gmacs--vcs-cache-max-entries 64
  "Size at which the chart cache is emptied rather than grown.")

(defconst gmacs--vcs-context-search-limit 200000
  "Characters searched backwards for the file a region-initial hunk belongs to.")

(defvar gmacs--vcs-cache (make-hash-table :test 'equal)
  "Cache of git-derived chart nodes.
Keys are (FUNCTION DIRECTORY ARG); values are (TIME . NODE-OR-NIL).")

(defvar gmacs--vcs-slow (make-hash-table :test 'equal)
  "Directories where git last timed out, mapped to the `float-time' it did.")

(defvar gmacs--vcs-git-failed nil
  "Set to non-nil by `gmacs--vcs-git' when git could not give an answer.
That is a timeout, oversized output, a missing git or an error, as
opposed to git answering with a non-zero exit.  `gmacs--vcs-cached'
binds it around a computation and does not cache a result computed
while it was set, so a transient failure is retried at the next call.")

(defvar gmacs--vcs-pass-deadline nil
  "The `float-time' by which the current chart pass must finish, or nil.
Bound by `gmacs--vcs-repo-charts' so that the git runs of one render
share one `gmacs-vcs-git-timeout' instead of each having their own.")

(defun gmacs--vcs-git-timeout ()
  "Return the git timeout in seconds, a positive number."
  (let ((value (and (boundp 'gmacs-vcs-git-timeout)
                    (symbol-value 'gmacs-vcs-git-timeout))))
    (if (and (numberp value) (> value 0)) value gmacs--vcs-default-git-timeout)))

;;;; Small helpers

(defun gmacs--vcs-buffer (buffer)
  "Return BUFFER as a live buffer, or nil.
BUFFER may be a buffer object or a buffer name."
  (let ((buf (cond ((bufferp buffer) buffer)
                   ((stringp buffer) (get-buffer buffer))
                   (t nil))))
    (and (buffer-live-p buf) buf)))

(defun gmacs--vcs-region (buffer region)
  "Return REGION validated and clamped to BUFFER's accessible portion.
A missing or malformed REGION is replaced by `gmacs-region-for-buffer'.
The result is a fresh (:start N :end N :bufferEnd N) plist with START
not after END."
  (with-current-buffer buffer
    (let* ((given (and (listp region)
                       (integerp (plist-get region :start))
                       (integerp (plist-get region :end))
                       region))
           (base (or given (gmacs-region-for-buffer buffer)))
           (start (max (point-min) (min (point-max) (plist-get base :start))))
           (end (max start (min (point-max) (plist-get base :end)))))
      (list :start start :end end :bufferEnd (point-max)))))

(defun gmacs--vcs-blank-p (string)
  "Return non-nil when STRING is empty or only whitespace."
  (string-match-p "\\`[ \t\n\r\f\v]*\\'" string))

(defun gmacs--vcs-lines (beg end parent-id)
  "Return a list of line nodes for BEG..END under PARENT-ID.
Lines that are empty or only whitespace are omitted: they carry no
content, and invariant I2 compares modulo whitespace."
  (if (>= beg end)
      nil
    (cl-remove-if (lambda (line)
                    (gmacs--vcs-blank-p (gmacs-node-text line)))
                  (append (gmacs-lines-in-region beg end parent-id) nil))))

(defun gmacs--vcs-first-doc-line (command)
  "Return the first line of COMMAND's documentation, or nil."
  (let ((doc (condition-case nil (documentation command t) (error nil))))
    (and (stringp doc)
         (let ((line (car (split-string doc "\n"))))
           (and line (not (string-empty-p line)) line)))))

(defun gmacs--vcs-binding (command buffer)
  "Return the key description bound to COMMAND in BUFFER, or nil."
  (condition-case nil
      (if (fboundp 'gmacs-actions-binding)
          (let ((binding (gmacs-actions-binding command buffer)))
            (and (stringp binding) binding))
        (with-current-buffer buffer
          (let ((keys (where-is-internal command nil t)))
            (and keys (key-description keys)))))
    (error nil)))

;;;; Unified diff parsing

(defconst gmacs--vcs-hunk-header-regexp
  (concat "\\`@@ -\\([0-9]\\{1,9\\}\\)\\(?:,\\([0-9]\\{1,9\\}\\)\\)?"
          " \\+\\([0-9]\\{1,9\\}\\)\\(?:,\\([0-9]\\{1,9\\}\\)\\)? @@")
  "Regexp matching a unified hunk header and capturing its four numbers.
Numbers are limited to nine digits so that hostile input cannot produce
a bignum line number.")

(defconst gmacs--vcs-extended-header-regexp
  (concat "\\`\\(?:index \\|old mode \\|new mode \\|deleted file mode "
          "\\|new file mode \\|similarity index \\|dissimilarity index "
          "\\|rename from \\|rename to \\|copy from \\|copy to "
          "\\|Binary files .* differ\\'\\|GIT binary patch\\'\\)")
  "Regexp matching the git extended header lines that follow \"diff --git\".")

(defun gmacs--vcs-split-lines (text)
  "Return a vector of (BEG . END) offsets, one per line of TEXT.
END excludes the newline.  A final newline does not start an empty
line; an empty TEXT has no lines."
  (let ((lines nil)
        (start 0)
        (length (length text)))
    (while (< start length)
      (let ((newline (string-search "\n" text start)))
        (push (cons start (or newline length)) lines)
        (setq start (if newline (1+ newline) length))))
    (vconcat (nreverse lines))))

(defun gmacs--vcs-raw-bytes-p (string)
  "Return non-nil when STRING holds a raw-byte (eight-bit) character.
Such a character is not Unicode, so no JSON encoder can carry it.  A
unibyte STRING holding a byte above 127 counts too."
  (and (stringp string)
       (seq-some (lambda (char) (> char (max-char t)))
                 (if (multibyte-string-p string)
                     string
                   (string-to-multibyte string)))))

(defun gmacs--vcs-safe-string (string)
  "Return STRING with every raw-byte character written as a \\ooo escape.
Any other STRING, and any non-string, is returned unchanged.  Used for
the fields a node carries that are not source text (paths, headers), so
that a non-UTF-8 name can never make a model unserialisable."
  (if (and (stringp string) (gmacs--vcs-raw-bytes-p string))
      (mapconcat (lambda (char)
                   (if (> char (max-char t))
                       (format "\\%03o" (- char #x3fff00))
                     (char-to-string char)))
                 (if (multibyte-string-p string)
                     string
                   (string-to-multibyte string))
                 "")
    string))

(defun gmacs--vcs-unquote-path (path)
  "Return PATH with git's C-style quoting removed.
A quoted path is read as an elisp string literal, which never evaluates
anything, and its octal escapes are decoded as UTF-8.  When they are not
valid UTF-8 (a Latin-1 file name, say) PATH is returned still quoted,
because a raw byte cannot be carried by a node."
  (if (and (>= (length path) 2)
           (eq (aref path 0) ?\")
           (eq (aref path (1- (length path))) ?\"))
      (condition-case nil
          (let* ((value (car (read-from-string path)))
                 (decoded (and (stringp value)
                               (if (multibyte-string-p value)
                                   value
                                 (decode-coding-string value 'utf-8)))))
            (if (and decoded (not (gmacs--vcs-raw-bytes-p decoded)))
                decoded
              path))
        (error path))
    path))

(defun gmacs--vcs-header-path (rest)
  "Return the path named by REST of a \"---\" or \"+++\" line, or nil.
A trailing tab-separated timestamp is dropped, quoting is removed, and
/dev/null yields nil."
  (let* ((trimmed (string-trim-right rest "[ \t\r]+"))
         (path (if (and (> (length trimmed) 0) (eq (aref trimmed 0) ?\"))
                   trimmed
                 (car (split-string trimmed "\t"))))
         (path (gmacs--vcs-unquote-path (or path ""))))
    (if (or (string-empty-p path) (equal path "/dev/null")) nil path)))

(defun gmacs--vcs-strip-prefix (path)
  "Return PATH without a git one-letter prefix such as \"a/\" or \"b/\".
A path still in git's quoted form (not valid UTF-8) loses the prefix
inside its quotes."
  (cond ((not (stringp path)) path)
        ((string-match "\\`[a-z]/" path) (substring path 2))
        ((string-match "\\`\"[a-z]/" path) (concat "\"" (substring path 3)))
        (t path)))

(defun gmacs--vcs-git-line-paths (rest)
  "Return (OLD . NEW) parsed from REST of a \"diff --git\" line, or nil.
Handles quoted paths and the symmetric unquoted \"a/P b/P\" form.  A
REST longer than `gmacs--vcs-max-path-line' is not parsed, and nil is
returned, so the regexp matcher can never overflow its stack; the file's
\"---\"/\"+++\" headers still name it."
  (when (and (stringp rest) (<= (length rest) gmacs--vcs-max-path-line))
    (condition-case nil
        (when (string-match
               "\\`\\(\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\|[^ ]+\\) \\(\".*\"\\|.+\\)\\'"
               rest)
          (let ((old (match-string 1 rest))
                (new (match-string 2 rest))
                (length (length rest)))
            ;; Unquoted paths may contain spaces; prefer the symmetric split.
            (when (and (not (eq (aref rest 0) ?\"))
                       (cl-oddp length)
                       (eq (aref rest (/ length 2)) ?\s))
              (let ((left (substring rest 0 (/ length 2)))
                    (right (substring rest (1+ (/ length 2)))))
                (when (equal (gmacs--vcs-strip-prefix left)
                             (gmacs--vcs-strip-prefix right))
                  (setq old left new right))))
            (cons (gmacs--vcs-unquote-path old) (gmacs--vcs-unquote-path new))))
      (error nil))))

(defun gmacs--vcs-new-file (offset)
  "Return a fresh mutable file record starting at OFFSET."
  (list :offset offset :git nil :minus nil :plus nil :minus-seen nil
        :plus-seen nil :git-old nil :git-new nil :rename-from nil
        :rename-to nil :copy-from nil :copy-to nil :new-mode nil
        :deleted-mode nil :hunks nil))

(defun gmacs--vcs-file-header (file line)
  "Record the extended header LINE into the mutable FILE record."
  (cond
   ((string-prefix-p "rename from " line)
    (plist-put file :rename-from (gmacs--vcs-unquote-path (substring line 12))))
   ((string-prefix-p "rename to " line)
    (plist-put file :rename-to (gmacs--vcs-unquote-path (substring line 10))))
   ((string-prefix-p "copy from " line)
    (plist-put file :copy-from (gmacs--vcs-unquote-path (substring line 10))))
   ((string-prefix-p "copy to " line)
    (plist-put file :copy-to (gmacs--vcs-unquote-path (substring line 8))))
   ((string-prefix-p "new file mode " line) (plist-put file :new-mode t))
   ((string-prefix-p "deleted file mode " line) (plist-put file :deleted-mode t))
   (t file)))

(defun gmacs--vcs-file-paths (file)
  "Return (:path PATH :old-path OLD :status STATUS) for the FILE record."
  (let* ((git (plist-get file :git))
         (strip (lambda (path)
                  (if (and git (stringp path)) (gmacs--vcs-strip-prefix path) path)))
         (minus-null (and (plist-get file :minus-seen) (null (plist-get file :minus))))
         (plus-null (and (plist-get file :plus-seen) (null (plist-get file :plus))))
         (minus (funcall strip (plist-get file :minus)))
         (plus (funcall strip (plist-get file :plus)))
         (git-old (funcall strip (plist-get file :git-old)))
         (git-new (funcall strip (plist-get file :git-new))))
    ;; Plain "diff -u" output carries no "diff --git" line; strip a/ and b/
    ;; only when both sides visibly use distinct one-letter prefixes.
    (when (and (not git) (stringp minus) (stringp plus)
               (string-match-p "\\`[a-z]/" minus)
               (string-match-p "\\`[a-z]/" plus)
               (not (eq (aref minus 0) (aref plus 0))))
      (setq minus (gmacs--vcs-strip-prefix minus)
            plus (gmacs--vcs-strip-prefix plus)))
    (cond
     ((or (plist-get file :rename-from) (plist-get file :rename-to))
      (list :path (or (plist-get file :rename-to) plus git-new "")
            :old-path (or (plist-get file :rename-from) minus git-old)
            :status "renamed"))
     ((or (plist-get file :new-mode) minus-null)
      (list :path (or plus (plist-get file :copy-to) git-new minus "")
            :old-path (plist-get file :copy-from)
            :status "added"))
     ((or (plist-get file :deleted-mode) plus-null)
      (list :path (or minus git-old plus "")
            :old-path nil
            :status "removed"))
     ((or (plist-get file :copy-from) (plist-get file :copy-to))
      (list :path (or (plist-get file :copy-to) plus git-new "")
            :old-path (plist-get file :copy-from)
            :status "added"))
     (t
      (let ((path (or plus minus git-new git-old "")))
        (list :path path
              :old-path (let ((old (or minus git-old)))
                          (and old (not (equal old path)) old))
              :status "modified"))))))

(defun gmacs--vcs-scan-diff (text &optional context-path)
  "Scan the unified diff TEXT into segments and opaque ranges.
Returns (SEGMENTS . OPAQUE).  SEGMENTS is a list, in text order, of
\(text BEG . END) for a line the diff grammar does not cover, and
\(file . RECORD) for a parsed file.  OPAQUE is a list of (BEG . END)
offsets covering the header lines and +/- markers that the file
records represent structurally rather than as text.

CONTEXT-PATH names the file that hunks appearing before any file header
belong to; it is used when TEXT starts in the middle of a file.  A hunk
that appears after a file was closed by an unparsed line belongs to that
file instead.

Hunk membership follows the hunk's own line counts, with two repairs for
counts that are wrong (hand-edited or tool-generated patches): +, - and
space lines after an exhausted hunk still belong to it, and a
\"---\"/\"+++\"/\"@@\" triple that the remaining counts cannot be
consumed by starts a new file rather than being swallowed as body."
  (let* ((lines (gmacs--vcs-split-lines text))
         (count (length lines))
         (segments nil)
         (opaque nil)
         (file nil)
         (hunk nil)
         (last-path nil)
         (old-left 0) (new-left 0)
         (old-line 0) (new-line 0)
         (i 0))
    (cl-labels
        ((line-at (n) (let ((range (aref lines n)))
                        (substring text (car range) (cdr range))))
         (clean (s) (string-trim-right s "\r"))
         (opaque-line (n) (push (cons (car (aref lines n)) (cdr (aref lines n)))
                                opaque))
         (close-hunk ()
           (when hunk
             (plist-put hunk :lines (nreverse (plist-get hunk :lines)))
             (plist-put file :hunks (cons hunk (plist-get file :hunks)))
             (setq hunk nil)))
         (close-file ()
           (close-hunk)
           (when file
             (plist-put file :hunks (nreverse (plist-get file :hunks)))
             (let ((path (plist-get (gmacs--vcs-file-paths file) :path)))
               (setq last-path (and (stringp path) (not (string-empty-p path))
                                    path)))
             (push (cons 'file file) segments)
             (setq file nil)))
         (start-file (n)
           (close-file)
           (setq file (gmacs--vcs-new-file (car (aref lines n)))))
         (add-line (n kind marker old new body)
           (let ((offset (car (aref lines n))))
             (when marker
               (push (cons offset (1+ offset)) opaque))
             (plist-put hunk :lines
                        (cons (list :offset offset :kind kind
                                    :old old :new new :text (clean body))
                              (plist-get hunk :lines)))))
         (minus-plus-pair-p (n)
           (and (< (1+ n) count)
                (string-prefix-p "--- " (line-at n))
                (string-prefix-p "+++ " (line-at (1+ n)))))
         (file-header-in-hunk-p (n)
           ;; Inside a hunk whose counts are not yet exhausted, a
           ;; "---"/"+++" pair followed by a hunk header is a new file
           ;; unless consuming the pair as body would exactly finish the
           ;; hunk (a removed "-- x" and an added "++ y" as its last lines).
           (and (minus-plus-pair-p n)
                (< (+ n 2) count)
                (string-prefix-p "@@ -" (line-at (+ n 2)))
                (not (and (= old-left 1) (= new-left 1)))))
         (try-hunk-header (n)
           (let ((line (line-at n)))
             (when (string-match gmacs--vcs-hunk-header-regexp line)
               (let ((os (string-to-number (match-string 1 line)))
                     (oc (if (match-string 2 line)
                             (string-to-number (match-string 2 line)) 1))
                     (ns (string-to-number (match-string 3 line)))
                     (nc (if (match-string 4 line)
                             (string-to-number (match-string 4 line)) 1)))
                 (close-hunk)
                 (unless file
                   (setq file (gmacs--vcs-new-file (car (aref lines n))))
                   (plist-put file :plus (or last-path context-path)))
                 (setq hunk (list :offset (car (aref lines n))
                                  :header (clean line)
                                  :old-start os :old-count oc
                                  :new-start ns :new-count nc
                                  :lines nil)
                       old-left oc new-left nc
                       old-line os new-line ns)
                 (opaque-line n)
                 t))))
         (text-line (n)
           (close-file)
           (push (cons 'text (aref lines n)) segments)))
      (while (< i count)
        (let ((line (line-at i))
              (consumed t))
          (cond
           ;; Inside a hunk the counts decide; this must come first.
           ((and hunk (or (> old-left 0) (> new-left 0))
                 (cond
                  ((string-prefix-p "\\" line)
                   (add-line i "context" nil nil nil line) t)
                  ((file-header-in-hunk-p i) nil)
                  ((and (string-prefix-p "-" line) (> old-left 0))
                   (add-line i "removed" t old-line nil (substring line 1))
                   (setq old-left (1- old-left) old-line (1+ old-line)) t)
                  ((and (string-prefix-p "+" line) (> new-left 0))
                   (add-line i "added" t nil new-line (substring line 1))
                   (setq new-left (1- new-left) new-line (1+ new-line)) t)
                  ((or (string-prefix-p " " line) (string-empty-p line)
                       (equal line "\r"))
                   (add-line i "context" nil old-line new-line
                             (if (string-empty-p line) "" (substring line 1)))
                   (setq old-left (max 0 (1- old-left))
                         new-left (max 0 (1- new-left))
                         old-line (1+ old-line) new-line (1+ new-line))
                   t)
                  (t nil))))
           ;; "\ No newline at end of file" just after a hunk's last line.
           ((and hunk (string-prefix-p "\\" line))
            (add-line i "context" nil nil nil line))
           ((string-prefix-p "diff " line)
            (start-file i)
            (when (string-prefix-p "diff --git " line)
              (plist-put file :git t)
              (let ((paths (gmacs--vcs-git-line-paths
                            (clean (substring line 11)))))
                (plist-put file :git-old (car paths))
                (plist-put file :git-new (cdr paths))))
            (opaque-line i))
           ((and file (not hunk) (string-match-p gmacs--vcs-extended-header-regexp line))
            (gmacs--vcs-file-header file (clean line))
            (opaque-line i))
           ((and (string-prefix-p "--- " line)
                 (or (minus-plus-pair-p i)
                     (and file (not hunk) (not (plist-get file :minus-seen)))))
            (when (or (null file) hunk (plist-get file :minus-seen))
              (start-file i))
            (plist-put file :minus (gmacs--vcs-header-path (substring line 4)))
            (plist-put file :minus-seen t)
            (opaque-line i))
           ((and file (not hunk) (string-prefix-p "+++ " line)
                 (not (plist-get file :plus-seen)))
            (plist-put file :plus (gmacs--vcs-header-path (substring line 4)))
            (plist-put file :plus-seen t)
            (opaque-line i))
           ((try-hunk-header i))
           ;; A hunk whose counts were too small: its extra +, - and space
           ;; lines still belong to it.  A mail signature ("-- ") does not.
           ((and hunk (not (string-match-p "\\`-- ?\r?\\'" line))
                 (string-match-p "\\`[-+ ]" line))
            (pcase (aref line 0)
              (?- (add-line i "removed" t old-line nil (substring line 1))
                  (setq old-line (1+ old-line)))
              (?+ (add-line i "added" t nil new-line (substring line 1))
                  (setq new-line (1+ new-line)))
              (_ (add-line i "context" nil old-line new-line (substring line 1))
                 (setq old-line (1+ old-line) new-line (1+ new-line)))))
           (t (setq consumed nil)))
          (unless consumed
            (text-line i))
          (setq i (1+ i))))
      (close-file))
    (cons (nreverse segments) (nreverse opaque))))

(defun gmacs--vcs-build-file (record start diff-id)
  "Return a diff-file node for the scanned RECORD under DIFF-ID.
START is the buffer position of the scanned text's first character, so
a node's :pos is START plus its offset."
  (let* ((paths (gmacs--vcs-file-paths record))
         (path (gmacs--vcs-safe-string (plist-get paths :path)))
         (file-id (gmacs-make-id diff-id path))
         (hunks
          (mapcar
           (lambda (hunk)
             (let ((hunk-id (gmacs-make-id
                             file-id (format "h%d-%d" (plist-get hunk :old-start)
                                             (plist-get hunk :new-start)))))
               (gmacs-diff-hunk
                :id hunk-id
                :pos (+ start (plist-get hunk :offset))
                :header (gmacs--vcs-safe-string (plist-get hunk :header))
                :old-start (plist-get hunk :old-start)
                :old-count (plist-get hunk :old-count)
                :new-start (plist-get hunk :new-start)
                :new-count (plist-get hunk :new-count)
                :lines (vconcat
                        (mapcar
                         (lambda (line)
                           (let ((pos (+ start (plist-get line :offset))))
                             (gmacs-diff-line
                              :id (gmacs-make-id hunk-id (gmacs-pos-key pos))
                              :pos pos
                              :kind (plist-get line :kind)
                              :old-line (plist-get line :old)
                              :new-line (plist-get line :new)
                              :text (plist-get line :text))))
                         (plist-get hunk :lines))))))
           (plist-get record :hunks))))
    (gmacs-diff-file :id file-id
                     :pos (+ start (plist-get record :offset))
                     :path path
                     :old-path (gmacs--vcs-safe-string (plist-get paths :old-path))
                     :status (plist-get paths :status)
                     :hunks (vconcat hunks))))

(defun gmacs--vcs-build-diff (records start parent-id)
  "Return a diff node holding the file RECORDS, under PARENT-ID.
START is as for `gmacs--vcs-build-file'."
  (let ((diff-id (gmacs-make-id parent-id "diff")))
    (gmacs-node-diff
     :id diff-id
     :pos (if records (+ start (plist-get (car records) :offset)) start)
     :files (vconcat (mapcar (lambda (record)
                               (gmacs--vcs-build-file record start diff-id))
                             records)))))

(defun gmacs-vcs-parse-diff (text start parent-id)
  "Parse the unified diff TEXT into a \"diff\" node under PARENT-ID.
START is the buffer position of TEXT's first character; every node's
:pos is START plus its offset into TEXT.  PARENT-ID is the parent node's
id, or nil.

Understands \"diff --git\" headers, \"---\"/\"+++\" pairs with optional
timestamps, \"@@ -a,b +c,d @@\" hunks, and the rename, copy, new-file,
deleted-file, mode and binary headers.  A diff-line's :text excludes its
+, - or space marker, which the browser derives from :kind.  Lines the
grammar does not cover, such as a commit message before the first file,
are not part of the diff node.

Pure: it reads no buffer and records nothing, so it is testable with no
repository."
  (unless (stringp text)
    (gmacs-error "Gmacs: gmacs-vcs-parse-diff needs a string, got %S" text))
  (unless (integerp start)
    (gmacs-error "Gmacs: gmacs-vcs-parse-diff needs an integer START, got %S" start))
  (let* ((plain (substring-no-properties text))
         (scan (gmacs--vcs-scan-diff plain))
         (records (delq nil (mapcar (lambda (segment)
                                      (and (eq (car segment) 'file) (cdr segment)))
                                    (car scan)))))
    (gmacs--vcs-build-diff records start parent-id)))

;;;; The diff extractor

(defconst gmacs--vcs-diff-start-regexp
  (concat "\\(?:diff --git \\|diff -\\|--- [^\n]*\n\\+\\+\\+ "
          "\\|@@ -[0-9]+\\(?:,[0-9]+\\)? \\+[0-9]\\)")
  "Regexp that, at the start of a line, means a unified diff begins there.")

(defun gmacs--vcs-diff-start-at-p (pos)
  "Return non-nil when the line containing POS begins a unified diff."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (looking-at-p gmacs--vcs-diff-start-regexp)))

(defun gmacs-vcs-probe-diff (buffer)
  "Return 0.85 when BUFFER holds a unified diff, else nil.
BUFFER claims when its major mode derives from `diff-mode', or when its
text, at the start of the buffer or of the region Gmacs would render,
begins with a diff header.  Never signals, never moves point."
  (condition-case nil
      (let ((buf (gmacs--vcs-buffer buffer)))
        (and buf
             (with-current-buffer buf
               (save-excursion
                 (save-restriction
                   (widen)
                   (and (or (derived-mode-p 'diff-mode)
                            (gmacs--vcs-diff-start-at-p (point-min))
                            (let ((start (plist-get (gmacs-region-for-buffer buf)
                                                    :start)))
                              (and (integerp start)
                                   (gmacs--vcs-diff-start-at-p start))))
                        0.85))))))
    (error nil)))

(defun gmacs--vcs-context-path (pos)
  "Return the path of the diff file whose header precedes POS, or nil.
Used when a region starts inside a file, so its first hunks still know
which file they belong to.  Searches a bounded distance backwards."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (let ((limit (max (point-min) (- (point) gmacs--vcs-context-search-limit))))
      (when (re-search-backward "^\\(\\+\\+\\+ \\|diff --git \\)\\(.*\\)$" limit t)
        (let ((kind (match-string-no-properties 1))
              (rest (match-string-no-properties 2)))
          (if (equal kind "+++ ")
              (let ((path (gmacs--vcs-header-path rest)))
                (and path (gmacs--vcs-strip-prefix path)))
            (let ((paths (gmacs--vcs-git-line-paths rest)))
              (and paths (gmacs--vcs-strip-prefix (cdr paths))))))))))

(defun gmacs-vcs-extract-diff (buffer region)
  "Return the extraction result for the unified diff in BUFFER over REGION.
The category is \"diff\".  The document holds, in buffer order, \"line\"
nodes for text outside the diff grammar (a commit message, say) and one
\"diff\" node per run of consecutive files.  The buffer ranges of file
headers, hunk headers and +/- markers are recorded with
`gmacs-record-opaque-range', because they are represented structurally
rather than as node text (invariant I2)."
  (let ((buf (gmacs--vcs-buffer buffer)))
    (unless buf
      (gmacs-error "Gmacs: no live buffer %S to extract" buffer))
    (with-current-buffer buf
      (save-excursion
        (save-restriction
          (widen)
          (let* ((reg (gmacs--vcs-region buf region))
                 (start (plist-get reg :start))
                 (end (plist-get reg :end))
                 (text (buffer-substring-no-properties start end))
                 (context (and (> start (point-min))
                               (gmacs--vcs-context-path start)))
                 (scan (gmacs--vcs-scan-diff text context))
                 (children nil)
                 (pending nil))
            (dolist (range (cdr scan))
              (gmacs-record-opaque-range (+ start (car range)) (+ start (cdr range))))
            (cl-flet ((flush ()
                        (when pending
                          (push (gmacs--vcs-build-diff (nreverse pending) start
                                                       gmacs--vcs-root-id)
                                children)
                          (setq pending nil))))
              (dolist (segment (car scan))
                (if (eq (car segment) 'file)
                    (push (cdr segment) pending)
                  (flush)
                  (dolist (line (gmacs--vcs-lines (+ start (cadr segment))
                                                  (+ start (cddr segment))
                                                  gmacs--vcs-root-id))
                    (push line children))))
              (flush))
            (gmacs-extraction
             :view (gmacs-node-document :id gmacs--vcs-root-id
                                        :pos start
                                        :children (vconcat (nreverse children)))
             :category "diff")))))))

;;;; The magit-status extractor

(defun gmacs--vcs-slot (section slot)
  "Return SLOT of the magit SECTION object, or nil when unavailable.
Only `eieio-oref' is used, and any error, including an unbound slot,
yields nil."
  (and section
       (fboundp 'eieio-oref)
       (condition-case nil (eieio-oref section slot) (error nil))))

(defun gmacs--vcs-position (value)
  "Return VALUE as a buffer position integer, or nil.
Magit stores section boundaries as markers or integers."
  (cond ((integerp value) value)
        ((and (markerp value) (marker-buffer value)) (marker-position value))
        (t nil)))

(defun gmacs--vcs-section-range (section)
  "Return (START CONTENT END) of the magit SECTION, or nil when malformed."
  (let ((start (gmacs--vcs-position (gmacs--vcs-slot section 'start)))
        (content (gmacs--vcs-position (gmacs--vcs-slot section 'content)))
        (end (gmacs--vcs-position (gmacs--vcs-slot section 'end))))
    (and start end (< start end)
         (list start (and content (<= start content) (<= content end) content) end))))

(defun gmacs--vcs-sorted-sections (sections)
  "Return the well-formed magit SECTIONS sorted by start position."
  (sort (cl-remove-if-not #'gmacs--vcs-section-range
                          (if (listp sections) (copy-sequence sections) nil))
        (lambda (a b)
          (< (car (gmacs--vcs-section-range a))
             (car (gmacs--vcs-section-range b))))))

(defun gmacs--vcs-magit-nodes (beg end sections parent-id level)
  "Return nodes covering BEG..END, with magit SECTIONS as section nodes.
Text not inside any section becomes line nodes under PARENT-ID.  A
section whose heading lies inside BEG..END becomes a \"section\" node at
LEVEL; one whose heading lies before BEG is flattened, so no text
outside the range is ever emitted.  Every character of BEG..END is
accounted for exactly once."
  (let ((cursor beg)
        (nodes nil))
    (dolist (section (gmacs--vcs-sorted-sections sections))
      (pcase-let ((`(,s-start ,_s-content ,s-end) (gmacs--vcs-section-range section)))
        (let ((from (max s-start cursor))
              (to (min s-end end)))
          (when (< from to)
            (setq nodes (nconc (nreverse (gmacs--vcs-lines cursor from parent-id))
                               nodes))
            (if (< s-start cursor)
                ;; Heading out of range: keep the in-range body, unwrapped.
                (setq nodes (nconc (nreverse
                                    (gmacs--vcs-magit-nodes
                                     from to (gmacs--vcs-slot section 'children)
                                     parent-id level))
                                   nodes))
              (push (gmacs--vcs-magit-section section from to parent-id level)
                    nodes))
            (setq cursor to)))))
    (setq nodes (nconc (nreverse (gmacs--vcs-lines cursor end parent-id)) nodes))
    (nreverse nodes)))

(defun gmacs--vcs-title-end (start limit)
  "Return the end of the heading line beginning at START, at most LIMIT."
  (save-excursion
    (goto-char start)
    (min limit (line-end-position))))

(defun gmacs--vcs-magit-section (section start end parent-id level)
  "Return a section node for the magit SECTION clipped to START..END.
Its title is the heading line; the rest of the heading and the body,
with child sections nested at LEVEL plus one, become its children."
  (let* ((title-end (gmacs--vcs-title-end start end))
         (title (string-trim-right
                 (buffer-substring-no-properties start title-end)))
         (id (gmacs-make-id parent-id (if (string-empty-p title)
                                          (gmacs-pos-key start)
                                        title)))
         (body-start (if (and (< title-end end) (eq (char-after title-end) ?\n))
                         (1+ title-end)
                       title-end)))
    (gmacs-node-section
     :id id
     :pos start
     :level level
     :title title
     :collapsed (gmacs--vcs-slot section 'hidden)
     :children (vconcat (gmacs--vcs-magit-nodes
                         body-start end (gmacs--vcs-slot section 'children)
                         id (1+ level))))))

(defun gmacs--vcs-magit-fallback-nodes (beg end)
  "Return level-1 sections for BEG..END read from text alone.
Used when no live section tree exists.  Magit separates its top-level
sections with a blank line and starts each with a heading line at column
0, so a non-blank line that follows a blank line (or the start) opens a
section, and the lines up to the next such heading are its children."
  (let ((nodes nil)
        (current nil)
        (previous-blank t))
    (cl-flet ((finish ()
                (when current
                  (push (gmacs-node-section
                         :id (plist-get current :id)
                         :pos (plist-get current :pos)
                         :level 1
                         :title (plist-get current :title)
                         :children (vconcat (nreverse (plist-get current :children))))
                        nodes)
                  (setq current nil))))
      (save-excursion
        (goto-char beg)
        (while (< (point) end)
          (let* ((line-start (point))
                 (line-end (min end (line-end-position)))
                 (text (buffer-substring-no-properties line-start line-end))
                 (blank (gmacs--vcs-blank-p text)))
            (cond
             (blank nil)
             ((and previous-blank (not (string-match-p "\\`[ \t]" text)))
              (finish)
              (let ((title (string-trim-right text)))
                (setq current
                      (list :id (gmacs-make-id gmacs--vcs-root-id title)
                            :pos line-start :title title :children nil))))
             (current
              (dolist (line (gmacs--vcs-lines line-start line-end
                                              (plist-get current :id)))
                (plist-put current :children
                           (cons line (plist-get current :children)))))
             (t
              (dolist (line (gmacs--vcs-lines line-start line-end gmacs--vcs-root-id))
                (push line nodes))))
            (setq previous-blank blank)
            (goto-char (min end (1+ line-end)))
            (when (<= (point) line-start)
              (goto-char end)))))
      (finish))
    (nreverse nodes)))

(defconst gmacs--vcs-magit-features '(magit magit-status magit-mode magit-section)
  "Features any one of which means magit is loaded.")

(defun gmacs--vcs-magit-loaded-p ()
  "Return non-nil when magit is loaded, without loading it."
  (seq-some #'featurep gmacs--vcs-magit-features))

(defun gmacs-vcs-probe-magit (buffer)
  "Return 0.95 when BUFFER is in `magit-status-mode', else nil.
Magit is a soft dependency (API.org section 1): the probe begins with a
feature guard, so without magit loaded it never claims, even in a buffer
whose `major-mode' merely names `magit-status-mode'.  Never signals."
  (condition-case nil
      (let ((buf (gmacs--vcs-buffer buffer)))
        (and buf
             (gmacs--vcs-magit-loaded-p)
             (with-current-buffer buf
               (derived-mode-p 'magit-status-mode))
             0.95))
    (error nil)))

(defconst gmacs--vcs-magit-actions
  '((magit-stage "Stage" nil)
    (magit-unstage "Unstage" nil)
    (magit-commit-create "Commit" nil)
    (magit-push-current-to-upstream "Push" nil)
    (magit-pull-from-upstream "Pull" nil)
    (magit-refresh "Refresh" nil)
    (magit-discard "Discard changes" t))
  "The curated primary actions of a magit-status buffer.
Each entry is (COMMAND LABEL DESTRUCTIVE).  Commands that are not
defined are skipped.")

(defun gmacs--vcs-magit-actions (buffer)
  "Return the action vector for the magit-status BUFFER.
The curated magit primaries come first, then the keymap-harvested
actions of gmacs-actions.el demoted to non-primary, without duplicates."
  (let ((actions nil)
        (seen (make-hash-table :test 'equal)))
    (dolist (spec gmacs--vcs-magit-actions)
      (let ((command (nth 0 spec)))
        (when (fboundp command)
          (puthash (symbol-name command) t seen)
          (push (gmacs-action :id command
                              :label (nth 1 spec)
                              :binding (gmacs--vcs-binding command buffer)
                              :doc (gmacs--vcs-first-doc-line command)
                              :primary t
                              :destructive (nth 2 spec))
                actions))))
    (when (fboundp 'gmacs-actions-for-buffer)
      (let ((result (gmacs-safely "harvesting magit-status actions"
                      (gmacs-actions-for-buffer buffer))))
        (when (gmacs-result-ok-p result)
          (let ((harvested (gmacs-result-value result)))
            (when (or (vectorp harvested) (listp harvested))
              (mapc (lambda (action)
                      (let ((id (and (listp action) (plist-get action :id))))
                        (when (and (stringp id) (not (gethash id seen)))
                          (puthash id t seen)
                          (let ((copy (copy-sequence action)))
                            (push (plist-put copy :primary :false) actions)))))
                    harvested))))))
    (vconcat (nreverse actions))))

(defun gmacs--vcs-repo-charts (directory pos)
  "Return the git-log chart nodes for DIRECTORY, positioned at POS.
Returns nil when charts are disabled, when DIRECTORY is remote (a
synchronous round trip per render is not acceptable there), or when it is
not a git work tree.  A churn chart with no data is omitted."
  (when (and gmacs--vcs-charts-enabled
             (stringp directory)
             (not (file-remote-p directory))
             (not (gmacs--vcs-slow-p directory)))
    (let* ((charts nil)
           (started (float-time))
           ;; One deadline for the whole pass, so a render costs at most
           ;; one `gmacs-vcs-git-timeout' however many git runs it makes.
           (gmacs--vcs-pass-deadline (+ started (gmacs--vcs-git-timeout)))
           (activity (gmacs-vcs-commit-activity directory))
           ;; A timeout above marks the repository slow; stop there.
           (churn (and (not (gmacs--vcs-slow-p directory))
                       (gmacs-vcs-file-churn directory))))
      ;; Charts that took more than a second to compute would stall a
      ;; render once a minute; back off.
      (when (> (- (float-time) started) gmacs--vcs-slow-render-seconds)
        (gmacs--vcs-mark-slow directory))
      (dolist (chart (list activity churn))
        (when (and chart
                   (let ((series (plist-get chart :series)))
                     (and (> (length series) 0)
                          (> (length (plist-get (aref series 0) :points)) 0))))
          (gmacs-node-put chart :pos pos)
          (push chart charts)))
      (nreverse charts))))

(defun gmacs-vcs-extract-magit (buffer region)
  "Return the extraction result for the magit-status BUFFER over REGION.
The category is \"outline\".  The live `magit-root-section' tree becomes
nested \"section\" nodes whose titles are the heading lines and whose
:collapsed mirrors magit's hidden state; text between sections becomes
\"line\" nodes.  Without a section tree the text is read by blank-line
blocks instead.  The git-log charts of DESIGN.org section 12 follow the
content when the buffer is live and its repository is local."
  (let ((buf (gmacs--vcs-buffer buffer)))
    (unless buf
      (gmacs-error "Gmacs: no live buffer %S to extract" buffer))
    (with-current-buffer buf
      (save-excursion
        (save-restriction
          (widen)
          (let* ((reg (gmacs--vcs-region buf region))
                 (start (plist-get reg :start))
                 (end (plist-get reg :end))
                 (root (bound-and-true-p magit-root-section))
                 (children (if root
                               (gmacs--vcs-magit-nodes
                                start end (gmacs--vcs-slot root 'children)
                                gmacs--vcs-root-id 1)
                             (gmacs--vcs-magit-fallback-nodes start end)))
                 (charts (and root (gmacs--vcs-repo-charts default-directory start))))
            (gmacs-extraction
             :view (gmacs-node-document :id gmacs--vcs-root-id
                                        :pos start
                                        :children (vconcat children charts))
             :category "outline"
             :actions (gmacs--vcs-magit-actions buf))))))))

;;;; Running git

(defun gmacs--vcs-kill-process (process)
  "Delete PROCESS if it is a process, ignoring every error."
  (when (processp process)
    (ignore-errors (set-process-query-on-exit-flag process nil))
    (ignore-errors (delete-process process))))

(defun gmacs--vcs-subcommand (args)
  "Return the git subcommand named in ARGS, for log messages."
  (let ((rest args)
        (found nil))
    (while (and rest (not found))
      (let ((arg (car rest)))
        (cond ((equal arg "-c") (setq rest (cdr rest)))
              ((not (string-prefix-p "-" arg)) (setq found arg))))
      (setq rest (cdr rest)))
    (or found "?")))

(defun gmacs--vcs-slow-p (directory)
  "Return non-nil when git timed out in DIRECTORY within the backoff period."
  (let ((when (gethash (file-name-as-directory (expand-file-name directory))
                       gmacs--vcs-slow)))
    (and when (< (- (float-time) when) gmacs--vcs-slow-backoff))))

;; Why a file-name handler.  API.org 10.10 mandates `process-file' inside
;; `with-timeout'.  On a local directory `process-file' is `call-process',
;; which runs no timers while it waits, so `with-timeout' alone can never
;; interrupt it (verified on Emacs 31.1: a one-second `with-timeout'
;; around a three-second `process-file' returns after three seconds).  So
;; for a local DIRECTORY `gmacs--vcs-git' binds a handler that claims only
;; the `process-file' operation (via the handler's `operations' property)
;; for exactly that directory, and the handler runs git asynchronously
;; with a hard deadline.  Git is still invoked through `process-file' with
;; an explicit argument list, as the contract says; a remote DIRECTORY
;; keeps its own (TRAMP) handler.

(defvar gmacs--vcs-run-limits nil
  "Plist (:timeout SECONDS :outcome SYMBOL) for the git run in progress.
Bound by `gmacs--vcs-git' around its `process-file' call.  The handler
`gmacs--vcs-process-file-handler' reads :timeout and records :outcome,
which is `timeout' or `too-large' when git was killed.")

(defun gmacs--vcs-drain (process)
  "Read every pending chunk of PROCESS's output without waiting.
Only PROCESS is read and timers are suppressed."
  (when (process-live-p process)
    (let ((guard 0))
      ;; The guard bounds the loop even if output keeps arriving.
      (while (and (< guard 4096)
                  (accept-process-output process 0 nil 1))
        (setq guard (1+ guard))))))

(defun gmacs--vcs-run-bounded (program buffer args)
  "Run PROGRAM with ARGS, output to BUFFER, under `gmacs--vcs-run-limits'.
Standard input is empty and standard error is read and discarded, so
git can never block on a full stderr pipe.  Returns the exit status like
`call-process', or a string when git was killed.  Waits reading only
this process's output with timers suppressed, so nothing can re-enter
Gmacs meanwhile, and kills git at the deadline."
  (let* ((timeout (or (plist-get gmacs--vcs-run-limits :timeout)
                      gmacs--vcs-default-git-timeout))
         (err (make-pipe-process :name "gmacs-vcs-git-stderr"
                                 :buffer nil
                                 :filter #'ignore
                                 :sentinel #'ignore
                                 :noquery t
                                 :coding 'binary))
         (process nil))
    (unwind-protect
        (progn
          (setq process (make-process :name "gmacs-vcs-git"
                                      :buffer buffer
                                      :stderr err
                                      :command (cons program args)
                                      :coding 'utf-8-unix
                                      :connection-type 'pipe
                                      :noquery t
                                      :sentinel #'ignore
                                      :file-handler nil))
          (ignore-errors (process-send-eof process))
          (let ((deadline (+ (float-time) timeout))
                (outcome nil))
            (while (and (null outcome) (process-live-p process))
              (accept-process-output process 0.05 nil 1)
              (gmacs--vcs-drain err)
              (cond
               ((> (float-time) deadline) (setq outcome 'timeout))
               ((> (buffer-size buffer) gmacs--vcs-git-max-output)
                (setq outcome 'too-large))))
            (if outcome
                (progn
                  (setq gmacs--vcs-run-limits
                        (plist-put gmacs--vcs-run-limits :outcome outcome))
                  (symbol-name outcome))
              ;; Drain whatever arrived between the last read and exit.
              (while (accept-process-output process 0 nil 1))
              (if (eq (process-status process) 'exit)
                  (process-exit-status process)
                "signal"))))
      (gmacs--vcs-kill-process process)
      (gmacs--vcs-kill-process err))))

(defun gmacs--vcs-process-file-handler (operation &rest args)
  "File-name handler that gives `process-file' a real deadline.
Bound only by `gmacs--vcs-git', and only for OPERATION `process-file'
\(see the `operations' property).  ARGS are those of `process-file'; the
output BUFFER must be a buffer.  Any other use is passed through to the
next handler."
  (if (and (eq operation 'process-file)
           gmacs--vcs-run-limits
           (bufferp (nth 2 args)))
      (gmacs--vcs-run-bounded (nth 0 args) (nth 2 args) (nthcdr 4 args))
    (let ((inhibit-file-name-handlers
           (cons 'gmacs--vcs-process-file-handler
                 (and (eq inhibit-file-name-operation operation)
                      inhibit-file-name-handlers)))
          (inhibit-file-name-operation operation))
      (apply operation args))))

(put 'gmacs--vcs-process-file-handler 'operations '(process-file))

(defun gmacs--vcs-mark-slow (directory)
  "Record that git is slow in DIRECTORY, starting the render backoff."
  (when (>= (hash-table-count gmacs--vcs-slow) gmacs--vcs-cache-max-entries)
    (clrhash gmacs--vcs-slow))
  (puthash (file-name-as-directory (expand-file-name directory))
           (float-time) gmacs--vcs-slow))

(defun gmacs--vcs-note-slow (directory outcome timeout args)
  "Record that git ARGS in DIRECTORY ended with OUTCOME after TIMEOUT."
  (gmacs--vcs-mark-slow directory)
  (gmacs-log 'info "git %s in %s: %s"
             (gmacs--vcs-subcommand args)
             (abbreviate-file-name directory)
             (if (eq outcome 'timeout)
                 (format "timed out after %ss" timeout)
               "output too large")))

(defun gmacs--vcs-git (directory &rest args)
  "Run git with ARGS in DIRECTORY and return its standard output, or nil.
Git runs through `process-file' with the explicit argument list ARGS; no
shell is involved, standard input is empty and standard error is
discarded.  Returns nil when git is missing, exits non-zero, exceeds
`gmacs-vcs-git-timeout' seconds (or the time left in the chart pass, see
`gmacs--vcs-pass-deadline') or produces more than
`gmacs--vcs-git-max-output' characters.  Every case but a non-zero exit
also sets `gmacs--vcs-git-failed'.  Never signals."
  (car (apply #'gmacs--vcs-git-run directory args)))

(defun gmacs--vcs-git-run (directory &rest args)
  "Run git with ARGS in DIRECTORY and return (OUTPUT . STATUS).
OUTPUT is git's standard output when it exited 0, else nil.  STATUS is
the exit code, an integer, when git ran to completion, and nil when it
did not answer (timeout, oversized output, missing git, error, or no
time left in the chart pass); in that case `gmacs--vcs-git-failed' is
set.  See `gmacs--vcs-git'.  Never signals."
  (let ((out (generate-new-buffer " *gmacs-vcs-git*" t))
        (status nil)
        (output nil))
    (unwind-protect
        (condition-case caught
            (let* ((default-directory (file-name-as-directory
                                       (expand-file-name directory)))
                   (remote (file-remote-p default-directory))
                   (git (executable-find "git" remote))
                   (left (and gmacs--vcs-pass-deadline
                              (- gmacs--vcs-pass-deadline (float-time))))
                   (timeout (if left
                                (min left (gmacs--vcs-git-timeout))
                              (gmacs--vcs-git-timeout)))
                   (gmacs--vcs-run-limits (list :timeout timeout :outcome nil))
                   (file-name-handler-alist
                    (if remote
                        file-name-handler-alist
                      (cons (cons (concat "\\`" (regexp-quote default-directory))
                                  #'gmacs--vcs-process-file-handler)
                            file-name-handler-alist)))
                   (process-environment
                    (append '("GIT_TERMINAL_PROMPT=0" "GIT_OPTIONAL_LOCKS=0"
                              "GIT_PAGER=cat" "PAGER=cat" "LC_ALL=C")
                            process-environment)))
              (cond
               ((not (and git (file-directory-p default-directory))) nil)
               ((<= timeout 0)
                ;; The chart pass has used up its time; do not start git.
                (gmacs--vcs-mark-slow default-directory))
               (t
                (with-timeout (timeout
                               (setq gmacs--vcs-run-limits
                                     (plist-put gmacs--vcs-run-limits
                                                :outcome 'timeout)))
                  (setq status (apply #'process-file
                                      (if remote (file-local-name git) git)
                                      nil out nil args)))
                (let ((outcome (plist-get gmacs--vcs-run-limits :outcome)))
                  (cond
                   (outcome
                    (gmacs--vcs-note-slow default-directory outcome timeout args)
                    (setq status nil))
                   ((eql status 0)
                    (setq output (with-current-buffer out
                                   (buffer-substring-no-properties
                                    (point-min) (point-max)))))
                   ((not (integerp status)) (setq status nil)))))))
          (error
           (gmacs-log 'info "Running git failed: %s" (error-message-string caught))
           (setq status nil output nil)))
      (when (buffer-live-p out) (kill-buffer out)))
    (unless (integerp status)
      (setq gmacs--vcs-git-failed t))
    (cons output status)))


(defun gmacs--vcs-cached (function directory arg compute)
  "Return the cached result of FUNCTION for DIRECTORY and ARG.
When absent or older than `gmacs--vcs-cache-ttl', call COMPUTE, a
function of no arguments, and cache what it returns, nil included,
unless git failed to answer during COMPUTE (see `gmacs--vcs-git-failed'),
in which case nothing is cached.  The value is returned as a deep copy,
because callers and `gmacs-extract' modify nodes destructively."
  (let* ((key (list function (file-name-as-directory (expand-file-name directory)) arg))
         (entry (gethash key gmacs--vcs-cache))
         (now (float-time)))
    (if (and entry (< (- now (car entry)) gmacs--vcs-cache-ttl))
        (copy-tree (cdr entry) t)
      (let* ((failed nil)
             (value (let ((gmacs--vcs-git-failed nil))
                      (prog1 (funcall compute)
                        (setq failed gmacs--vcs-git-failed)))))
        (if failed
            ;; Let an enclosing computation know too.
            (setq gmacs--vcs-git-failed t)
          (when (>= (hash-table-count gmacs--vcs-cache)
                    gmacs--vcs-cache-max-entries)
            (clrhash gmacs--vcs-cache))
          (puthash key (cons now value) gmacs--vcs-cache))
        (copy-tree value t)))))

(defun gmacs--vcs-work-tree-p (directory)
  "Return non-nil when DIRECTORY is inside a git work tree.
The answer is cached like the charts, so the two charts share one
`git rev-parse'."
  (and (stringp directory)
       (file-directory-p directory)
       (gmacs--vcs-cached
        'work-tree directory nil
        (lambda ()
          (equal (string-trim (or (gmacs--vcs-git directory "rev-parse"
                                                  "--is-inside-work-tree")
                                  ""))
                 "true")))))

(defun gmacs--vcs-positive-int (value default maximum)
  "Return VALUE when it is a positive integer, clamped to MAXIMUM.
Any other VALUE yields DEFAULT."
  (if (and (integerp value) (> value 0)) (min value maximum) default))

;;;; Git-log charts

(defun gmacs--vcs-day-keys (days)
  "Return the last DAYS local dates, oldest first, as \"YYYY-MM-DD\" strings.
Each day is computed at local noon, so a daylight-saving change can
neither skip nor repeat a date."
  (let* ((now (decode-time))
         (day (decoded-time-day now))
         (month (decoded-time-month now))
         (year (decoded-time-year now))
         (keys nil))
    (dotimes (i days)
      (let ((offset (- days 1 i)))
        (push (format-time-string
               "%Y-%m-%d"
               (encode-time (list 0 0 12 (- day offset) month year nil -1 nil)))
              keys)))
    (nreverse keys)))

(defun gmacs--vcs-unborn-p (directory)
  "Return non-nil when DIRECTORY's repository has no commit yet.
That is when `git rev-parse --verify -q HEAD' ran to completion and
exited non-zero; a git that did not answer is not an unborn HEAD."
  (let ((result (gmacs--vcs-git-run directory "rev-parse" "--verify" "-q" "HEAD")))
    (and (integerp (cdr result)) (/= (cdr result) 0))))

(defun gmacs--vcs-log-output (directory &rest args)
  "Run git ARGS (a `git log') in DIRECTORY and return its output, or nil.
An empty repository has no HEAD, so its `git log' exits non-zero: that is
the empty string, zero commits.  Any other failure is nil, and sets
`gmacs--vcs-git-failed' so the failure is not cached."
  (let ((result (apply #'gmacs--vcs-git-run directory args)))
    (cond
     ((car result))
     ((null (cdr result)) nil)
     ((gmacs--vcs-unborn-p directory) "")
     (t (setq gmacs--vcs-git-failed t) nil))))

(defun gmacs--vcs-commit-activity-compute (directory days)
  "Compute the commit-activity chart for DIRECTORY over DAYS, or nil."
  (when (gmacs--vcs-work-tree-p directory)
    (let ((output (gmacs--vcs-log-output
                   directory "--no-pager" "-c" "log.showSignature=false"
                   "log" "--no-color"
                   (format "--since=%d.days.ago" (1+ days))
                   ;; Local dates, so they match the local day keys.
                   "--date=short-local" "--pretty=%ad")))
      (when output
        (let* ((keys (gmacs--vcs-day-keys days))
               (counts (make-hash-table :test 'equal))
               (chart-id (gmacs-make-id gmacs--vcs-root-id "chart-line"))
               (series-id (gmacs-make-id chart-id "Commits")))
          (dolist (key keys) (puthash key 0 counts))
          (dolist (line (split-string output "\n" t "[ \t\r]+"))
            (when (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" line)
              (let ((count (gethash line counts)))
                (when count (puthash line (1+ count) counts)))))
          (gmacs-node-chart
           :id chart-id
           :pos 1
           :kind "line"
           :series (vector
                    (gmacs-series
                     :id series-id
                     :label "Commits"
                     :points (vconcat
                              (mapcar (lambda (key)
                                        (gmacs-point :x key :y (gethash key counts 0)
                                                     :label key))
                                      keys))))))))))

(defun gmacs-vcs-commit-activity (directory &optional days)
  "Return a line chart of commits per day in DIRECTORY's git repository.
The chart has one series, \"Commits\", with one point per local day for
the last DAYS days (default 90, at most 3650), oldest first; a point's
:x and :label are the \"YYYY-MM-DD\" date and its :y the number of
commits whose author date, in local time, falls on it.  Data comes from
`git log --since --date=short-local --pretty=%ad' (the local-time form
of API.org's --date=short) and is counted in elisp.  A repository with
no commit yet has an all-zero chart.

The chart's id is \"r/chart-line\" and its :pos is 1; a caller placing it
elsewhere adjusts both.  Returns nil when DIRECTORY is not inside a git
work tree, and when git fails or does not answer within
`gmacs-vcs-git-timeout'.  Successful results are reused for a minute.
Never signals."
  (let ((days (gmacs--vcs-positive-int days 90 gmacs--vcs-max-days)))
    (and (stringp directory)
         (gmacs-result-value
          (gmacs-safely "computing commit activity"
            (gmacs--vcs-cached 'commit-activity directory days
                               (lambda ()
                                 (gmacs--vcs-commit-activity-compute
                                  directory days))))))))

(defun gmacs--vcs-numstat-path (path)
  "Return the post-rename path of a `git log --numstat' PATH field.
Git quotes a field holding a non-ASCII or special character; the quoting
is removed, and a path that is not valid UTF-8 keeps its quoted form."
  (let ((path (condition-case nil
                  (cond
                   ((string-match "\\`\\(.*\\){\\(.*\\) => \\(.*\\)}\\(.*\\)\\'" path)
                    (let ((joined (concat (match-string 1 path) (match-string 3 path)
                                          (match-string 4 path))))
                      (replace-regexp-in-string "//+" "/" joined t t)))
                   ((string-match "\\` *\\(.*\\) => \\(.*\\)\\'" path)
                    (match-string 2 path))
                   (t path))
                (error path))))
    (gmacs--vcs-safe-string (gmacs--vcs-unquote-path path))))

(defun gmacs--vcs-file-churn-compute (directory n)
  "Compute the churn chart of the top N paths in DIRECTORY, or nil."
  (when (gmacs--vcs-work-tree-p directory)
    ;; Git's default path quoting is kept, so every path arrives as ASCII
    ;; and is decoded by `gmacs--vcs-unquote-path'.
    (let ((output (gmacs--vcs-log-output
                   directory "--no-pager" "-c" "log.showSignature=false"
                   "log" "--no-color" "--numstat" "--pretty=format:")))
      (when output
        (let* ((totals (make-hash-table :test 'equal))
               (chart-id (gmacs-make-id gmacs--vcs-root-id "chart-bar"))
               (series-id (gmacs-make-id chart-id "Lines changed"))
               (rows nil))
          (dolist (line (split-string output "\n" t))
            ;; Binary files report "-" for both counts and are skipped.
            (when (string-match "\\`\\([0-9]+\\)\t\\([0-9]+\\)\t\\(.+\\)\\'" line)
              (let ((path (gmacs--vcs-numstat-path (match-string 3 line)))
                    (changed (+ (string-to-number (match-string 1 line))
                                (string-to-number (match-string 2 line)))))
                (puthash path (+ changed (gethash path totals 0)) totals))))
          (maphash (lambda (path total)
                     (when (> total 0) (push (cons path total) rows)))
                   totals)
          (setq rows (sort rows (lambda (a b)
                                  (if (= (cdr a) (cdr b))
                                      (string< (car a) (car b))
                                    (> (cdr a) (cdr b))))))
          (gmacs-node-chart
           :id chart-id
           :pos 1
           :kind "bar"
           :series (vector
                    (gmacs-series
                     :id series-id
                     :label "Lines changed"
                     :points (vconcat
                              (mapcar (lambda (row)
                                        (gmacs-point :x (car row) :y (cdr row)
                                                     :label (car row)))
                                      (seq-take rows n)))))))))))

(defun gmacs-vcs-file-churn (directory &optional n)
  "Return a bar chart of the most-changed paths in DIRECTORY's repository.
The chart has one series, \"Lines changed\", holding the top N paths
\(default 20, at most 200) by added plus removed lines over the whole
history, largest first, ties by path; a point's :x and :label are the
path.  Data comes from `git log --numstat --pretty=format:'; renamed
paths are credited to their new name, and binary files and paths with
no changed lines are skipped.  A path that is not valid UTF-8 is shown
in git's quoted form.

The chart's id is \"r/chart-bar\" and its :pos is 1.  Returns nil when
DIRECTORY is not inside a git work tree, and when git fails, does not
answer within `gmacs-vcs-git-timeout' or produces more than
`gmacs--vcs-git-max-output' characters; the history is bounded by those
two limits only.  Successful results are reused for a minute.  Never
signals."
  (let ((n (gmacs--vcs-positive-int n 20 gmacs--vcs-max-top-n)))
    (and (stringp directory)
         (gmacs-result-value
          (gmacs-safely "computing file churn"
            (gmacs--vcs-cached 'file-churn directory n
                               (lambda ()
                                 (gmacs--vcs-file-churn-compute directory n))))))))

;;;; Table to chart

(defun gmacs--vcs-table-columns (table-node)
  "Return TABLE-NODE's columns as a list of plists, or nil when malformed."
  (and (listp table-node)
       (equal (plist-get table-node :type) "table")
       (let ((columns (plist-get table-node :columns)))
         (and (or (vectorp columns) (listp columns))
              (let ((list (append columns nil)))
                (and (cl-every (lambda (column)
                                 (and (listp column)
                                      (stringp (plist-get column :type))))
                               list)
                     list))))))

(defun gmacs-vcs-chartable-p (table-node)
  "Return t when TABLE-NODE can be drawn as a chart, else nil.
That is when it is a \"table\" node with at least one column of :type
\"number\" and at least one of :type \"text\" or \"date\" (DESIGN.org
section 12)."
  (let ((columns (gmacs--vcs-table-columns table-node)))
    (and columns
         (cl-some (lambda (c) (equal (plist-get c :type) "number")) columns)
         (cl-some (lambda (c) (member (plist-get c :type) '("text" "date"))) columns)
         t)))

(defun gmacs-vcs-table-to-chart (table-node &optional kind)
  "Return a \"chart\" node drawn from TABLE-NODE's :columns and :values.
The first \"text\" or \"date\" column is the category; every \"number\"
column becomes one series, labelled with the column's label.  A point's
:x is the row's date value (Unix seconds) when the category is a date
column with a numeric value, and the category cell's text otherwise; its
:y is the row's numeric value, 0 when absent; its :label is the category
cell.  This is exactly the rule the browser's local chart toggle uses.

KIND is \"bar\" or \"line\".  It defaults to \"line\" when the category
column is a date and \"bar\" otherwise, the rule DESIGN.org section 12
states; any other KIND signals `gmacs-error'.  The chart's :sourceTableId
is the table's :id, its id is the table's id plus \"chart-KIND\", and its
:pos is the table's.  Returns nil when the table is not chartable, see
`gmacs-vcs-chartable-p'."
  (when (and kind (not (member kind gmacs--vcs-chart-kinds)))
    (gmacs-error "Gmacs: chart kind must be one of %S, got %S" gmacs--vcs-chart-kinds kind))
  (when (gmacs-vcs-chartable-p table-node)
    (let* ((columns (vconcat (gmacs--vcs-table-columns table-node)))
           (category nil)
           (value-indexes nil))
      (dotimes (i (length columns))
        (let ((type (plist-get (aref columns i) :type)))
          (cond
           ((equal type "number") (push i value-indexes))
           ((and (null category) (member type '("text" "date")))
            (setq category i)))))
      (setq value-indexes (nreverse value-indexes))
      (let* ((date-p (equal (plist-get (aref columns category) :type) "date"))
             (chart-kind (or kind (if date-p "line" "bar")))
             (table-id (plist-get table-node :id))
             (table-pos (plist-get table-node :pos))
             (chart-id (gmacs-make-id (and (stringp table-id) table-id)
                                      (format "chart-%s" chart-kind)))
             (rows (append (plist-get table-node :rows) nil)))
        (gmacs-node-chart
         :id chart-id
         :pos (if (integerp table-pos) table-pos 1)
         :kind chart-kind
         :source-table-id (and (stringp table-id) table-id)
         :series
         (vconcat
          (mapcar
           (lambda (vi)
             (let* ((column (aref columns vi))
                    (label (let ((l (plist-get column :label)))
                             (if (and (stringp l) (not (string-empty-p l)))
                                 l
                               (or (plist-get column :key) "")))))
               (gmacs-series
                :id (gmacs-make-id chart-id label)
                :label label
                :points
                (vconcat
                 (mapcar
                  (lambda (row)
                    (let* ((cells (and (listp row) (plist-get row :cells)))
                           (values (and (listp row) (plist-get row :values)))
                           (cell (and (vectorp cells) (< category (length cells))
                                      (aref cells category)))
                           (text (if (stringp cell) cell ""))
                           (x-value (and (vectorp values) (< category (length values))
                                         (aref values category)))
                           (y-value (and (vectorp values) (< vi (length values))
                                         (aref values vi))))
                      (gmacs-point :x (if (and date-p (numberp x-value)) x-value text)
                                   :y (if (numberp y-value) y-value 0)
                                   :label text)))
                  rows)))))
           value-indexes)))))))

;;;; Registration

(gmacs-register-extractor 'gmacs-extractor-diff
                          :probe #'gmacs-vcs-probe-diff
                          :extract #'gmacs-vcs-extract-diff
                          :priority 20
                          :category "diff"
                          :label "Unified diff")

(gmacs-register-extractor 'gmacs-extractor-magit-status
                          :probe #'gmacs-vcs-probe-magit
                          :extract #'gmacs-vcs-extract-magit
                          :priority 100
                          :category "outline"
                          :label "Magit status")

;; The "diff" category owes a curated action list (DESIGN.org section 6).
;; gmacs-actions.el may already curate it; this only fills a gap and never
;; replaces a list someone else registered.
(when (and (fboundp 'gmacs-actions-register-curated)
           (fboundp 'gmacs-actions-curated)
           (null (ignore-errors (gmacs-actions-curated "diff"))))
  (ignore-errors
    (gmacs-actions-register-curated
     "diff"
     '((diff-hunk-next "Next hunk")
       (diff-hunk-prev "Previous hunk")
       (diff-file-next "Next file")
       (diff-file-prev "Previous file")
       (diff-goto-source "Go to source")
       (diff-apply-hunk "Apply hunk" t)
       (diff-hunk-kill "Remove hunk" t)))))

(provide 'gmacs-vcs)

;;; gmacs-vcs.el ends here
