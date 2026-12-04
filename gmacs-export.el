;;; gmacs-export.el --- Chat-to-Markdown, org-export bridge and reveal for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; Export writes through Emacs, never through the browser (DESIGN.org
;; section 8).  Emacs writes a file under `gmacs-export-directory'
;; (default ~/Downloads), the GUI reports the path, and a Reveal action
;; shows it in a directory listing.  It is deliberately not a download
;; link: that would require the HTTP listener to serve arbitrary paths,
;; which the security model exists to prevent.  No exported file is ever
;; served over HTTP, and nothing in this file touches the listener.
;;
;; The principle is to use Emacs' existing exporters wherever they exist.
;; In v1 that means:
;;
;; - "chat" buffers -> Markdown.  Nothing in Emacs does this, so it is
;;   hand-rolled here, from the view model `gmacs-extract' produces over
;;   the whole accessible buffer.  The chat extractors own turn
;;   segmentation; this file only renders the turns they found.  The
;;   view model keeps every character on screen (invariant I2), so the
;;   interface around the conversation is removed here, using the source
;;   buffer's own text properties: prompts, invisible machinery, the
;;   glyphs of clickable controls, code panel labels and fences, and the
;;   session start-up before the first prompt.
;;
;; - `org-mode' buffers ("outline") -> HTML, Markdown and plain text via
;;   `org-export'.  Org is required lazily, inside the functions that need
;;   it, never at top level (API.org section 11.3).  Babel evaluation,
;;   #+BIND and remote resource downloads are disabled for the duration of
;;   an export, a document defining an "(eval ...)" macro is refused, and
;;   any attempt to prompt the user signals instead of blocking, because a
;;   browser-initiated export must never run code from the document or
;;   wait on a minibuffer nobody is looking at.
;;
;; - Everything else -> no format.  Export is a scope magnet; DESIGN.org
;;   section 8 defers every other format explicitly.
;;
;; Which family a buffer belongs to is decided the way the browser decides
;; which formats to offer: a buffer whose winning extractor is a chat
;; extractor is a chat, and an `org-mode' buffer is an outline only when
;; its extraction says so.  A buffer is exported only in a format
;; `gmacs-export-formats' offers for that category.
;;
;; An export runs on the single thread the editor shares with every
;; browser, so its work is bounded: a buffer whose accessible portion is
;; longer than `gmacs--export-max-chat-chars' (a chat) or
;; `gmacs--export-max-org-chars' (Org) is refused with a message saying
;; to narrow it, before anything is extracted.
;;
;; File names are derived from the buffer name, sanitised to
;; [A-Za-z0-9._-] and uniquified with a numeric suffix.  Files are created
;; with O_EXCL semantics, so an existing file is never overwritten, a
;; symlink planted at the target is never followed, and two concurrent
;; exports of the same buffer cannot clobber each other.
;;
;; `gmacs-export-directory' is a `defcustom' in gmacs-settings.el, which
;; this file may not require (API.org section 1); it is read through
;; `gmacs--export-setting' with the documented default.  A relative value
;; is taken relative to the home directory, never to whatever buffer
;; happens to be current.
;;
;; Reveal shows only files Gmacs itself exported in this session, or
;; files inside the current export folder, so the browser's Reveal button
;; cannot be aimed at an arbitrary path, yet still works on an earlier
;; export after the folder setting changed.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'gmacs-core)

;;;; Forward declarations

(defvar gmacs-export-directory)
(defvar org-export-use-babel)
(defvar org-resource-download-policy)
(defvar org-export-with-broken-links)
(defvar org-export-allow-bind-keywords)
(defvar org-export-global-macros)

(declare-function org-export-as "ox"
                  (backend &optional subtreep visible-only body-only ext-plist))
(declare-function gmacs-actions-invoke "gmacs-actions"
                  (buffer command args pos))
(declare-function org-macro--find-date "org-macro" ())
(declare-function dired-goto-file "dired" (file))
(declare-function dired-noselect "dired" (dir-or-list &optional switches))

;;;; Constants

(defconst gmacs--export-format-table
  '(("markdown" :label "Markdown" :extension "md" :org-backend md :org-feature ox-md)
    ("html" :label "HTML" :extension "html" :org-backend html :org-feature ox-html)
    ("ascii" :label "Plain text" :extension "txt" :org-backend ascii :org-feature ox-ascii))
  "Every export format Gmacs knows, keyed by its wire id.
Each entry carries the human label shown in the GUI, the file
extension, and for org-export the backend symbol and the feature that
defines it.")

(defconst gmacs--export-org-formats '("html" "markdown" "ascii")
  "Format ids offered for an `org-mode' buffer, in menu order.")

(defconst gmacs--export-chat-formats '("markdown")
  "Format ids offered for a chat buffer, in menu order.")

(defconst gmacs--export-max-name-length 64
  "Longest file name stem, in characters, derived from a buffer name.")

(defconst gmacs--export-max-attempts 1000
  "How many numeric suffixes to try before giving up on a unique name.")

(defconst gmacs--export-default-directory "~/Downloads"
  "The documented default of `gmacs-export-directory'.")

(defconst gmacs--export-max-chat-chars 131072
  "Longest accessible portion of a chat buffer, in characters, to export.
Exporting a chat extracts and renders the whole accessible buffer in one
go on the single thread the editor shares with every browser, at a
measured worst case of about 80 microseconds a character (a comint
shell), so this bounds an export at roughly ten seconds.  A longer
buffer is refused with a message saying to narrow it.")

(defconst gmacs--export-max-org-chars 262144
  "Longest accessible portion of an Org buffer, in characters, to export.
`org-export-as' costs about 25 microseconds a character, so this bounds
an Org export at roughly six seconds.  A longer buffer is refused with a
message saying to narrow it.")

(defconst gmacs--export-max-remembered 64
  "How many exported paths `gmacs-export-reveal' remembers this session.")

(defconst gmacs--export-role-labels
  '(("user" . "You")
    ("assistant" . "Assistant")
    ("tool" . "Assistant")
    ("system" . "System"))
  "Markdown heading text for each chat turn role.
A tool turn is the assistant acting, so it shares the assistant's side
of the conversation and its heading.")

(defconst gmacs--export-prompt-faces '(comint-highlight-prompt agent-shell-prompt)
  "Faces marking a shell or agent prompt, which a transcript leaves out.
The prompt is the program's, not the user's words.")

(defconst gmacs--export-machinery-properties '(shell-maker--marker)
  "Text properties marking invisible machinery a transcript leaves out.
shell-maker inserts an end-of-prompt marker that is never displayed and
is not part of the conversation.")

(defconst gmacs--export-control-properties
  '(keymap local-map button follow-link agent-shell-markdown-source-block-copy)
  "Text properties marking a clickable control in the source buffer.
Chrome glyphs are dropped only inside such text, so a tick or a star the
user or the assistant actually wrote is kept.  Only properties that make
text act on a click count: `mouse-face' and `pointer' merely highlight,
and comint puts `mouse-face' on every previous input line, which is the
user's own words.  agent-shell's copy sign carries no keymap, only its
own marker property, which is listed by name.")

(defconst gmacs--export-input-faces '(comint-highlight-input)
  "Faces marking input the user typed, which a transcript keeps verbatim.")

(defconst gmacs--export-glyph-regexp "[▶▷▸►▼▽▾✓✔✗✘✶✳⧉]"
  "Regexp matching one interface chrome glyph.
Disclosure triangles, status ticks and crosses, the thinking star and
the copy sign: affordances of an agent transcript, not its content.")

(defconst gmacs--export-glyph-mark #xE000
  "A private-use character standing in for a chrome glyph being removed.")

;;;; Settings

(defun gmacs--export-setting (symbol default)
  "Return the value of SYMBOL if it is bound, otherwise DEFAULT.
gmacs-settings.el defines the variable and may not be required here."
  (if (boundp symbol) (symbol-value symbol) default))

(defun gmacs--export-directory ()
  "Return the validated, absolute export directory, as a directory name.
A relative name is taken relative to the home directory.  Signals
`gmacs-error' when `gmacs-export-directory' is not a non-empty string,
names a remote directory, or names something that exists but is not a
directory."
  (let ((dir (gmacs--export-setting 'gmacs-export-directory
                                    gmacs--export-default-directory)))
    (unless (and (stringp dir) (not (string-empty-p (string-trim dir))))
      (gmacs-error "The export folder setting is not a folder name."))
    ;; A relative name is relative to the home directory, never to the
    ;; `default-directory' of whatever buffer happens to be current.
    (let ((expanded (expand-file-name (substitute-in-file-name dir) "~/")))
      (when (file-remote-p expanded)
        (gmacs-error "The export folder %s is on a remote host; choose a local folder."
                     expanded))
      (when (and (file-exists-p expanded) (not (file-directory-p expanded)))
        (gmacs-error "The export folder %s exists but is not a folder." expanded))
      (file-name-as-directory expanded))))

;;;; Formats

(defun gmacs--export-format-entry (format)
  "Return the format table entry plist for the format id FORMAT, or nil."
  (and (stringp format) (cdr (assoc format gmacs--export-format-table))))

(defun gmacs--export-format-plist (format)
  "Return (:id FORMAT :label S) for the known format id FORMAT."
  (list :id format
        :label (plist-get (gmacs--export-format-entry format) :label)))

(defun gmacs--export-org-buffer-p (&optional buffer)
  "Return non-nil when BUFFER (default the current one) is in `org-mode'."
  (let ((buf (or buffer (current-buffer))))
    (and (buffer-live-p buf)
         (with-current-buffer buf (derived-mode-p 'org-mode)))))

(defun gmacs-export-formats (category)
  "Return the export formats available for CATEGORY.
The value is a list of (:id S :label S) plists, in menu order, and is
empty when nothing can be exported.

v1 offers exactly two families (DESIGN.org section 8):
- \"chat\" yields Markdown, rendered by `gmacs-export-chat-markdown';
- \"outline\" in an `org-mode' buffer yields HTML, Markdown and plain
  text, via `org-export'.
Every other category yields the empty list.

CATEGORY carries no buffer, so the `org-mode' test is made against the
current buffer: call this with the buffer of interest current."
  (mapcar #'gmacs--export-format-plist
          (cond
           ((equal category "chat") gmacs--export-chat-formats)
           ((and (equal category "outline") (gmacs--export-org-buffer-p))
            gmacs--export-org-formats)
           (t nil))))

;;;; File names

(defun gmacs--export-sanitize-name (name)
  "Return NAME reduced to a safe file name stem over [A-Za-z0-9._-].
Every other character becomes \"_\", runs of \"_\" collapse, leading
and trailing dots, underscores and hyphens are removed so the result is
never hidden, never \".\" or \"..\" and never looks like an option, and
the result is truncated to `gmacs--export-max-name-length'.  Falls back
to \"export\" when nothing survives."
  (let* ((plain (if (stringp name) (substring-no-properties name) ""))
         (safe (replace-regexp-in-string "[^A-Za-z0-9._-]" "_" plain t t))
         (collapsed (replace-regexp-in-string "_+" "_" safe t t))
         (trimmed (replace-regexp-in-string
                   "\\`[._-]+\\|[._-]+\\'" "" collapsed t t))
         (short (if (> (length trimmed) gmacs--export-max-name-length)
                    (replace-regexp-in-string
                     "[._-]+\\'" ""
                     (substring trimmed 0 gmacs--export-max-name-length) t t)
                  trimmed)))
    (if (string-empty-p short) "export" short)))

(defun gmacs--export-buffer-stem (buffer)
  "Return the sanitised file name stem for exports of BUFFER.
A buffer visiting a file loses its own extension, so notes.org exports
as notes.html rather than notes.org.html."
  (with-current-buffer buffer
    (let* ((name (buffer-name))
           (sans (if (buffer-file-name) (file-name-sans-extension name) name)))
      (gmacs--export-sanitize-name (if (string-empty-p sans) name sans)))))

(defun gmacs--export-candidate (directory stem extension index)
  "Return candidate INDEX for STEM.EXTENSION in DIRECTORY.
Index 0 is the bare name; index N > 0 appends -N to the stem."
  (expand-file-name (if (zerop index)
                        (format "%s.%s" stem extension)
                      (format "%s-%d.%s" stem index extension))
                    directory))

;;;; Writing

(defun gmacs--export-write (string path)
  "Write STRING to the new file PATH as UTF-8 and return the bytes written.
The file is created exclusively: if PATH already exists, as a file, a
directory or a dangling symlink, `file-already-exists' is signalled and
nothing is written.  No lock file is created and no hook runs."
  (let ((bytes (encode-coding-string string 'utf-8-unix t))
        (coding-system-for-write 'no-conversion)
        (create-lockfiles nil)
        (write-region-annotate-functions nil)
        (write-region-post-annotation-function nil))
    (write-region bytes nil path nil 'silent nil 'excl)
    (length bytes)))

(defun gmacs--export-check-path (path)
  "Return PATH expanded, or signal `gmacs-error' if it is not writable here.
PATH must be a non-empty local file name whose directory exists."
  (unless (and (stringp path) (not (string-empty-p path)))
    (gmacs-error "An export needs a file name to write to."))
  (let ((expanded (expand-file-name path)))
    (when (file-remote-p expanded)
      (gmacs-error "Gmacs only exports to local folders, not %s." expanded))
    (when (directory-name-p expanded)
      (gmacs-error "%s is a folder, not a file name." expanded))
    (unless (file-directory-p (file-name-directory expanded))
      (gmacs-error "The folder %s does not exist."
                   (file-name-directory expanded)))
    expanded))

(defun gmacs--export-write-new (string path)
  "Write STRING to PATH, refusing to overwrite.  Return the bytes written."
  (let ((expanded (gmacs--export-check-path path)))
    (condition-case nil
        (gmacs--export-write string expanded)
      (file-already-exists
       (gmacs-error "%s already exists; Gmacs never overwrites a file." expanded)))))

(defun gmacs--export-write-unique (string directory stem extension)
  "Write STRING to a fresh STEM[-N].EXTENSION in DIRECTORY.
Returns (PATH . BYTES).  An existing file is skipped, never replaced;
losing a race to another writer simply moves on to the next suffix."
  (let ((index 0)
        (result nil))
    (while (and (null result) (< index gmacs--export-max-attempts))
      (let ((candidate (gmacs--export-candidate directory stem extension index)))
        (unless (or (file-exists-p candidate) (file-symlink-p candidate))
          (condition-case nil
              (setq result (cons candidate (gmacs--export-write string candidate)))
            (file-already-exists nil))))
      (setq index (1+ index)))
    (or result
        (gmacs-error "Could not find a free file name for %s.%s in %s."
                     stem extension directory))))

;;;; Reading the source buffer

(defvar gmacs--export-last-path nil
  "The absolute path of the most recent successful `gmacs-export-buffer'.
Only `gmacs-export-reveal' reads it, as the default file to reveal.")

(defvar gmacs--export-written nil
  "True names of the files `gmacs-export-buffer' wrote this session.
Most recent first, at most `gmacs--export-max-remembered' of them.
`gmacs-export-reveal' accepts these wherever they are, so an earlier
export can still be revealed after the export folder setting changed.")

(defun gmacs--export-remember (path)
  "Record PATH as written by this session, for `gmacs-export-reveal'."
  (let ((true (file-truename path)))
    (setq gmacs--export-last-path path
          gmacs--export-written
          (seq-take (cons true (delete true gmacs--export-written))
                    gmacs--export-max-remembered))))

(defun gmacs--export-check-size (buffer limit)
  "Signal `gmacs-error' when BUFFER's accessible portion exceeds LIMIT chars.
An export works on the whole accessible portion in one go, on the
single thread the editor shares with every browser, so its size is
bounded; narrowing is how a user exports part of a long buffer."
  (let ((size (with-current-buffer buffer (- (point-max) (point-min)))))
    (when (> size limit)
      (gmacs-error "%s is too long to export (%d characters; the limit is %d).  Narrow it to the part you want and export again."
                   (buffer-name buffer) size limit))))

(defvar gmacs--export-source nil
  "The buffer whose view model is being rendered, while it is rendered.
Bound by `gmacs--export-chat-markdown-string' so that span text can be
cleaned with the text properties the view model deliberately does not
carry (API.org section 3.5).  nil outside a rendering.")

(defun gmacs--export-face-symbols (value)
  "Return the face symbols named by the face property VALUE.
VALUE is a face symbol, a list of faces, or an anonymous face plist;
anonymous faces name nothing and contribute no symbol."
  (cond ((and value (symbolp value)) (list value))
        ((and (consp value) (not (keywordp (car value))))
         (seq-filter (lambda (face) (and face (symbolp face) (not (keywordp face))))
                     value))
        (t nil)))

(defun gmacs--export-prompt-p (pos)
  "Return non-nil when the character at POS is part of a prompt.
A prompt is the shell's or the agent's, not the user's words; it is
recognised by `gmacs--export-prompt-faces' in `face' or `font-lock-face'."
  (cl-some (lambda (face) (memq face gmacs--export-prompt-faces))
           (append (gmacs--export-face-symbols (get-text-property pos 'face))
                   (gmacs--export-face-symbols
                    (get-text-property pos 'font-lock-face)))))

(defun gmacs--export-machinery-p (pos)
  "Return non-nil when the character at POS is invisible machinery."
  (cl-some (lambda (property) (get-text-property pos property))
           gmacs--export-machinery-properties))

(defun gmacs--export-control-p (pos)
  "Return non-nil when the character at POS belongs to a clickable control."
  (cl-some (lambda (property) (get-text-property pos property))
           gmacs--export-control-properties))

(defun gmacs--export-input-p (pos)
  "Return non-nil when the character at POS is input the user typed.
That is comint's input field, or text in `gmacs--export-input-faces'.
Input is the user's own words and is never cleaned of anything."
  (or (eq (get-text-property pos 'field) 'input)
      (cl-some (lambda (face) (memq face gmacs--export-input-faces))
               (append (gmacs--export-face-symbols (get-text-property pos 'face))
                       (gmacs--export-face-symbols
                        (get-text-property pos 'font-lock-face))))))

(defun gmacs--export-mark-glyphs (text)
  "Return TEXT with every chrome glyph replaced by `gmacs--export-glyph-mark'."
  (replace-regexp-in-string gmacs--export-glyph-regexp
                            (string gmacs--export-glyph-mark) text t t))

(defun gmacs--export-drop-glyph-marks (text)
  "Return TEXT with every run of glyph marks, and the blanks around it, removed.
A run at the start or end of a line leaves nothing behind; a run between
two words leaves one space, so the words do not fuse."
  (let ((regexp (format "[ \t]*%c\\(?:[ \t]*%c\\)*[ \t]*"
                        gmacs--export-glyph-mark gmacs--export-glyph-mark))
        (start 0)
        (parts nil))
    (while (string-match regexp text start)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (at-bol (or (zerop beg) (eq (aref text (1- beg)) ?\n)))
             (at-eol (or (= end (length text)) (eq (aref text end) ?\n))))
        (push (substring text start beg) parts)
        (push (if (or at-bol at-eol) "" " ") parts)
        (setq start end)))
    (push (substring text start) parts)
    (apply #'concat (nreverse parts))))

(defun gmacs--export-strip-glyphs (text)
  "Return TEXT without any chrome glyph, each with the blanks around it.
Used only to compare a code panel's label line with its language."
  (gmacs--export-drop-glyph-marks
   (gmacs--export-mark-glyphs (if (stringp text) text ""))))

(defun gmacs--export-strip-leading-glyphs (text)
  "Return TEXT without the run of chrome glyphs and blanks it starts with.
Used for a section title, where no source position is known: the
disclosure triangle and status tick of a fragment lead its title, while
a glyph later in a title is somebody's words and is kept."
  (let ((plain (if (stringp text) text "")))
    (if (string-match (concat "\\`\\(?:[ \t]*" gmacs--export-glyph-regexp "\\)+[ \t]*")
                      plain)
        (substring plain (match-end 0))
      plain)))

(defun gmacs--export-source-text-p (text pos)
  "Return non-nil when TEXT is exactly the source buffer's text at POS."
  (and (buffer-live-p gmacs--export-source)
       (stringp text)
       (integerp pos)
       (with-current-buffer gmacs--export-source
         (let ((end (+ pos (length text))))
           (and (>= pos (point-min))
                (<= end (point-max))
                (string= text (buffer-substring-no-properties pos end)))))))

(defun gmacs--export-clean-source (beg end)
  "Return the source text from BEG to END as a transcript shows it.
Walks the text one run of identical properties at a time, so the cost
is proportional to the number of runs rather than of characters.
Prompts and invisible machinery are left out entirely; in a clickable
control, the chrome glyphs are left out and its words are kept.  Input
the user typed is kept exactly as typed."
  (with-current-buffer gmacs--export-source
    (let ((pos beg)
          (parts nil))
      (while (< pos end)
        (let ((next (min end (or (next-property-change pos nil end) end))))
          (cond
           ((or (gmacs--export-machinery-p pos) (gmacs--export-prompt-p pos)))
           ((gmacs--export-input-p pos)
            (push (buffer-substring-no-properties pos next) parts))
           ((gmacs--export-control-p pos)
            (push (gmacs--export-mark-glyphs
                   (buffer-substring-no-properties pos next))
                  parts))
           (t (push (buffer-substring-no-properties pos next) parts)))
          (setq pos (max next (1+ pos)))))
      (gmacs--export-drop-glyph-marks (apply #'concat (nreverse parts))))))

(defun gmacs--export-span-text (span)
  "Return the text of SPAN as a transcript shows it.
When the span is verbatim source text, it is cleaned against the source
buffer's properties; otherwise it is used as is."
  (let ((text (plist-get span :text))
        (pos (plist-get span :pos)))
    (cond ((not (stringp text)) "")
          ((gmacs--export-source-text-p text pos)
           (gmacs--export-clean-source pos (+ pos (length text))))
          (t text))))

;;;; Markdown rendering helpers

(defun gmacs--export-vector (value)
  "Return VALUE as a vector: vectors as is, lists converted, else empty."
  (cond ((vectorp value) value)
        ((listp value) (vconcat value))
        (t (vector))))

(defun gmacs--export-md-escape (text)
  "Return TEXT escaped for use inside a single line of Markdown.
Used for headings, labels, link text and table cells, where the text is
ours to present rather than content the user wrote.  Newlines become
spaces."
  (let* ((plain (if (stringp text) (substring-no-properties text) ""))
         (flat (replace-regexp-in-string "[\r\n]+" " " plain t t)))
    (replace-regexp-in-string "[][\\\\`*_#<>|]" "\\\\\\&" flat t)))

(defun gmacs--export-md-fence (text)
  "Return a backtick fence long enough to enclose TEXT unambiguously."
  (let ((longest 0)
        (start 0))
    (while (string-match "`+" text start)
      (setq longest (max longest (- (match-end 0) (match-beginning 0)))
            start (match-end 0)))
    (make-string (max 3 (1+ longest)) ?`)))

(defun gmacs--export-md-code-block (text &optional language)
  "Return TEXT as a fenced Markdown code block tagged with LANGUAGE."
  (let* ((body (string-trim-right (or text "") "[ \t\n]+"))
         (fence (gmacs--export-md-fence body))
         (tag (if (and (stringp language)
                       (string-match-p "\\`[A-Za-z0-9_+.#-]+\\'" language))
                  language
                "")))
    (concat fence tag "\n" body (if (string-empty-p body) "" "\n") fence)))

(defun gmacs--export-blank-line-p (line)
  "Return non-nil when LINE holds nothing but whitespace."
  (string-match-p "\\`[ \t\r\f\v]*\\'" line))

(defun gmacs--export-code-body (text language)
  "Return (BODY . LANGUAGE) for the code TEXT, its chrome removed.
The view model keeps a code block's opening fence or panel label and
its closing fence as text, so that nothing is lost on screen; here they
are removed, because the export writes its own fence.  An opening fence
also supplies the language when LANGUAGE is not a string."
  (let ((lines (split-string (or text "") "\n"))
        (lang (and (stringp language) (not (string-empty-p language)) language))
        (fence nil))
    (while (and lines (gmacs--export-blank-line-p (car lines)))
      (pop lines))
    (when lines
      (let ((first (string-trim (car lines))))
        (cond
         ((string-match "\\`\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\([^ \t`~{]*\\)" first)
          (setq fence (match-string 1 first))
          (let ((tag (match-string 2 first)))
            (unless (or lang (string-empty-p tag))
              (setq lang tag)))
          (pop lines))
         ((and lang (string-equal-ignore-case
                     (string-trim (gmacs--export-strip-glyphs first)) lang))
          (pop lines)))))
    (setq lines (nreverse lines))
    (while (and lines (gmacs--export-blank-line-p (car lines)))
      (pop lines))
    (when (and fence lines
               (string-match-p (concat "\\`[ \t]*" (regexp-quote fence)
                                       (if (eq (aref fence 0) ?`) "`*" "~*")
                                       "[ \t]*\\'")
                               (car lines)))
      (pop lines)
      (while (and lines (gmacs--export-blank-line-p (car lines)))
        (pop lines)))
    (setq lines (nreverse lines))
    (while (and lines (gmacs--export-blank-line-p (car lines)))
      (pop lines))
    (cons (string-join lines "\n") lang)))

(defun gmacs--export-md-link-target (link)
  "Return LINK formatted as a Markdown link destination."
  (if (string-match-p "[ ()<>]" link)
      (concat "<"
              (replace-regexp-in-string
               ">" "%3E" (replace-regexp-in-string "<" "%3C" link t t) t t)
              ">")
    link))

(defun gmacs--export-linkable-p (link)
  "Return non-nil when LINK is a destination a reader can follow.
That is a URL with a scheme, or an absolute file name; a button's help
text or a command name is not."
  (and (stringp link)
       (not (string-match-p "[ \t\n]" link))
       (or (string-match-p "\\`[A-Za-z][A-Za-z0-9+.-]*:[^ ]" link)
           (string-prefix-p "/" link))))

(defun gmacs--export-md-spans (node)
  "Return the text of NODE's spans as Markdown.
Span text is emitted verbatim, because chat content is very often
Markdown already and escaping it would destroy it.  A span carrying a
followable link to something other than its own text becomes an inline
link."
  (let ((spans (gmacs-node-children node))
        (parts nil))
    (dotimes (i (length spans))
      (let* ((span (aref spans i))
             (text (gmacs--export-span-text span))
             (link (plist-get span :link)))
        (push (if (and (gmacs--export-linkable-p link)
                       (not (string-empty-p (string-trim text)))
                       (not (equal link (string-trim text))))
                  (format "[%s](%s)" (gmacs--export-md-escape (string-trim text))
                          (gmacs--export-md-link-target link))
                text)
              parts)))
    (apply #'concat (nreverse parts))))

(defun gmacs--export-md-heading (level text)
  "Return a Markdown ATX heading of LEVEL (clamped to 1..6) for TEXT."
  (concat (make-string (max 1 (min 6 level)) ?#) " "
          (let ((escaped (gmacs--export-md-escape (string-trim (or text "")))))
            (if (string-empty-p escaped) "Untitled" escaped))))

(defun gmacs--export-md-table (node)
  "Return the table NODE as a GitHub-flavoured Markdown table."
  (let* ((columns (gmacs--export-vector (plist-get node :columns)))
         (rows (gmacs-node-children node))
         (width (length columns))
         (cell (lambda (s)
                 (let ((e (gmacs--export-md-escape s)))
                   (if (string-empty-p e) " " e)))))
    (dotimes (i (length rows))
      (setq width (max width (length (gmacs--export-vector
                                      (plist-get (aref rows i) :cells))))))
    (if (zerop width)
        ""
      (let ((header (cl-loop for i below width
                             collect (funcall cell
                                              (if (< i (length columns))
                                                  (plist-get (aref columns i) :label)
                                                ""))))
            (lines nil))
        (push (concat "| " (mapconcat #'identity header " | ") " |") lines)
        (push (concat "|" (mapconcat (lambda (_) " --- ") header "|") "|") lines)
        (dotimes (r (length rows))
          (let ((cells (gmacs--export-vector (plist-get (aref rows r) :cells))))
            (push (concat "| "
                          (mapconcat #'identity
                                     (cl-loop for i below width
                                              collect (funcall cell
                                                               (if (< i (length cells))
                                                                   (aref cells i)
                                                                 "")))
                                     " | ")
                          " |")
                  lines)))
        (mapconcat #'identity (nreverse lines) "\n")))))

(defun gmacs--export-md-diff (node)
  "Return the diff NODE as a fenced unified diff."
  (let ((out nil)
        (files (gmacs-node-children node)))
    (dotimes (f (length files))
      (let* ((file (aref files f))
             (path (or (plist-get file :path) ""))
             (old (plist-get file :oldPath))
             (status (plist-get file :status)))
        (push (concat "--- " (if (equal status "added") "/dev/null"
                               (concat "a/" (if (stringp old) old path))))
              out)
        (push (concat "+++ " (if (equal status "removed") "/dev/null"
                               (concat "b/" path)))
              out)
        (let ((hunks (gmacs-node-children file)))
          (dotimes (h (length hunks))
            (let ((hunk (aref hunks h)))
              (push (or (plist-get hunk :header) "@@") out)
              (let ((lines (gmacs-node-children hunk)))
                (dotimes (l (length lines))
                  (let ((line (aref lines l)))
                    (push (concat (pcase (plist-get line :kind)
                                    ("added" "+")
                                    ("removed" "-")
                                    (_ " "))
                                  (or (plist-get line :text) ""))
                          out)))))))))
    (gmacs--export-md-code-block (mapconcat #'identity (nreverse out) "\n")
                                 "diff")))

(defun gmacs--export-label-section-p (node)
  "Return non-nil when the section NODE is a fragment label, not a heading.
Agent transcripts fold thoughts and tool calls into collapsible
fragments whose title is interface text (\"Thinking\", \"Ran a command\").
Such a title, recognised by being collapsible or by starting with a
chrome glyph, reads as a line of the transcript, not as a document
heading."
  (let ((title (plist-get node :title)))
    (or (eq (plist-get node :collapsed) t)
        (and (stringp title)
             (string-match-p (concat "\\`[ \t]*" gmacs--export-glyph-regexp)
                             title)))))

;;;; Markdown rendering of the view model

(defun gmacs--export-md-blocks (node level)
  "Return a list of (KIND . TEXT) Markdown blocks for NODE.
LEVEL is the heading level of the enclosing context, so a section or a
turn inside it renders one level deeper.  KIND is `line' for a line
node, which `gmacs--export-md-join' gathers with its neighbours into
one preformatted block, and `block' for everything else.
Charts and buttons are derived rather than source text and render
nothing."
  (let ((type (and (consp node) (plist-get node :type))))
    (cond
     ((not (consp node)) nil)
     ((equal type "line")
      (list (cons 'line (string-trim-right (gmacs--export-md-spans node)))))
     ((equal type "paragraph")
      (let ((text (string-trim (gmacs--export-md-spans node))))
        (and (not (string-empty-p text))
             (list (cons 'block text)))))
     ((equal type "span")
      (list (cons 'line (gmacs--export-span-text node))))
     ((equal type "code")
      (let ((body (gmacs--export-code-body (gmacs--export-md-spans node)
                                           (plist-get node :language))))
        (and (not (string-empty-p (string-trim (car body))))
             (list (cons 'block (gmacs--export-md-code-block
                                 (car body) (cdr body)))))))
     ((equal type "section")
      (let ((title (string-trim (gmacs--export-strip-leading-glyphs
                                 (plist-get node :title))))
            (children (gmacs--export-md-children node (1+ level))))
        (cond
         ((gmacs--export-label-section-p node)
          (if (string-empty-p title)
              children
            (cons (cons 'block (gmacs--export-md-escape title)) children)))
         (t
          (cons (cons 'block (gmacs--export-md-heading (1+ level) title))
                children)))))
     ((equal type "table")
      (let ((table (gmacs--export-md-table node)))
        (and (not (string-empty-p table)) (list (cons 'block table)))))
     ((equal type "diff")
      (list (cons 'block (gmacs--export-md-diff node))))
     ((equal type "html")
      (let ((html (plist-get node :html)))
        (and (stringp html) (not (string-empty-p (string-trim html)))
             (list (cons 'block (gmacs--export-md-code-block html "html"))))))
     ((member type '("chart" "button")) nil)
     ((equal type "chat") (gmacs--export-md-chat node level))
     ((equal type "document") (gmacs--export-md-children node level))
     (t
      ;; An unknown or untyped node: keep its text, never drop it.
      (let ((text (gmacs-node-text node)))
        (and (not (string-empty-p (string-trim text)))
             (list (cons 'block text))))))))

(defun gmacs--export-label-line-p (node)
  "Return non-nil when the line NODE is a fragment label, not output.
agent-shell writes a fragment's status (a disclosure triangle, a tick,
a kind such as \"Command\") as a clickable label on the line its
title continues.  Such a line starts with a chrome glyph that is itself
part of a clickable control in the source buffer; a line of output
that merely starts with a tick is not a control, and stays a line."
  (and (consp node)
       (equal (plist-get node :type) "line")
       (buffer-live-p gmacs--export-source)
       (let* ((spans (gmacs-node-children node))
              (span (and (> (length spans) 0) (aref spans 0)))
              (text (and (consp span) (plist-get span :text)))
              (pos (and (consp span) (plist-get span :pos))))
         (and (stringp text)
              (integerp pos)
              (let ((offset (and (string-match
                                  (concat "\\`[ \t]*\\("
                                          gmacs--export-glyph-regexp "\\)")
                                  text)
                                 (match-beginning 1))))
                (and offset
                     (gmacs--export-source-text-p text pos)
                     (with-current-buffer gmacs--export-source
                       (let ((glyph (+ pos offset)))
                         (and (<= (point-min) glyph) (< glyph (point-max))
                              (gmacs--export-control-p glyph))))))))))

(defun gmacs--export-md-children (node level)
  "Return the concatenated Markdown blocks of NODE's children at LEVEL.
A fragment label line (see `gmacs--export-label-line-p') is written as
a line of prose without its glyphs, joined to the title of the fragment
that follows it, as it reads on screen: \"Command Reverse a sample
list\"."
  (let ((children (gmacs-node-children node))
        (out nil)
        (label nil))
    (dotimes (i (length children))
      (let ((child (aref children i)))
        (if (gmacs--export-label-line-p child)
            (let ((text (string-trim (gmacs--export-md-spans child))))
              (when label (push (list (cons 'block label)) out))
              (setq label (and (not (string-empty-p text))
                               (gmacs--export-md-escape text))))
          (let ((blocks (gmacs--export-md-blocks child level)))
            (when label
              (if (and blocks
                       (equal (plist-get child :type) "section")
                       (gmacs--export-label-section-p child)
                       (not (string-empty-p
                             (string-trim (gmacs--export-strip-leading-glyphs
                                           (plist-get child :title))))))
                  (setq blocks (cons (cons 'block (concat label " " (cdr (car blocks))))
                                     (cdr blocks)))
                (push (list (cons 'block label)) out))
              (setq label nil))
            (push blocks out)))))
    (when label (push (list (cons 'block label)) out))
    (apply #'append (nreverse out))))

(defun gmacs--export-blocks-content-p (blocks)
  "Return non-nil when any of BLOCKS carries more than whitespace."
  (cl-some (lambda (block) (not (string-empty-p (string-trim (cdr block)))))
           blocks))

(defun gmacs--export-turn-label (turn)
  "Return the heading text for the chat TURN's side of the conversation."
  (let ((role (plist-get turn :role)))
    (or (cdr (assoc role gmacs--export-role-labels))
        (and (stringp role) (not (string-empty-p role)) (capitalize role))
        "Turn")))

(defun gmacs--export-md-chat (node level)
  "Return the Markdown blocks of the chat NODE, its headings at LEVEL + 1.
A heading names a side of the conversation and is written when the side
changes, so a tool call or a thought the assistant made sits under the
assistant's heading rather than interrupting it.  System turns before
the first user turn are the session's start-up (a banner, a handshake),
and system turns after the last turn of the conversation are its input
area (an input box, a key hint); neither is conversation, and both are
left out.  System turns between are kept.  A turn that is empty once
prompts and machinery are removed, such as the bare trailing prompt,
writes nothing."
  (let* ((turns (append (gmacs-node-children node) nil))
         (system-p (lambda (turn) (equal (plist-get turn :role) "system")))
         (first-user (cl-position "user" turns
                                  :key (lambda (turn) (plist-get turn :role))
                                  :test #'equal))
         (last-spoken (cl-position-if-not system-p turns :from-end t))
         (index 0)
         (side nil)
         (out nil))
    (dolist (turn turns)
      (unless (and (funcall system-p turn)
                   (or (and first-user (< index first-user))
                       (and last-spoken (> index last-spoken))))
        (let ((blocks (gmacs--export-md-children turn (1+ level))))
          (when (gmacs--export-blocks-content-p blocks)
            (let ((label (gmacs--export-turn-label turn)))
              (unless (equal label side)
                (push (list (cons 'block (gmacs--export-md-heading (1+ level) label)))
                      out)
                (setq side label)))
            (push blocks out))))
      (setq index (1+ index)))
    (apply #'append (nreverse out))))

(defun gmacs--export-line-run (texts)
  "Return the run of line TEXTS as one preformatted Markdown block, or nil.
Line nodes are terminal output, whose spacing and line breaks are its
meaning: as Markdown prose a reader would fold the lines together and
turn indented ones into code.  Blank lines at either end are dropped; a
run of nothing but blank lines yields nil."
  (let ((lines texts))
    (while (and lines (gmacs--export-blank-line-p (car lines)))
      (pop lines))
    (setq lines (reverse lines))
    (while (and lines (gmacs--export-blank-line-p (car lines)))
      (pop lines))
    (and lines
         (gmacs--export-md-code-block (string-join (nreverse lines) "\n")))))

(defun gmacs--export-md-join (blocks)
  "Join the (KIND . TEXT) BLOCKS into one Markdown string.
Each maximal run of adjacent `line' blocks becomes one preformatted
block, so terminal output keeps its line structure; blocks are
separated by a blank line."
  (let ((out nil)
        (run nil))
    (dolist (block (append blocks (list (cons 'end nil))))
      (if (eq (car block) 'line)
          (push (cdr block) run)
        (when run
          (let ((text (gmacs--export-line-run (nreverse run))))
            (when text (push text out)))
          (setq run nil))
        (when (eq (car block) 'block)
          (push (cdr block) out))))
    (mapconcat #'identity (nreverse out) "\n\n")))

(defun gmacs--export-whole-region (buffer)
  "Return the region covering the whole accessible portion of BUFFER."
  (with-current-buffer buffer
    (list :start (point-min) :end (point-max) :bufferEnd (point-max))))

(defun gmacs--export-chat-model (buffer)
  "Return the view model of the whole accessible portion of BUFFER."
  (gmacs-extract buffer (gmacs--export-whole-region buffer)))

(defun gmacs--export-stamp ()
  "Return the line saying when and by what an export was made."
  (format "*Exported from Emacs by Gmacs on %s*"
          (format-time-string "%Y-%m-%d %H:%M")))

(defun gmacs--export-chat-markdown-string (buffer &optional model)
  "Return the Markdown transcript of BUFFER, from MODEL when given.
MODEL defaults to a fresh extraction over the whole accessible buffer.
The transcript is a level-1 heading naming the buffer, a line saying
when it was exported, then the conversation.  When extraction failed
outright, the buffer text is exported verbatim in a fenced block rather
than exporting the error message, because an export must never lose
the user's content.  A buffer longer than `gmacs--export-max-chat-chars'
signals `gmacs-error' before anything is extracted."
  (gmacs--export-check-size buffer gmacs--export-max-chat-chars)
  (let* ((model (or model (gmacs--export-chat-model buffer)))
         (gmacs--export-source buffer)
         (title (gmacs--export-md-heading
                 1 (with-current-buffer buffer (buffer-name))))
         (failed (equal (gmacs-model-extractor model) "none"))
         (body (if failed
                   (gmacs--export-md-code-block
                    (with-current-buffer buffer
                      (buffer-substring-no-properties (point-min) (point-max))))
                 (gmacs--export-md-join
                  (gmacs--export-md-blocks (gmacs-model-view model) 1)))))
    (concat title "\n\n" (gmacs--export-stamp) "\n"
            (if (string-empty-p (string-trim body)) "" (concat "\n" body "\n")))))

;;;; Org export

(defun gmacs--export-refuse-input (&rest _)
  "Signal that an export tried to prompt.
Bound over the minibuffer readers for the duration of an org export: a
browser-initiated export has nobody at the minibuffer, and waiting for
one would wedge the daemon's single thread."
  (gmacs-error "The export needed an answer to a question; run it from Emacs instead."))

(defconst gmacs--export-eval-macro-regexp "\\`[ \t]*(eval\\>"
  "Regexp matching an Org macro template that runs Emacs Lisp.
Org itself recognises such a template by this prefix and turns it into
a function it calls when the macro is expanded.")

(defun gmacs--export-eval-macro-p (value)
  "Return non-nil when the macro template VALUE runs Emacs Lisp."
  (and (stringp value)
       (string-match-p gmacs--export-eval-macro-regexp value)))

(defun gmacs--export-refuse-eval-macro (name buffer-name)
  "Signal that the document BUFFER-NAME defines the eval macro NAME."
  (gmacs-error "%s defines the macro %s, which runs Emacs Lisp; Gmacs never runs a document's code.  Export it from Emacs instead."
               buffer-name name))

(defun gmacs--export-macro-guard (original buffer-name)
  "Return a stand-in for `org-macro--set-templates' that refuses eval macros.
ORIGINAL is the real function.  `org-macro--set-templates' is the one
place Org turns an \"(eval ...)\" template into a function it later
calls, and it sees every template: the document's own #+MACRO lines,
those of its setup files and included files, Org's built-in ones and
the user's `org-export-global-macros'.  Org builds one eval template
itself, for a #+DATE holding a timestamp, and the user's global macros
are the user's own configuration; any other eval template comes from
the document, and the export of BUFFER-NAME is refused."
  (lambda (templates)
    (let ((allowed (cons (and (fboundp 'org-macro--find-date)
                              (ignore-errors (org-macro--find-date)))
                         (and (boundp 'org-export-global-macros)
                              (mapcar #'cdr-safe org-export-global-macros)))))
      (dolist (template templates)
        (when (and (consp template)
                   (gmacs--export-eval-macro-p (cdr template))
                   (not (member (cdr template) allowed)))
          (gmacs--export-refuse-eval-macro (car template) buffer-name))))
    (funcall original templates)))

(defun gmacs--export-org-string (buffer format)
  "Return BUFFER exported by org-export to the Gmacs FORMAT id, as a string.
Org and the backend are required here, lazily.  The export never runs
the document's code: Babel evaluation is off, #+BIND is ignored, and a
document defining an \"(eval ...)\" macro, itself or through a setup
or included file, is refused with `gmacs-error'.  Remote resources are
never downloaded, broken links are marked rather than fatal, and any
prompt signals instead of blocking.  A buffer longer than
`gmacs--export-max-org-chars' is refused before any work is done."
  (let* ((entry (gmacs--export-format-entry format))
         (backend (plist-get entry :org-backend))
         (feature (plist-get entry :org-feature)))
    (unless (and backend (member format gmacs--export-org-formats))
      (gmacs-error "Org export has no format called %s." format))
    (unless (gmacs--export-org-buffer-p buffer)
      (gmacs-error "%s is not an Org buffer." (buffer-name buffer)))
    (gmacs--export-check-size buffer gmacs--export-max-org-chars)
    (require 'ox)
    (require 'org-macro)
    (require feature)
    (unless (fboundp 'org-macro--set-templates)
      ;; Without the one place eval templates are made, an included
      ;; file's macro could not be checked: refuse rather than risk it.
      (gmacs-error "This version of Org cannot be exported safely from the browser; export from Emacs instead."))
    (with-current-buffer buffer
      (let ((org-export-use-babel nil)
            (org-export-allow-bind-keywords nil)
            (org-resource-download-policy nil)
            (org-export-with-broken-links 'mark))
        (cl-letf (((symbol-function 'org-macro--set-templates)
                   (gmacs--export-macro-guard
                    (symbol-function 'org-macro--set-templates)
                    (buffer-name buffer)))
                  ((symbol-function 'y-or-n-p) #'gmacs--export-refuse-input)
                  ((symbol-function 'yes-or-no-p) #'gmacs--export-refuse-input)
                  ((symbol-function 'read-from-minibuffer) #'gmacs--export-refuse-input)
                  ((symbol-function 'read-string) #'gmacs--export-refuse-input)
                  ((symbol-function 'completing-read) #'gmacs--export-refuse-input))
          (let ((output (org-export-as backend)))
            (unless (stringp output)
              (gmacs-error "Org export produced no text."))
            (substring-no-properties output)))))))

;;;; Public API

(defun gmacs--export-live-buffer (buffer)
  "Return the live buffer BUFFER designates, or signal `gmacs-error'.
BUFFER is a buffer or a buffer name."
  (let ((buf (cond ((bufferp buffer) buffer)
                   ((stringp buffer) (get-buffer buffer)))))
    (unless (buffer-live-p buf)
      (gmacs-error "There is no buffer called %s."
                   (if (stringp buffer) buffer "that")))
    buf))

(defun gmacs-export-chat-markdown (buffer path)
  "Export the chat in BUFFER to Markdown at PATH and return the bytes written.
BUFFER is a buffer or a buffer name.  The whole accessible portion of
the buffer is extracted with `gmacs-extract' and its chat turns are
rendered as a Markdown transcript: a level-1 heading naming the buffer
and a line saying when it was exported, then a level-2 \"You\" or
\"Assistant\" heading each time the conversation changes sides, each
followed by what was said.  Prose is emitted verbatim, because chat
output is usually Markdown already; code is fenced with its language.

A transcript holds the conversation and not the interface around it:
the session start-up before the first prompt, the input area after the
last turn, the prompts themselves, invisible machinery and the glyphs of
clickable controls are left out.  What the user typed is kept exactly.
Collapsed thoughts and tool calls are kept, since the user can expand
them on screen.

A buffer whose accessible portion is longer than
`gmacs--export-max-chat-chars' signals `gmacs-error'; narrow it to
export part of it.

PATH must not exist: Gmacs never overwrites a file, and signals
`gmacs-error' instead.  The file is written as UTF-8."
  (let ((buf (gmacs--export-live-buffer buffer)))
    (gmacs--export-write-new (gmacs--export-chat-markdown-string buf) path)))

(defun gmacs-export-org (buffer format path)
  "Export the Org BUFFER in FORMAT to PATH via org-export; return bytes written.
BUFFER is a buffer or buffer name in `org-mode'.  FORMAT is one of the
ids \"html\", \"markdown\" or \"ascii\".  Org is loaded lazily here.
The document's code never runs: Babel code blocks are not evaluated,
#+BIND is ignored, and a document defining an \"(eval ...)\" macro
signals `gmacs-error'.  Nothing is downloaded.  A buffer longer than
`gmacs--export-max-org-chars' signals `gmacs-error'.

PATH must not exist: Gmacs never overwrites a file, and signals
`gmacs-error' instead.  The file is written as UTF-8."
  (let ((buf (gmacs--export-live-buffer buffer)))
    (gmacs--export-write-new (gmacs--export-org-string buf format) path)))

(defun gmacs--export-category (buffer)
  "Return the category BUFFER is exported as, as the browser sees it.
The browser offers the formats `gmacs-export-formats' gives for the
category of the model it renders, so the same category decides here.
A buffer whose winning extractor is a chat extractor is a \"chat\" from
the registration alone, without extracting anything, so a chat whose
extraction fails still reaches the raw-text fallback of
`gmacs-export-chat-markdown'.  An `org-mode' buffer takes the category
of an extraction over the region the browser renders, which is bounded
by `gmacs-region-for-buffer'; an extractor override can make it
something other than an outline.  When no extractor produced that model
(none is registered, or it failed), the `org-mode' buffer is an
\"outline\", since org-export needs no extractor and loses nothing.
Any other buffer takes its winning extractor's registered category, and
is extracted not at all."
  (let* ((registration (ignore-errors (gmacs-select-extractor buffer)))
         (registered (or (plist-get registration :category) "generic")))
    (cond
     ((equal registered "chat") "chat")
     ((gmacs--export-org-buffer-p buffer)
      (let ((model (ignore-errors (gmacs-extract buffer))))
        (if (or (null model)
                (equal (gmacs-model-extractor model) "none"))
            "outline"
          (gmacs-model-category model))))
     (t registered))))

(defun gmacs--export-buffer-1 (buffer format)
  "Export BUFFER in FORMAT under the export directory; see `gmacs-export-buffer'."
  (let* ((buf (gmacs--export-live-buffer buffer))
         (format-id (cond ((stringp format) format)
                          ((and format (symbolp format)) (symbol-name format))
                          (t (gmacs-error "No export format was chosen."))))
         (entry (or (gmacs--export-format-entry format-id)
                    (gmacs-error "Gmacs has no export format called %s." format-id)))
         (category (gmacs--export-category buf))
         (offered (mapcar (lambda (f) (plist-get f :id))
                          (with-current-buffer buf
                            (gmacs-export-formats category)))))
    (unless (member format-id offered)
      (gmacs-error "%s cannot be exported as %s."
                   (buffer-name buf) (plist-get entry :label)))
    (let* ((text (if (equal category "chat")
                     (gmacs--export-chat-markdown-string buf)
                   (gmacs--export-org-string buf format-id)))
           (directory (gmacs--export-directory)))
      (make-directory directory t)
      (let ((written (gmacs--export-write-unique
                      text directory (gmacs--export-buffer-stem buf)
                      (plist-get entry :extension))))
        (gmacs--export-remember (car written))
        (gmacs-log 'info "Exported %s as %s to %s (%d bytes)"
                   (buffer-name buf) format-id (car written) (cdr written))
        (list :path (car written) :format format-id :bytes (cdr written))))))

(defun gmacs-export-buffer (buffer format)
  "Export BUFFER in FORMAT and report where the file went.
BUFFER is a buffer or a buffer name; FORMAT is a format id from
`gmacs-export-formats' for the buffer's category.

Returns (:ok (:path P :format F :bytes N)) on success, or
\(:error (:code C :message M :detail D)) on failure; never signals.

The file is written under `gmacs-export-directory', which is created if
absent, with a name derived from the buffer name sanitised to
[A-Za-z0-9._-] plus the format's extension.  An existing file is never
overwritten: the name is uniquified with a numeric suffix instead.

The path is reported, never served: no exported file is ever reachable
over HTTP (DESIGN.org section 8)."
  (gmacs-safely "exporting a buffer"
    (gmacs--export-buffer-1 buffer format)))

(defun gmacs--export-inside-directory-p (true)
  "Return non-nil when the true name TRUE lies in the current export folder.
A broken folder setting answers nil rather than signalling, so it never
stops an earlier export from being revealed."
  (let ((root (ignore-errors
                (file-name-as-directory
                 (file-truename (gmacs--export-directory))))))
    (and root
         (or (string-prefix-p root true)
             (equal (file-name-as-directory true) root)))))

(defun gmacs--export-reveal-target (path)
  "Return PATH validated for revealing: an existing local file or folder.
Only a file this session exported, or a path inside the current export
directory, is revealed, so the Reveal action cannot be pointed at an
arbitrary location, yet an earlier export can still be revealed after
the folder setting changed."
  (unless (and (stringp path) (not (string-empty-p path)))
    (gmacs-error "There is nothing to reveal."))
  (let ((expanded (expand-file-name path)))
    (when (file-remote-p expanded)
      (gmacs-error "Gmacs only reveals local files."))
    (unless (file-exists-p expanded)
      (gmacs-error "%s no longer exists." expanded))
    (let ((true (file-truename expanded)))
      (unless (or (member true gmacs--export-written)
                  (gmacs--export-inside-directory-p true))
        (gmacs-error "Gmacs only reveals files it exported or files in the export folder.")))
    expanded))

(defun gmacs--export-reveal-via-command (path)
  "Reveal PATH with the `reveal-in-folder' command through Gmacs' actions.
Returns non-nil on success.  Used only when both gmacs-actions.el and
the third-party command are present; the command, not Gmacs, decides
how to reveal, and it is subject to the command filter like any other."
  (when (and (fboundp 'gmacs-actions-invoke)
             (commandp 'reveal-in-folder))
    (require 'dired)
    (let* ((dir (file-name-directory (directory-file-name path)))
           (listing (dired-noselect dir))
           (pos (with-current-buffer listing
                  (save-excursion
                    (and (dired-goto-file (directory-file-name path)) (point)))))
           (result (gmacs-actions-invoke listing 'reveal-in-folder (vector) pos)))
      (gmacs-result-ok-p result))))

(defun gmacs--export-reveal-read-path ()
  "Return the file `gmacs-export-reveal' reveals when called interactively.
That is the most recent export, unless there is none or a prefix
argument was given, in which case a file in the export folder is read."
  (if (and (not current-prefix-arg)
           (stringp gmacs--export-last-path)
           (file-exists-p gmacs--export-last-path))
      gmacs--export-last-path
    (read-file-name "Reveal exported file: " (gmacs--export-directory) nil t)))

(defun gmacs-export-reveal (path)
  "Reveal the exported file PATH in a directory listing and return t.
Uses the `reveal-in-folder' command through `gmacs-actions-invoke' when
both are available, else `dired-jump' to PATH in its directory, else
opens the containing directory in `dired'.  Never shells out to `open'
itself.

PATH must exist and be a file this session exported or lie inside
`gmacs-export-directory'; anything else signals `gmacs-error', so Reveal
cannot be aimed at arbitrary paths.

This is a command because the browser's Reveal button invokes it, with
PATH as its argument, through the same path as every other gesture
\(API.org section 8.8).  Called interactively it reveals the most
recent export; with a prefix argument it asks which file."
  (interactive (list (gmacs--export-reveal-read-path)))
  (let ((target (gmacs--export-reveal-target path)))
    (require 'dired)
    (cond
     ((ignore-errors (gmacs--export-reveal-via-command target)) t)
     ((fboundp 'dired-jump)
      (dired-jump nil (directory-file-name target))
      t)
     (t
      (dired (file-name-directory (directory-file-name target)))
      t))))

(provide 'gmacs-export)

;;; gmacs-export.el ends here
