;;; gmacs-code.el --- Code extractor, face-to-span mapping and Save for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; The `code' category (API.org section 10.9, DESIGN.org section 13
;; `feat/code').
;;
;; - `gmacs-code-probe' claims buffers whose major mode derives from
;;   `prog-mode', exactly as API.org section 10.9 says; structured-data
;;   and markup modes that do not (YAML, conf, XML, HTML, BibTeX) are left
;;   to the procedural cascade.  It runs at priority 60, the mode-family
;;   band of API.org section 5.4, so the more specific chat and VCS
;;   extractors still win where they claim.
;;
;; - `gmacs-code-extract' turns the requested region into a document holding
;;   one `code' node.  The node covers the region exactly, so concatenating
;;   its spans reproduces the region text (invariant I2).
;;
;; - `gmacs-code-node' builds that node.  Its spans come from the shared
;;   font-lock harvester `gmacs-spans-in-region', run once over the range;
;;   a span that crosses a line is then split after each newline, so no
;;   span ever carries text from two lines.  A span may end with the
;;   line's newline, never start the next line.  Faces become the closed
;;   set of `gmacs-face--*' classes of API.org section 8.6 inside that
;;   harvester, never here.
;;
;; - `gmacs-code-language' names the language for the browser's
;;   `gmacs-code--lang-*' class.
;;
;; - `gmacs-code-save-buffer' is Save.  It goes through the same command
;;   filter as every other browser-initiated command, refuses rather than
;;   prompts in every case where `save-buffer' would ask a question, and
;;   never invents a filename.
;;
;; Save in the browser is the curated `save-buffer' action (API.org
;; section 8.8: #gmacs-save-button invokes "save-buffer"), so the gesture
;; travels `invoke' -> `gmacs-actions-invoke' -> the command filter ->
;; `save-buffer'.  `gmacs-actions-invoke' calls the command directly, so
;; to make section 10.9's guarantees govern that gesture this module puts
;; one `:around' advice on `save-buffer'.  The advice acts only when
;; `save-buffer' is the command `gmacs-actions-invoke' is running, and
;; then hands the buffer to `gmacs-code-save-buffer', turning its
;; `:error' into a `user-error' that the actions module reports as
;; "command-failed".  Every other call, including C-x C-s typed in an
;; Emacs frame, reaches `save-buffer' untouched.  Unloading the feature
;; removes the advice.
;;
;; When gmacs-actions.el loads, this module makes sure Save leads that
;; module's curated `code' list, without replacing the rest of it.  The
;; buffer's modified state reaches the browser through the model envelope's
;; :buffer :modified field, which `gmacs-make-model' fills from
;; `buffer-modified-p'; nothing here duplicates it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gmacs-core)
;; gmacs-actions.el sits above this file in API.org section 1's load order,
;; but it is reached softly so this module loads, compiles and extracts on a
;; machine, or in a worktree, where it is absent.
(require 'gmacs-actions nil t)

(defvar gmacs-fontify-timeout)
(defvar jit-lock-mode)

(declare-function gmacs-actions-register-curated "gmacs-actions" (category specs))
(declare-function gmacs-actions-curated "gmacs-actions" (category))
(declare-function gmacs-actions-describe-command "gmacs-actions" (command))
(declare-function gmacs-server-command-allowed-p "gmacs-server" (command args))

;;;; Constants

(defconst gmacs--code-extractor-name 'gmacs-extractor-code
  "The registry name of the code extractor (API.org section 5.4).")

(defconst gmacs--code-priority 60
  "Registry priority of the code extractor.
Fixed by API.org section 5.4: the mode-family band, below the chat and
VCS package extractors and above the format-level diff extractor.")

(defconst gmacs--code-confidence 0.85
  "Confidence the code probe reports when it claims a buffer.")

(defconst gmacs--code-non-prog-languages
  '("html" "sgml" "xml" "yaml" "toml" "conf" "ini" "properties" "bibtex"
    "gitignore")
  "Languages of `gmacs--code-language-alist' whose modes are not code.
Their major modes do not derive from `prog-mode' (conf, nxml, sgml and
the YAML modes derive from `text-mode' or nothing), so the name-only
fallback of `gmacs--code-mode-p' must not claim them: API.org section
10.9 gives them to the procedural cascade.  They still have a language
string, which gmacs-procedural.el uses for its own code blocks.")

(defconst gmacs--code-generic-modes
  '(fundamental-mode prog-mode text-mode special-mode conf-mode)
  "Modes too generic to name a language.
A mode in this list never yields its own name from
`gmacs-code-language'; `conf-mode' is here because its derivatives name
the dialect and conf itself is better reported through them.")

(defconst gmacs--code-language-alist
  '(("emacs-lisp" . "elisp") ("lisp-interaction" . "elisp")
    ("lisp-data" . "elisp") ("elisp" . "elisp")
    ("lisp" . "lisp") ("common-lisp" . "lisp") ("scheme" . "scheme")
    ("clojure" . "clojure") ("clojurescript" . "clojurescript")
    ("clojurec" . "clojure") ("racket" . "racket") ("fennel" . "fennel")
    ("sh" . "shell") ("shell-script" . "shell") ("bash" . "shell")
    ("zsh" . "shell") ("fish" . "fish") ("powershell" . "powershell")
    ("bat" . "bat")
    ("js" . "javascript") ("js2" . "javascript") ("js3" . "javascript")
    ("javascript" . "javascript") ("rjsx" . "javascript")
    ("js-jsx" . "javascript") ("typescript" . "typescript") ("tsx" . "tsx")
    ("js-json" . "json") ("json" . "json") ("jsonc" . "json")
    ("json5" . "json")
    ("c" . "c") ("c++" . "cpp") ("cpp" . "cpp") ("objc" . "objc")
    ("csharp" . "csharp") ("java" . "java") ("kotlin" . "kotlin")
    ("scala" . "scala") ("groovy" . "groovy") ("swift" . "swift")
    ("go" . "go") ("go-mod" . "go-mod") ("go-work" . "go-work")
    ("rust" . "rust") ("rustic" . "rust") ("zig" . "zig") ("d" . "d")
    ("python" . "python") ("ruby" . "ruby") ("enh-ruby" . "ruby")
    ("perl" . "perl") ("cperl" . "perl") ("php" . "php") ("lua" . "lua")
    ("tcl" . "tcl") ("awk" . "awk") ("r" . "r") ("ess-r" . "r")
    ("julia" . "julia") ("octave" . "octave") ("matlab" . "matlab")
    ("fortran" . "fortran") ("f90" . "fortran") ("pascal" . "pascal")
    ("opascal" . "pascal") ("ada" . "ada") ("asm" . "asm")
    ("nasm" . "asm") ("verilog" . "verilog") ("vhdl" . "vhdl")
    ("haskell" . "haskell") ("elm" . "elm") ("erlang" . "erlang")
    ("elixir" . "elixir") ("heex" . "heex") ("ocaml" . "ocaml")
    ("tuareg" . "ocaml") ("fsharp" . "fsharp") ("sml" . "sml")
    ("prolog" . "prolog") ("idlwave" . "idl") ("dart" . "dart")
    ("nix" . "nix") ("terraform" . "hcl") ("hcl" . "hcl")
    ("sql" . "sql") ("graphql" . "graphql") ("protobuf" . "protobuf")
    ("css" . "css") ("scss" . "scss") ("less-css" . "less")
    ("html" . "html") ("mhtml" . "html") ("web" . "html") ("sgml" . "sgml")
    ("nxml" . "xml") ("xml" . "xml")
    ("yaml" . "yaml") ("toml" . "toml") ("conf-toml" . "toml")
    ("conf-unix" . "conf") ("conf-space" . "conf") ("conf-colon" . "conf")
    ("conf-xdefaults" . "conf") ("conf-ppd" . "conf")
    ("conf-windows" . "ini") ("conf-desktop" . "ini")
    ("conf-javaprop" . "properties")
    ("makefile" . "makefile") ("makefile-gmake" . "makefile")
    ("makefile-bsdmake" . "makefile") ("makefile-automake" . "makefile")
    ("makefile-imake" . "makefile") ("makefile-makepp" . "makefile")
    ("cmake" . "cmake") ("dockerfile" . "dockerfile")
    ("bibtex" . "bibtex") ("glsl" . "glsl") ("cuda" . "cuda")
    ("idl" . "idl") ("m4" . "m4") ("dts" . "devicetree")
    ("gitconfig" . "conf") ("gitignore" . "gitignore")
    ("gitattributes" . "conf"))
  "Map from a mode's stripped name to its language string.
The key is the major mode's name with \"-ts-mode\" or \"-mode\" removed.
A mode absent from this list falls back to its own stripped name,
sanitised to [a-z0-9-], so the browser's `gmacs-code--lang-*' class
always matches API.org section 8.4.")

(defconst gmacs--code-parent-depth 32
  "Upper bound on the derived-mode chain walked for a language.
Guards against a cyclic `derived-mode-parent' property.")

;;;; Language

(defun gmacs--code-strip-mode-name (mode)
  "Return MODE's name without \"-ts-mode\" or \"-mode\", or nil.
MODE is a symbol.  A symbol whose name does not end in \"-mode\" is
not a major-mode name and yields nil."
  (when (and mode (symbolp mode))
    (let ((name (symbol-name mode)))
      (cond
       ((string-suffix-p "-ts-mode" name)
        (substring name 0 (- (length name) (length "-ts-mode"))))
       ((string-suffix-p "-mode" name)
        (substring name 0 (- (length name) (length "-mode"))))
       (t nil)))))

(defun gmacs--code-mapped-language (mode)
  "Return the language `gmacs--code-language-alist' gives MODE, or nil."
  (let ((stripped (gmacs--code-strip-mode-name mode)))
    (and stripped
         (cdr (assoc (downcase stripped) gmacs--code-language-alist)))))

(defun gmacs--code-sanitize-language (name)
  "Return NAME lowercased and reduced to [a-z0-9-], or nil when empty."
  (when (stringp name)
    (let* ((lower (downcase name))
           (clean (replace-regexp-in-string "[^a-z0-9-]+" "-" lower))
           (trimmed (replace-regexp-in-string "\\`-+\\|-+\\'" "" clean)))
      (and (not (string-empty-p trimmed)) trimmed))))

(defun gmacs--code-mode-ancestry (mode)
  "Return MODE followed by its `derived-mode-parent' chain, without cycles."
  (let ((chain nil)
        (current mode)
        (depth 0))
    (while (and current (symbolp current)
                (not (memq current chain))
                (< depth gmacs--code-parent-depth))
      (push current chain)
      (setq current (get current 'derived-mode-parent))
      (setq depth (1+ depth)))
    (nreverse chain)))

(defun gmacs--code-language-for-mode (mode)
  "Return the language string for the major mode MODE, or nil.
MODE itself is looked up first, then each ancestor in turn, so a
private derivative of `python-mode' still reads as \"python\".  With no
mapping anywhere in the chain, MODE's own stripped and sanitised name is
used, unless MODE is one of `gmacs--code-generic-modes'."
  (when (and mode (symbolp mode))
    (or (cl-some #'gmacs--code-mapped-language (gmacs--code-mode-ancestry mode))
        (and (not (memq mode gmacs--code-generic-modes))
             (gmacs--code-sanitize-language
              (gmacs--code-strip-mode-name mode))))))

(defun gmacs-code-language (buffer)
  "Return the lowercase language string for BUFFER, or `:null'.
The language is derived from BUFFER's `major-mode' by stripping
\"-ts-mode\" or \"-mode\" and mapping the result through a fixed table,
so `emacs-lisp-mode' gives \"elisp\", `sh-mode' gives \"shell\",
`js-mode' gives \"javascript\" and `c++-ts-mode' gives \"cpp\".  A mode
absent from the table gives its own stripped name, reduced to
[a-z0-9-].  A generic mode such as `fundamental-mode', a mode name that
does not end in \"-mode\", or a BUFFER that is not a live buffer gives
`:null', never nil, so the value is safe in a JSON position."
  (let ((buf (gmacs--code-buffer buffer)))
    (or (and buf
             (gmacs--code-language-for-mode
              (buffer-local-value 'major-mode buf)))
        :null)))

;;;; Probe

(defun gmacs--code-buffer (buffer)
  "Return BUFFER as a live buffer object, or nil.
BUFFER may be a buffer or a buffer name."
  (let ((buf (cond ((bufferp buffer) buffer)
                   ((stringp buffer) (get-buffer buffer)))))
    (and (buffer-live-p buf) buf)))

(defun gmacs--code-mode-defined-p (mode)
  "Return non-nil when MODE's definition is loaded.
An autoload stub, or no function at all, is not a definition: its
`derived-mode-parent' is unknown until the library loads."
  (and (fboundp mode)
       (not (autoloadp (indirect-function mode)))))

(defun gmacs--code-mode-p (mode)
  "Return non-nil when the major mode MODE derives from `prog-mode'.
This is API.org section 10.9's test.  The one fallback is for a mode
whose library is not loaded -- a captured fixture sets `major-mode'
without running the mode, and loading a library from a probe is a side
effect a probe must not have: such a mode qualifies when the language
table maps its name to a programming language, never to one of
`gmacs--code-non-prog-languages'.  A loaded mode is judged by its
derivation alone."
  (and mode (symbolp mode)
       (or (provided-mode-derived-p mode 'prog-mode)
           (and (not (gmacs--code-mode-defined-p mode))
                (let ((language (gmacs--code-mapped-language mode)))
                  (and language
                       (not (member language gmacs--code-non-prog-languages))
                       t))))))

(defun gmacs-code-probe (buffer)
  "Return 0.85 when BUFFER's major mode derives from `prog-mode', else nil.
This is API.org section 10.9's contract: structured-data and markup
modes that do not derive from `prog-mode' (conf, XML, HTML, YAML,
BibTeX) are left to the procedural cascade.  A mode whose library is not
loaded is judged by its name, as `gmacs--code-mode-p' explains.
Minibuffers never qualify.  Buffers that a higher-priority extractor
also claims, such as a `comint' REPL, are resolved to that extractor by
the registry's priority order, not here.

Never signals, never moves point and never modifies BUFFER, as API.org
section 5.2 requires of every probe."
  (condition-case nil
      (let ((buf (gmacs--code-buffer buffer)))
        (and buf
             (not (minibufferp buf))
             (gmacs--code-mode-p (buffer-local-value 'major-mode buf))
             gmacs--code-confidence))
    (error nil)))

;;;; The code node

(defun gmacs--code-position (value buffer)
  "Return VALUE as an integer position in BUFFER, or signal.
VALUE may be an integer or a marker; a marker into another buffer is
rejected rather than silently reinterpreted."
  (cond
   ((integerp value) value)
   ((and (markerp value) (marker-position value)
         (or (null (marker-buffer value)) (eq (marker-buffer value) buffer)))
    (marker-position value))
   (t (gmacs-error "Gmacs: a code range bound must be a position in %s, got %S"
                   (buffer-name buffer) value))))

(defconst gmacs--code-fontify-chunk 2000
  "Characters fontified per step by `gmacs--code-fontify'.
The time budget is checked between steps, so this bounds how far one
step can overrun it.")

(defun gmacs--code-fontify-budget ()
  "Return the fontification time budget in seconds.
That is `gmacs-fontify-timeout' when it is a positive number, else 1.0."
  (if (and (boundp 'gmacs-fontify-timeout)
           (numberp gmacs-fontify-timeout)
           (> gmacs-fontify-timeout 0))
      gmacs-fontify-timeout
    1.0))

(defun gmacs--code-fontify (beg end)
  "Ensure font-lock faces exist from BEG to END in the current buffer.
Runs only when `font-lock-mode' and `jit-lock-mode' are both on and some
text in the range has not been fontified yet.  With `jit-lock-mode' off,
`font-lock-ensure' may fontify the whole buffer, which DESIGN.org
section 5 forbids, so nothing is done.

`with-timeout' cannot interrupt font-lock, which never waits for input,
so the range is fontified in steps of `gmacs--code-fontify-chunk'
characters, each starting at a line beginning, and the elapsed time is
checked between steps: once `gmacs-fontify-timeout' seconds have passed
no further step starts, and the rest of the range keeps whatever faces
it already had.  One step can overrun the budget by the cost of
fontifying one chunk.  A failure is logged, never signalled.  Returns
nil."
  (when (and (< beg end)
             (bound-and-true-p font-lock-mode)
             (bound-and-true-p jit-lock-mode)
             (fboundp 'font-lock-ensure)
             (text-property-not-all beg end 'fontified t))
    (let ((deadline (+ (float-time) (gmacs--code-fontify-budget)))
          (pos beg))
      (condition-case err
          (save-excursion
            (while (< pos end)
              (let ((next (min end (+ pos gmacs--code-fontify-chunk))))
                (when (< next end)
                  (goto-char next)
                  (let ((bol (line-beginning-position 2)))
                    ;; Prefer a line boundary; a single line longer than a
                    ;; chunk is still cut at the chunk size.
                    (when (and (> bol pos) (<= bol (+ next gmacs--code-fontify-chunk)))
                      (setq next (min end bol)))))
                (when (text-property-not-all pos next 'fontified t)
                  (font-lock-ensure pos next))
                (setq pos next)
                (when (and (< pos end) (> (float-time) deadline))
                  (gmacs-log 'warn "Fontifying %s stopped at %d of %d: over %ss"
                             (buffer-name) pos end (gmacs--code-fontify-budget))
                  (setq pos end)))))
        (error (gmacs-log 'warn "Fontifying %s failed: %s"
                          (buffer-name) (error-message-string err))))))
  nil)

(defun gmacs--code-split-span (span parent-id)
  "Return SPAN as a list of spans none of which crosses a line.
SPAN is a span from `gmacs-spans-in-region' under PARENT-ID.  When its
text holds a newline before its last character, it is cut after each
newline; every piece keeps the face and link, starts at its own buffer
position and takes the id (gmacs-make-id PARENT-ID \"sPOS\") the
harvester would have given a span starting there.  The pieces' text
concatenates to SPAN's text."
  (let* ((text (plist-get span :text))
         (len (length text))
         (cut (string-search "\n" text)))
    (if (or (null cut) (>= (1+ cut) len))
        (list span)
      (let ((pos (plist-get span :pos))
            (from 0)
            (pieces nil))
        (while (< from len)
          (let* ((nl (string-search "\n" text from))
                 (to (if nl (1+ nl) len))
                 (start (+ pos from))
                 (piece (copy-sequence span)))
            (setq piece (plist-put piece :id (gmacs-make-id parent-id
                                                            (format "s%d" start))))
            (setq piece (plist-put piece :pos start))
            (setq piece (plist-put piece :text (substring text from to)))
            (push piece pieces)
            (setq from to)))
        (nreverse pieces)))))

(defun gmacs--code-line-spans (beg end parent-id)
  "Return the spans from BEG to END under PARENT-ID, none crossing a line.
The range is harvested once by `gmacs-spans-in-region', then each span
whose text continues past a newline is split after it by
`gmacs--code-split-span'.  The result is the same as harvesting each
line separately, at a fraction of the cost: the spans cover BEG..END
exactly, newlines included, with no gaps and no overlaps (invariant
I2), and every id follows API.org section 4.5's recipe."
  (let ((spans nil))
    (mapc (lambda (span)
            (dolist (piece (gmacs--code-split-span span parent-id))
              (push piece spans)))
          (gmacs-spans-in-region beg end parent-id))
    (vconcat (nreverse spans))))

(defun gmacs-code-node (buffer beg end parent-id)
  "Return a \"code\" node spanning BEG..END of BUFFER under PARENT-ID.
BEG and END are positions (integers or markers into BUFFER), in either
order, clamped to BUFFER's accessible portion.  The node's id is
\(gmacs-make-id PARENT-ID (gmacs-pos-key BEG)), its :pos is BEG and its
:language is `gmacs-code-language'.

Its :spans come from one pass of `gmacs-spans-in-region', split after
every newline: no span carries text from two lines, a line's newline is
part of that line's last span, and the spans cover BEG..END exactly, so
the node's text is the region's text.  Faces are the closed class set of
API.org section 8.6.  Missing fontification is forced over the range
only, in steps, and no new step starts once `gmacs-fontify-timeout'
seconds have passed; see `gmacs--code-fontify'.  The work is
proportional to the range, so callers pass a bounded one, as
`gmacs-extract' does.

Signals `gmacs-error' when BUFFER is not a live buffer or a bound is not
a position; `gmacs-code-extract' runs inside `gmacs-safely', so a signal
there becomes the generic fallback model rather than a wedged daemon."
  (let ((buf (gmacs--code-buffer buffer)))
    (unless buf
      (gmacs-error "Gmacs: no live buffer %S for a code node" buffer))
    (unless (or (null parent-id) (stringp parent-id))
      (gmacs-error "Gmacs: a code node's parent id must be a string, got %S"
                   parent-id))
    (with-current-buffer buf
      (let* ((a (gmacs--code-position beg buf))
             (b (gmacs--code-position end buf))
             (from (max (point-min) (min (point-max) (min a b))))
             (to (max (point-min) (min (point-max) (max a b))))
             (id (gmacs-make-id parent-id (gmacs-pos-key from))))
        (gmacs--code-fontify from to)
        (gmacs-node-code :id id
                         :pos from
                         :language (gmacs-code-language buf)
                         :spans (gmacs--code-line-spans from to id))))))

;;;; Extraction

(defun gmacs--code-region-valid-p (region)
  "Return non-nil when REGION is a proper plist with integer :start and :end."
  (and (proper-list-p region)
       (cl-evenp (length region))
       (integerp (plist-get region :start))
       (integerp (plist-get region :end))))

(defun gmacs--code-region-bounds (region)
  "Return (START . END) for REGION in the current buffer.
REGION is (:start N :end N :bufferEnd N).  When it is not a proper plist
with integer :start and :end -- nil, a string, a dotted list, a missing
bound -- the region `gmacs-region-for-buffer' gives the current buffer
is used instead, the same fallback as gmacs-procedural.el, so a bad
REGION costs a window's worth of work, never the whole buffer.  Both
bounds are clamped to the accessible portion, so a stale region sent
for a buffer that has since shrunk still yields a valid range."
  (let* ((reg (if (gmacs--code-region-valid-p region)
                  region
                (gmacs-region-for-buffer (current-buffer))))
         (start (plist-get reg :start))
         (end (plist-get reg :end))
         (s (if (integerp start) start (point-min)))
         (e (if (integerp end) end (point-min)))
         (lo (max (point-min) (min (point-max) (min s e))))
         (hi (max (point-min) (min (point-max) (max s e)))))
    (cons lo hi)))

(defun gmacs-code-extract (buffer region)
  "Return the extraction result for the source-code BUFFER over REGION.
REGION is (:start N :end N :bufferEnd N), clamped to BUFFER's accessible
portion; a malformed REGION means `gmacs-region-for-buffer', never the
whole buffer.  A well-formed REGION is honoured in full, because the
node must cover exactly the region the model reports (invariant I2);
keeping it bounded is the caller's part, and `gmacs-extract' passes
the window plus `gmacs-render-margin', or `gmacs-render-span'
characters.  The view is the root document, id \"r\", holding one \"code\"
node from `gmacs-code-node' that covers the region exactly, so no text
is lost (invariant I2).  The category is \"code\".  Confidence is left
to the registry, which supplies the probe's 0.85, or 1.0 when the
extractor was forced by an override.  Actions are left empty so
`gmacs-extract' fills in the harvested set, whose primary entries are
the curated code actions with Save first.

Never writes to BUFFER, never changes its mode, and leaves point and
the restriction as they were."
  (let ((buf (gmacs--code-buffer buffer)))
    (unless buf
      (gmacs-error "Gmacs: no live buffer %S to extract as code" buffer))
    (with-current-buffer buf
      (save-excursion
        (save-restriction
          (let* ((bounds (gmacs--code-region-bounds region))
                 (start (car bounds))
                 (end (cdr bounds)))
            (gmacs-extraction
             :view (gmacs-node-document
                    :id (gmacs-make-id nil "r")
                    :pos start
                    :children (vector (gmacs-code-node buf start end "r")))
             :category "code")))))))

;;;; Save

(defvar gmacs--code-saving nil
  "Non-nil while `gmacs--code-do-save' is running `save-buffer' itself.
`gmacs--code-save-buffer-advice' then passes straight through, so the
call it made on the browser's behalf does not come back to it.")

(defun gmacs--code-error (code message &optional detail)
  "Return an `:error' result with CODE, MESSAGE and DETAIL, and log it.
DETAIL defaults to \"save-buffer\".  The shape is that of
`gmacs-safely', so callers handle every failure one way."
  (gmacs-log 'info "Save refused: %s" message)
  (list :error (list :code code
                     :message message
                     :detail (or detail "save-buffer"))))

(defun gmacs--code-command-allowed-p ()
  "Return non-nil when the command filter permits `save-buffer'.
The filter lives in gmacs-server.el.  When that module is not loaded no
filter function can have been registered, and the empty filter permits
everything (API.org section 6.8)."
  (or (not (fboundp 'gmacs-server-command-allowed-p))
      (gmacs-server-command-allowed-p 'save-buffer nil)))

(defun gmacs--code-save-refusal (file)
  "Return the reason saving to FILE would need a question, or nil.
`save-buffer' asks the user before writing when the file changed on
disk, when its directory is missing and when it is write-protected.  A
question from a browser-initiated save would block the editor's only
thread until someone answered it in an Emacs frame, so each case is
refused up front with a message saying what to do instead."
  (let ((directory (file-name-directory file)))
    (cond
     ((and directory (not (file-directory-p directory)))
      (format "The folder %s does not exist, so %s cannot be saved there."
              (abbreviate-file-name directory) (file-name-nondirectory file)))
     ;; The same test `basic-save-buffer' applies before asking.
     ((and (not (verify-visited-file-modtime (current-buffer)))
           (file-exists-p file))
      (format "%s changed on disk since Emacs last read or saved it.  Save it from Emacs to choose which version to keep."
              (file-name-nondirectory file)))
     ((not (file-writable-p file))
      (format "%s is write-protected, so it cannot be saved."
              (file-name-nondirectory file))))))

(defun gmacs--code-do-save (file)
  "Run `save-buffer' for FILE in the current buffer and return the result.
`inhibit-interaction' is bound, so any question that slips past
`gmacs--code-save-refusal' -- a coding-system choice, a final-newline
query, a user's `before-save-hook' -- fails at once instead of waiting
for an answer the browser cannot give."
  (condition-case err
      (let ((inhibit-interaction t)
            (gmacs--code-saving t))
        (save-buffer)
        (if (buffer-modified-p)
            (gmacs--code-error
             "command-failed"
             (format "%s still has unsaved changes after saving."
                     (file-name-nondirectory file)))
          (list :ok (list :file (substring-no-properties
                                 (or buffer-file-name file))
                          :modified :false))))
    (inhibited-interaction
     (gmacs--code-error
      "command-failed"
      (format "Saving %s needs an answer only Emacs can ask for.  Save it from Emacs."
              (file-name-nondirectory file))))
    (error
     (gmacs-log 'error "save-buffer failed in %s: %s"
                (buffer-name) (error-message-string err))
     (list :error (list :code "command-failed"
                        :message (error-message-string err)
                        :detail "save-buffer")))))

(defun gmacs-code-save-buffer (buffer)
  "Save BUFFER to its file through `save-buffer'.
Return (:ok (:file PATH :modified :false)) on success, or
\(:error (:code CODE :message MESSAGE :detail \"save-buffer\")).

BUFFER is a buffer or a buffer name.  CODE is \"no-such-buffer\" when it
is not live and \"command-denied\" when `gmacs-command-filter-functions'
refuses `save-buffer', because Save is a browser-initiated command like
any other.  Everything else is \"command-failed\": a buffer not
visiting a file -- Gmacs never invents a filename and never prompts for
one -- a file that changed on disk, a missing directory, a
write-protected file, any question `save-buffer' would have asked, and
any error it signalled.  Those file checks apply only to a modified
buffer, as they do in `save-buffer': a buffer with nothing to save
succeeds, whatever has happened to its file on disk.

Never signals, and never blocks waiting for input."
  (condition-case err
      (let ((buf (gmacs--code-buffer buffer)))
        (cond
         ((null buf)
          (gmacs--code-error "no-such-buffer"
                             (format "There is no buffer called %s." buffer)))
         ((not (buffer-local-value 'buffer-file-name buf))
          (gmacs--code-error
           "command-failed"
           (format "%s is not a file, so there is nowhere to save it.  Use Save As in Emacs to choose a file."
                   (buffer-name buf))))
         ((not (with-current-buffer buf (gmacs--code-command-allowed-p)))
          (gmacs--code-error "command-denied"
                             "Save is not allowed from the Gmacs interface."))
         (t
          (with-current-buffer buf
            (let* ((file buffer-file-name)
                   ;; `basic-save-buffer' asks its questions only when
                   ;; there is something to write; so does this.
                   (refusal (and (buffer-modified-p)
                                 (gmacs--code-save-refusal file))))
              (if refusal
                  (gmacs--code-error "command-failed" refusal)
                (gmacs--code-do-save file)))))))
    (error
     (gmacs-log 'error "Saving %S failed: %s" buffer (error-message-string err))
     (list :error (list :code "command-failed"
                        :message (error-message-string err)
                        :detail "save-buffer")))))

;;;; The browser's Save gesture

(defun gmacs--code-invoked-by-browser-p ()
  "Return non-nil when `save-buffer' is the command the browser invoked.
That is when `this-command' is `save-buffer', which
`gmacs-actions-invoke' binds to the command it runs, and
`gmacs-actions-invoke' is on the call stack.  C-x C-s typed in an Emacs
frame has no such caller.  The stack is walked only for `save-buffer',
and only up to the first match.  Never signals."
  (and (eq this-command 'save-buffer)
       (condition-case nil
           (catch 'gmacs--code-found
             (mapbacktrace (lambda (_evald function _args _flags)
                             (when (eq function 'gmacs-actions-invoke)
                               (throw 'gmacs--code-found t))))
             nil)
         (error nil))))

(defun gmacs--code-save-buffer-advice (original &rest args)
  "Route the browser's Save through `gmacs-code-save-buffer'.
An `:around' advice on `save-buffer': ORIGINAL is that function and
ARGS its arguments.  API.org section 8.8 has #gmacs-save-button invoke
\"save-buffer\", and section 10.9 says what Save must do: never prompt,
never invent a filename, fail with \"command-failed\".  When
`gmacs--code-invoked-by-browser-p' says the browser is the caller, the
current buffer goes to `gmacs-code-save-buffer' (ARGS, the backup
prefix, is ignored, since the browser cannot send one) and an `:error'
becomes a `user-error' carrying its message, which
`gmacs-actions-invoke' turns into a \"command-failed\" reply.  Every
other call, and the call `gmacs-code-save-buffer' itself makes, runs
ORIGINAL unchanged."
  (if (or gmacs--code-saving
          (not (gmacs--code-invoked-by-browser-p)))
      (apply original args)
    (let ((result (gmacs-code-save-buffer (current-buffer))))
      (unless (gmacs-result-ok-p result)
        (user-error "%s" (or (plist-get (gmacs-result-error result) :message)
                             "Save did not complete")))
      nil)))

(advice-add 'save-buffer :around #'gmacs--code-save-buffer-advice)

(defun gmacs-code-unload-function ()
  "Undo gmacs-code.el's change to `save-buffer' when the feature is unloaded.
Called by `unload-feature'.  Returns nil so the standard unloading
continues."
  (advice-remove 'save-buffer #'gmacs--code-save-buffer-advice)
  nil)

;;;; Curated actions

(defconst gmacs--code-save-spec '(save-buffer "Save")
  "The curated spec for Save, which must lead the \"code\" action bar.
It names `save-buffer' itself, so the browser's Save gesture is the real
command (DESIGN.org D1) and goes through `gmacs-actions-invoke' and the
command filter like every other gesture; `gmacs--code-save-buffer-advice'
then gives it the guarantees of `gmacs-code-save-buffer'.")

(defconst gmacs--code-curated-actions
  `(,gmacs--code-save-spec
    (undo "Undo")
    (comment-dwim "Comment or Uncomment")
    (indent-region "Reindent")
    (xref-find-definitions "Go to Definition")
    (xref-find-references "Find References")
    (imenu "Jump to Definition")
    (isearch-forward "Find"))
  "The fallback curated primary actions for the \"code\" category.
Registered only when gmacs-actions.el ships no \"code\" list of its own.
Save is first because DESIGN.org section 8 requires a visible Save.
Each entry is (COMMAND LABEL &optional DESTRUCTIVE), the SPECS shape of
`gmacs-actions-register-curated'.")

(defun gmacs--code-spec-for (command)
  "Return a curated spec (COMMAND LABEL DESTRUCTIVE) for COMMAND.
The label and destructive flag are the ones gmacs-actions.el already
gives COMMAND, so re-registering a list does not change how any entry
looks or behaves."
  (let* ((described (and (fboundp 'gmacs-actions-describe-command)
                         (ignore-errors (gmacs-actions-describe-command command))))
         (label (plist-get described :label))
         (destructive (plist-get described :destructive)))
    (list command
          (if (and (stringp label) (not (string-empty-p label)))
              label
            (capitalize (replace-regexp-in-string "-" " " (symbol-name command))))
          (and destructive (not (eq destructive :false)) t))))

(defun gmacs--code-register-curated ()
  "Make sure Save leads the curated \"code\" actions of gmacs-actions.el.
gmacs-actions.el owns the curation tables and ships a \"code\" list of
its own; that list is kept as it is when Save already leads it.  When
it lacks Save, or Save is not first, the same list is re-registered
with Save moved to the front.  When the category has no list at all,
`gmacs--code-curated-actions' is registered.  Does nothing when
gmacs-actions.el is not loaded; a failure is logged, never signalled,
because this runs at load time.  Returns nil."
  (when (fboundp 'gmacs-actions-register-curated)
    (let ((result
           (gmacs-safely "registering the curated code actions"
             (let ((existing (and (fboundp 'gmacs-actions-curated)
                                  (gmacs-actions-curated "code"))))
               (cond
                ((null existing)
                 (gmacs-actions-register-curated "code" gmacs--code-curated-actions))
                ((eq (car existing) (car gmacs--code-save-spec)) nil)
                (t
                 (gmacs-actions-register-curated
                  "code"
                  (cons gmacs--code-save-spec
                        (mapcar #'gmacs--code-spec-for
                                (remq (car gmacs--code-save-spec) existing))))))))))
      (unless (gmacs-result-ok-p result)
        (gmacs-log 'warn "Could not register the curated code actions: %S"
                   (gmacs-result-error result)))))
  nil)

;;;; Registration

(gmacs-register-extractor gmacs--code-extractor-name
                          :probe #'gmacs-code-probe
                          :extract #'gmacs-code-extract
                          :priority gmacs--code-priority
                          :category "code"
                          :label "Source code")

;; Runs now when gmacs-actions is already loaded, otherwise when it is.
(with-eval-after-load 'gmacs-actions
  (gmacs--code-register-curated))

(provide 'gmacs-code)

;;; gmacs-code.el ends here
