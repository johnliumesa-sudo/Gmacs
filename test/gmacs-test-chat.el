;;; gmacs-test-chat.el --- Tests for gmacs-chat: turns, roles and code blocks  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 7, row feat/chat: turn segmentation and role
;; attribution per chat fixture, and code-block detection.  The contract
;; is API.org 10.8, with the priorities of 5.4, the selection order of
;; 5.5, the soft-dependency rule of section 1, the nil trap of 3.3 and the
;; content-loss accounting of 4.8.
;;
;; Three layers:
;;
;; 1. Pure and synthetic tests.  `gmacs-chat-detect-code-blocks' on
;;    strings and `gmacs-chat-segment-turns' on a scratch buffer with a
;;    hand-written BOUNDARY-FN.  Each knows its exact answer, so each pins
;;    roles, authors, times, positions, ids and text conservation.
;;
;; 2. Probe tests.  The feature guard of API.org section 1 is checked by
;;    forcing `featurep' to answer nil (or t) for `agent-shell' and `eat'
;;    with `cl-letf', so the result does not depend on which packages
;;    happen to be installed.  Synthetic `agent-shell-mode' and
;;    `eat-mode' buffers check that, with the package present, the
;;    package probe outranks the procedural cascade, and with it absent,
;;    selection and extraction degrade without signalling or losing text.
;;
;; 3. Fixture tests over agent-shell-convo, eat-claude and comint-shell.
;;    Each fixture test forces the feature of its expected extractor
;;    present, so it does not depend on the optional package being
;;    installed either.
;;    The expected turn sequence of each fixture was read off the fixture
;;    text by a human and is pinned in `gmacs-test-chat--expectations',
;;    together with the sha1 of the fixture text.  A recaptured fixture
;;    fails loudly with "re-pin" rather than being silently compared with
;;    stale expectations.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

;;;; Constants and expectations

(defconst gmacs-test-chat--roles '("user" "assistant" "system" "tool")
  "The only turn roles API.org 4.2 allows.")

(defvar gmacs-extractor-overrides)

(defconst gmacs-test-chat--extractors
  '((gmacs-extractor-agent-shell :priority 110
                                 :probe gmacs-chat-probe-agent-shell
                                 :confidence 0.95
                                 :feature agent-shell)
    (gmacs-extractor-eat :priority 105
                         :probe gmacs-chat-probe-eat
                         :confidence 0.90
                         :feature eat)
    (gmacs-extractor-comint-chat :priority 70
                                 :probe gmacs-chat-probe-comint
                                 :confidence 0.75
                                 :feature nil))
  "The three chat extractors of API.org 5.4 and 10.8.
:feature is the optional package whose `featurep' guard (API.org
section 1) the probe must begin with, or nil.")

(defconst gmacs-test-chat--expectations
  '(("comint-shell"
     ;; Read off the fixture text: six prompt-and-input lines, each
     ;; followed by its output (the last one an ls error), then the bare
     ;; trailing prompt.  Prompt lines are the user; the output after
     ;; each is one assistant turn.  The output's author is the process
     ;; or mode, which the contract does not fix, so any non-empty string
     ;; is accepted; the contract names no author for a shell user.
     :sha1 "fc16ce799ac020625613ea80413a7bfed20b21c1"
     :extractor gmacs-extractor-comint-chat
     :turns (("user" :any) ("assistant" :string)
             ("user" :any) ("assistant" :string)
             ("user" :any) ("assistant" :string)
             ("user" :any) ("assistant" :string)
             ("user" :any) ("assistant" :string)
             ("user" :any) ("assistant" :string)
             ("user" :any))
     :texts ("$ echo hello from the shell"
             "hello from the shell"
             "$ printf '%s\\n' alpha beta gamma"
             "alpha beta gamma"
             "$ ls"
             "notes.txt report.csv todo.md"
             "$ wc -l < notes.txt"
             "3"
             "$ head -n 2 notes.txt"
             "buy milk water the plants"
             "$ ls missing.txt"
             "ls: missing.txt: No such file or directory"
             "$")
     :positions (1 29 50 83 100 105 134 154 163 185 211 228 271)
     :pos-keyed t
     ;; Shell output is not markdown: the seven-space "       3" from wc
     ;; must not become an indented code block.
     :code nil)
    ("agent-shell-convo"
     ;; Read off the fixture text and its agent-shell-ui-state fragments:
     ;; the welcome banner, three bootstrapping fragments, then two
     ;; exchanges and the empty trailing prompt.  Two readings are pinned
     ;; deliberately:
     ;; - "▶ Thought" and "▶ Ran a command" are activity groups (:kind
     ;;   group) whose only member is the next fragment (its :group-id
     ;;   names the group).  A header is not a turn of its own; the group
     ;;   and its member are one turn, with the member's role: the
     ;;   thought is the assistant's, the command a tool's.
     ;; - "<shell-maker-end-of-prompt>" after each prompt is an invisible
     ;;   marker, not a system message, so it adds no turn.
     :sha1 "81001a5e2c0d816b7979d4b354d1f5dc28781cf1"
     :extractor gmacs-extractor-agent-shell
     :turns (("system" :any)
             ("system" :any)
             ("system" :any)
             ("system" :any)
             ("user" :any)
             ("assistant" :string)
             ("assistant" :string)
             ("tool" :string)
             ("assistant" :string)
             ("user" :any)
             ("assistant" :string)
             ("user" :any))
     :contains ((0 "Welcome to agent shell")
                (1 "Starting agent")
                (1 "Creating session...")
                (2 "Agent capabilities")
                (3 "Available /commands")
                (4 "How do I reverse a list in Emacs Lisp?")
                (5 "The user wants to reverse a list.")
                (6 "Use the built-in reverse.")
                (6 "(reverse '(1 2 3))")
                (6 "Let me check that in a batch Emacs.")
                (7 "Reverse a sample list")
                (7 "emacs --batch --eval")
                (8 "Confirmed.")
                (8 "(setq my-list (nreverse my-list))")
                (9 "Does reverse work on vectors too?")
                (10 "reverse accepts any sequence")
                (11 "Claude>"))
     ;; Both answers carry an elisp code panel (fences already stripped
     ;; by agent-shell's renderer, the language kept in its source
     ;; property); the tool call shows a ```console fence.
     :code ((6 "elisp") (7 "console") (8 "elisp")))
    ("eat-claude"
     ;; Read off the fixture text: the shell command that started Claude
     ;; Code, its welcome box and tips, two exchanges with one Bash tool
     ;; call, then the empty composer box and the footer hint below it,
     ;; which are separate lines of interface chrome.  "$ claude" was
     ;; typed at a shell prompt before the session began, so it reads as
     ;; either the user or the system.
     :sha1 "67a76e55697e7a7ed85f8bf23e131950ddbf492b"
     :extractor gmacs-extractor-eat
     :turns ((("user" "system") :any)
             ("system" :any)
             ("user" :any)
             ("assistant" :string)
             ("tool" "Bash")
             ("assistant" :string)
             ("user" :any)
             ("assistant" :string)
             ("system" :any)
             ("system" :any))
     :contains ((0 "$ claude")
                (1 "Welcome to Claude Code!")
                (1 "Tips for getting started:")
                (2 "How do I reverse a list in Emacs Lisp?")
                (3 "Use the built-in reverse.")
                (3 "Let me check that in a batch Emacs.")
                (4 "Bash(emacs --batch")
                (4 "⎿")
                (5 "Confirmed.")
                (5 "(setq my-list (nreverse my-list))")
                (6 "Does reverse work on vectors too?")
                (7 "reverse accepts any sequence")
                (8 "│ >")
                (9 "? for shortcuts"))
     :pos-keyed t
     ;; Claude Code strips the fences and indents its code by two
     ;; spaces, below the four-space rule of API.org 10.8, so nothing in
     ;; this transcript is recognisable as a code block.
     :code nil))
  "Hand-read expectations per chat fixture, as (NAME . PLIST).
PLIST keys:
  :sha1       sha1 of the fixture's unpropertized :text, the pin.
  :extractor  the extractor that must win selection.
  :turns      list of (ROLE AUTHOR), one per turn, in order.  ROLE is a
              string, or a list of the strings a genuinely ambiguous
              turn may have.  AUTHOR is a string (exact), :null (exactly
              :null), :string (any non-empty string) or :any (a string
              or :null).
  :texts      optional; the normalised text of every turn, in order.
              Pins exactly where each boundary falls.
  :positions  optional; every turn's :pos, in order.
  :pos-keyed  non-nil when the source has no turn identifiers, so every
              turn id must be the API.org 4.5 pos key under the chat id.
  :code       list of (TURN-INDEX LANGUAGE), one per code node found in
              the turns, in document order.  LANGUAGE is a string or
              :null.
  :contains   optional list of (TURN-INDEX STRING): STRING must occur in
              that turn's text.

A fixture with no entry here fails loudly: its turns must be read off
the fixture text by a human and pinned, never copied from the output
of the extractor under test.")

;;;; Small helpers

(defun gmacs-test-chat--expectation (name)
  "Return the pinned expectation plist for fixture NAME, or fail.
Fails when nothing is pinned, or when the fixture text no longer matches
the pinned sha1, because the expectations were read off that exact text."
  (let ((entry (cdr (assoc name gmacs-test-chat--expectations)))
        (text (plist-get (gmacs-test-read-fixture name) :text)))
    (unless entry
      (ert-fail (list "No chat expectations pinned for fixture" name)))
    (let ((sha (secure-hash 'sha1 (substring-no-properties text))))
      (unless (equal sha (plist-get entry :sha1))
        (ert-fail (list "Fixture text changed since its expectations were \
pinned; read it and re-pin" name :sha1 sha))))
    entry))

(defun gmacs-test-chat--call-with-text (text fn)
  "Insert TEXT into a fresh scratch buffer and call FN there.
The buffer is in `fundamental-mode' with point at the start, and is
always killed afterwards."
  (let ((buffer (generate-new-buffer " *gmacs-test-chat*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert text)
          (goto-char (point-min))
          (set-buffer-modified-p nil)
          (funcall fn))
      (gmacs-test--kill-buffer-quietly buffer))))

(defmacro gmacs-test-chat--with-text (text &rest body)
  "Run BODY in a scratch buffer holding TEXT; see the function."
  (declare (indent 1) (debug t))
  `(gmacs-test-chat--call-with-text ,text (lambda () ,@body)))

(defun gmacs-test-chat--call-with-features (present absent fn)
  "Call FN with `featurep' forced to t for PRESENT and nil for ABSENT.
Every other feature answers as usual.  This simulates a machine with or
without the optional packages of API.org section 1."
  (let ((original (symbol-function 'featurep)))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (cond ((memq feature absent) nil)
                       ((memq feature present) t)
                       (t (funcall original feature subfeature))))))
      (funcall fn))))

(defmacro gmacs-test-chat--without-features (features &rest body)
  "Run BODY with `featurep' answering nil for every one of FEATURES."
  (declare (indent 1) (debug t))
  `(gmacs-test-chat--call-with-features nil ,features (lambda () ,@body)))

(defmacro gmacs-test-chat--with-features (features &rest body)
  "Run BODY with `featurep' answering t for every one of FEATURES."
  (declare (indent 1) (debug t))
  `(gmacs-test-chat--call-with-features ,features nil (lambda () ,@body)))

(defun gmacs-test-chat--role-matches-p (spec role)
  "Return non-nil when ROLE satisfies SPEC, a string or a list of them."
  (if (listp spec) (member role spec) (equal spec role)))

(defun gmacs-test-chat--check-pinned-turns (pinned turns)
  "Assert TURNS has exactly the roles and authors of PINNED, in order.
PINNED is the :turns list of `gmacs-test-chat--expectations'.  On a
mismatch the failure shows the pinned role specs next to the actual
roles, a matching role being shown as its spec."
  (should (equal (mapcar #'car pinned)
                 (mapcar (lambda (pair)
                           (if (gmacs-test-chat--role-matches-p
                                (car pair) (plist-get (cdr pair) :role))
                               (car pair)
                             (plist-get (cdr pair) :role)))
                         (cl-mapcar #'cons
                                    (append (mapcar #'car pinned)
                                            (make-list (length turns) nil))
                                    (append turns nil)))))
  (cl-loop for spec in (mapcar #'cadr pinned)
           for turn across turns
           for index from 0
           do (ert-info ((format "turn %d author %S" index spec))
                (should (gmacs-test-chat--author-matches-p
                         spec (plist-get turn :author))))))

(defun gmacs-test-chat--author-matches-p (spec author)
  "Return non-nil when AUTHOR satisfies the expectation SPEC.
SPEC is a string, :null, :string or :any; see
`gmacs-test-chat--expectations'."
  (pcase spec
    (:null (eq author :null))
    (:string (and (stringp author) (not (string-empty-p author))))
    (:any (or (eq author :null) (stringp author)))
    (_ (equal spec author))))

(defun gmacs-test-chat--call-with-fixture-features (fixture fn)
  "Call FN with the feature of FIXTURE's pinned extractor forced present.
The fixture tests then do not depend on which optional packages happen
to be installed on this machine (API.org section 1)."
  (let* ((expect (gmacs-test-chat--expectation fixture))
         (feature (plist-get (gmacs-test-chat--extractor-entry
                              (plist-get expect :extractor))
                             :feature)))
    (gmacs-test-chat--call-with-features (and feature (list feature)) nil fn)))

(defun gmacs-test-chat--extractor-entry (name)
  "Return the `gmacs-test-chat--extractors' entry for extractor NAME."
  (cdr (assq name gmacs-test-chat--extractors)))

(defun gmacs-test-chat--type (node)
  "Return NODE's type through the package accessor."
  (gmacs-test-call 'gmacs-node-type node))

(defun gmacs-test-chat--id (node)
  "Return NODE's id through the package accessor."
  (gmacs-test-call 'gmacs-node-id node))

(defun gmacs-test-chat--pos (node)
  "Return NODE's pos through the package accessor."
  (gmacs-test-call 'gmacs-node-pos node))

(defun gmacs-test-chat--text (node)
  "Return `gmacs-node-text' of NODE."
  (gmacs-test-call 'gmacs-node-text node))

(defun gmacs-test-chat--norm (string)
  "Return STRING put through `gmacs-text-normalize'."
  (gmacs-test-text-normalize string))

(defun gmacs-test-chat--nodes-of-type (root type)
  "Return every node of TYPE under ROOT, ROOT included, in document order."
  (let ((found nil))
    (gmacs-test-call 'gmacs-node-walk root
                     (lambda (node _depth)
                       (when (equal (plist-get node :type) type)
                         (push node found))))
    (nreverse found)))

(defun gmacs-test-chat--turn-texts (turns)
  "Return the text of every turn in TURNS, as a list of strings."
  (mapcar #'gmacs-test-chat--text (append turns nil)))

(defun gmacs-test-chat--joined-text (nodes)
  "Return the normalised text of NODES joined as siblings are."
  (gmacs-test-chat--norm
   (mapconcat #'gmacs-test-chat--text (append nodes nil) "\n")))

(defun gmacs-test-chat--code-index (turns)
  "Return (TURN-INDEX LANGUAGE) for every code node inside TURNS."
  (let ((out nil)
        (index 0))
    (seq-doseq (turn turns)
      (dolist (code (gmacs-test-chat--nodes-of-type turn "code"))
        (push (list index (plist-get code :language)) out))
      (setq index (1+ index)))
    (nreverse out)))

(defun gmacs-test-chat--region-text (start end opaque)
  "Return the current buffer's START..END text minus OPAQUE ranges.
OPAQUE is a sequence of (:start N :end N); each removed range becomes a
newline, as in the I2 invariant."
  (let ((pos start)
        (pieces nil))
    (dolist (range (sort (append opaque nil)
                         (lambda (a b)
                           (< (plist-get a :start) (plist-get b :start)))))
      (let ((s (max pos (plist-get range :start)))
            (e (min end (plist-get range :end))))
        (when (< s e)
          (push (buffer-substring-no-properties pos s) pieces)
          (setq pos e))))
    (push (buffer-substring-no-properties pos end) pieces)
    (mapconcat #'identity (nreverse pieces) "\n")))

;;;; Code-block detection on strings

(defun gmacs-test-chat--check-blocks (nodes text start parent-id)
  "Assert the API.org 10.8 contract of detect-code-blocks output NODES.
NODES came from TEXT at START under PARENT-ID.  Checks: a vector of only
paragraph and code nodes; no text lost; ids by the 4.5 recipe; every
node and span positioned at START plus its offset into TEXT."
  (should (vectorp nodes))
  (should (equal (gmacs-test-chat--joined-text nodes)
                 (gmacs-test-chat--norm text)))
  (seq-doseq (node nodes)
    (let ((pos (gmacs-test-chat--pos node))
          (id (gmacs-test-chat--id node)))
      (should (member (gmacs-test-chat--type node) '("paragraph" "code")))
      (should (integerp pos))
      (should (<= start pos (+ start (length text))))
      (should (equal id (gmacs-test-call 'gmacs-make-id parent-id
                                         (gmacs-test-call 'gmacs-pos-key pos))))
      (seq-doseq (span (gmacs-test-call 'gmacs-node-children node))
        (let* ((span-text (plist-get span :text))
               (offset (- (gmacs-test-chat--pos span) start)))
          (should (equal "span" (gmacs-test-chat--type span)))
          (should (equal (gmacs-test-chat--id span)
                         (gmacs-test-call 'gmacs-make-id id
                                          (format "s%d" (+ start offset)))))
          (should (<= 0 offset))
          (should (<= (+ offset (length span-text)) (length text)))
          (should (equal span-text
                         (substring text offset
                                    (+ offset (length span-text))))))))))

(defun gmacs-test-chat--blocks (text start parent-id)
  "Run `gmacs-chat-detect-code-blocks', check its contract, return a list."
  (let ((nodes (gmacs-test-call 'gmacs-chat-detect-code-blocks
                                text start parent-id)))
    (gmacs-test-chat--check-blocks nodes text start parent-id)
    (append nodes nil)))

(defun gmacs-test-chat--codes (nodes)
  "Return the code nodes among NODES."
  (seq-filter (lambda (n) (equal "code" (gmacs-test-chat--type n))) nodes))

(ert-deftest gmacs-test-chat-code-blocks-fenced-with-language ()
  "A triple-backtick fence with a tag becomes one code node with that language.
The prose before and after stays out of the code node and is not lost."
  (let* ((text "Here is the fix:\n```python\nprint(1)\nx = 2\n```\nRun it.\n")
         (nodes (gmacs-test-chat--blocks text 100 "r/chat/p40"))
         (codes (gmacs-test-chat--codes nodes)))
    (should (= 1 (length codes)))
    (let* ((code (car codes))
           (code-text (gmacs-test-chat--text code)))
      (should (equal "python" (plist-get code :language)))
      (should (string-search "print(1)" code-text))
      (should (string-search "x = 2" code-text))
      (should-not (string-search "Here is the fix" code-text))
      (should-not (string-search "Run it" code-text))
      ;; The block starts at the fence or at its first line, never earlier
      ;; than the fence and never later than the code.
      (should (<= (+ 100 (string-search "```" text))
                  (gmacs-test-chat--pos code)
                  (+ 100 (string-search "print" text)))))
    (should (seq-some (lambda (n)
                        (and (equal "paragraph" (gmacs-test-chat--type n))
                             (string-search "Here is the fix"
                                            (gmacs-test-chat--text n))))
                      nodes))
    (should (equal 100 (gmacs-test-chat--pos (car nodes))))))

(ert-deftest gmacs-test-chat-code-blocks-untagged-fence-has-null-language ()
  "A fence without a tag yields a code node whose language is :null.
Not nil, which would serialise as {} (API.org 3.3), and not \"\"."
  (let* ((text "Output:\n```\nhello world\n```\n")
         (codes (gmacs-test-chat--codes
                 (gmacs-test-chat--blocks text 1 "r/chat/p1"))))
    (should (= 1 (length codes)))
    (should (eq :null (plist-get (car codes) :language)))
    (should (string-search "hello world"
                           (gmacs-test-chat--text (car codes))))))

(ert-deftest gmacs-test-chat-code-blocks-indented-four-spaces ()
  "A block indented by four or more spaces is detected as code."
  (let* ((text "Try this:\n\n    x = 1\n    y = 2\n\nThat is all.\n")
         (codes (gmacs-test-chat--codes
                 (gmacs-test-chat--blocks text 7 "r/chat/p7"))))
    (should (= 1 (length codes)))
    (let ((code-text (gmacs-test-chat--text (car codes))))
      (should (string-search "x = 1" code-text))
      (should (string-search "y = 2" code-text))
      (should-not (string-search "Try this" code-text))
      (should-not (string-search "That is all" code-text)))))

(ert-deftest gmacs-test-chat-code-blocks-three-spaces-are-prose ()
  "Indentation of fewer than four spaces is not code; prose has no code node."
  (let ((nodes (gmacs-test-chat--blocks
                "A plain answer.\n   indented by three\nNo code here.\n"
                1 "r/chat/p1")))
    (should nodes)
    (should-not (gmacs-test-chat--codes nodes))))

(ert-deftest gmacs-test-chat-code-blocks-several-fences-in-order ()
  "Two fenced blocks become two code nodes, in order, each with its language."
  (let* ((text (concat "First:\n```elisp\n(message \"a\")\n```\n"
                       "Then:\n```sh\nls -la\n```\nDone.\n"))
         (codes (gmacs-test-chat--codes
                 (gmacs-test-chat--blocks text 500 "r/chat/p500"))))
    (should (equal '("elisp" "sh")
                   (mapcar (lambda (c) (plist-get c :language)) codes)))
    (should (string-search "(message \"a\")"
                           (gmacs-test-chat--text (nth 0 codes))))
    (should-not (string-search "ls -la" (gmacs-test-chat--text (nth 0 codes))))
    (should (string-search "ls -la" (gmacs-test-chat--text (nth 1 codes))))
    (should (< (gmacs-test-chat--pos (nth 0 codes))
               (gmacs-test-chat--pos (nth 1 codes))))))

(ert-deftest gmacs-test-chat-code-blocks-unterminated-fence-keeps-text ()
  "A fence that never closes, as in a still-streaming answer, loses nothing."
  (gmacs-test-chat--blocks "Streaming:\n```python\nfor i in range(3):\n"
                           1 "r/chat/p1"))

;;;; Turn segmentation on a scratch buffer

(defconst gmacs-test-chat--script
  (concat "USER> hello there\n"
          "BOT> Here you go:\n"
          "```elisp\n"
          "(message \"hi\")\n"
          "```\n"
          "All done.\n"
          "TOOL> ran ls\n"
          "USER> thanks\n")
  "A transcript for `gmacs-chat-segment-turns' with four marked turns.")

(defun gmacs-test-chat--script-boundary (pos)
  "BOUNDARY-FN for `gmacs-test-chat--script': a turn starts at a marker line.
Returns (:role R :author A :time T) at POS when a marker begins there."
  (save-excursion
    (goto-char pos)
    (when (bolp)
      (cond ((looking-at-p "USER> ")
             (list :role "user" :author "alice" :time 1764800000))
            ((looking-at-p "BOT> ")
             (list :role "assistant" :author "bot" :time :null))
            ((looking-at-p "TOOL> ")
             (list :role "tool" :author :null :time :null))))))

(defun gmacs-test-chat--line-start (needle)
  "Return the position of the line holding NEEDLE in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward needle)
    (line-beginning-position)))

(defun gmacs-test-chat--segment (start end)
  "Segment the current buffer from START to END under parent \"r/chat\"."
  (gmacs-test-call 'gmacs-chat-segment-turns
                   (current-buffer)
                   (list :start start :end end :bufferEnd (point-max))
                   #'gmacs-test-chat--script-boundary
                   "r/chat"))

(ert-deftest gmacs-test-chat-segment-turns-roles-authors-times ()
  "Each boundary starts one turn carrying the role, author and time it reported.
Turn ids follow API.org 4.5 (no source id, so the pos key) and turn
positions are the boundary positions."
  (gmacs-test-chat--with-text gmacs-test-chat--script
    (let* ((turns (gmacs-test-chat--segment (point-min) (point-max)))
           (starts (mapcar #'gmacs-test-chat--line-start
                           '("USER> hello" "BOT> " "TOOL> " "USER> thanks"))))
      (should (vectorp turns))
      (should (equal '("user" "assistant" "tool" "user")
                     (mapcar (lambda (turn) (plist-get turn :role)) turns)))
      (should (equal '("alice" "bot" :null "alice")
                     (mapcar (lambda (turn) (plist-get turn :author)) turns)))
      (should (equal '(1764800000 :null :null 1764800000)
                     (mapcar (lambda (turn) (plist-get turn :time)) turns)))
      (should (equal starts (mapcar #'gmacs-test-chat--pos turns)))
      (should (equal (mapcar (lambda (pos)
                               (gmacs-test-call 'gmacs-make-id "r/chat"
                                                (gmacs-test-call
                                                 'gmacs-pos-key pos)))
                             starts)
                     (mapcar #'gmacs-test-chat--id turns)))
      (seq-doseq (turn turns)
        (should (vectorp (plist-get turn :children)))
        (should (< 0 (length (plist-get turn :children))))))))

(ert-deftest gmacs-test-chat-segment-turns-splits-text-at-boundaries ()
  "Each turn holds exactly the text from its boundary to the next one.
Concatenated, the turns reproduce the region (API.org 4.8)."
  (gmacs-test-chat--with-text gmacs-test-chat--script
    (let* ((turns (gmacs-test-chat--segment (point-min) (point-max)))
           (texts (gmacs-test-chat--turn-texts turns)))
      (should (= 4 (length texts)))
      (should (string-search "hello there" (nth 0 texts)))
      (should-not (string-search "Here you go" (nth 0 texts)))
      (should (string-search "Here you go" (nth 1 texts)))
      (should (string-search "All done." (nth 1 texts)))
      (should-not (string-search "ran ls" (nth 1 texts)))
      (should (string-search "ran ls" (nth 2 texts)))
      (should (string-search "thanks" (nth 3 texts)))
      (should (equal (gmacs-test-chat--joined-text turns)
                     (gmacs-test-chat--norm (buffer-string)))))))

(ert-deftest gmacs-test-chat-segment-turns-detects-code-in-assistant-turn ()
  "A fenced block inside an assistant turn is a code node with its language.
API.org 10.8: the three extractors differ only in BOUNDARY-FN, so code
detection belongs to the shared engine."
  (gmacs-test-chat--with-text gmacs-test-chat--script
    (let ((turns (gmacs-test-chat--segment (point-min) (point-max))))
      (should (equal '((1 "elisp")) (gmacs-test-chat--code-index turns)))
      (let ((code (car (gmacs-test-chat--nodes-of-type (aref turns 1) "code"))))
        (should (string-search "(message \"hi\")"
                               (gmacs-test-chat--text code)))
        (should-not (string-search "All done" (gmacs-test-chat--text code)))
        (should (<= (gmacs-test-chat--line-start "```elisp")
                    (gmacs-test-chat--pos code)
                    (gmacs-test-chat--line-start "(message")))))))

(ert-deftest gmacs-test-chat-segment-turns-respects-region ()
  "Only turns inside REGION are produced, and no text from outside it leaks in."
  (gmacs-test-chat--with-text gmacs-test-chat--script
    (let* ((start (gmacs-test-chat--line-start "BOT> "))
           (end (gmacs-test-chat--line-start "USER> thanks"))
           (turns (gmacs-test-chat--segment start end)))
      (should (equal '("assistant" "tool")
                     (mapcar (lambda (turn) (plist-get turn :role)) turns)))
      (should (equal (gmacs-test-chat--joined-text turns)
                     (gmacs-test-chat--norm
                      (buffer-substring-no-properties start end))))
      (should-not (seq-some (lambda (s) (or (string-search "hello there" s)
                                             (string-search "thanks" s)))
                            (gmacs-test-chat--turn-texts turns))))))

(ert-deftest gmacs-test-chat-segment-turns-keeps-text-before-first-boundary ()
  "A banner before the first boundary is kept, never dropped (invariant I2)."
  (gmacs-test-chat--with-text (concat "Welcome to the banner\n"
                                      "USER> hi\nBOT> hello\n")
    (let* ((turns (gmacs-test-chat--segment (point-min) (point-max)))
           (user (gmacs-test-chat--line-start "USER> "))
           (bot (gmacs-test-chat--line-start "BOT> ")))
      (should (equal (gmacs-test-chat--joined-text turns)
                     (gmacs-test-chat--norm (buffer-string))))
      (seq-doseq (turn turns)
        (should (member (plist-get turn :role) gmacs-test-chat--roles)))
      (should (equal '("user" "assistant")
                     (delq nil
                           (mapcar (lambda (turn)
                                     (and (memq (gmacs-test-chat--pos turn)
                                                (list user bot))
                                          (plist-get turn :role)))
                                   turns)))))))

(ert-deftest gmacs-test-chat-role-at-unmarked-text-is-nil ()
  "Plain text with no chat markup has no role."
  (gmacs-test-chat--with-text "just some words\nand more words\n"
    (should-not (gmacs-test-call 'gmacs-chat-role-at 3))
    (should-not (gmacs-test-call 'gmacs-chat-role-at
                                 (gmacs-test-chat--line-start "and more")))))

;;;; Registration and probes

(ert-deftest gmacs-test-chat-extractors-registered-with-contract-priorities ()
  "The three chat extractors carry the API.org 5.4 priorities and category."
  (apply #'gmacs-test-require-api 'gmacs-extractor-get
         (mapcar (lambda (entry) (plist-get (cdr entry) :probe))
                 gmacs-test-chat--extractors))
  (dolist (entry gmacs-test-chat--extractors)
    (ert-info ((symbol-name (car entry)))
      (let ((registration (gmacs-test-call 'gmacs-extractor-get (car entry))))
        (should registration)
        (should (equal (plist-get (cdr entry) :priority)
                       (plist-get registration :priority)))
        (should (equal "chat" (plist-get registration :category)))
        (should (stringp (plist-get registration :label)))
        (should (functionp (plist-get registration :probe)))
        (should (functionp (plist-get registration :extract)))))))

(ert-deftest gmacs-test-chat-probes-decline-plain-buffer ()
  "No chat probe claims a fundamental-mode buffer, and none signals."
  (gmacs-test-chat--with-text "USER> looks like chat\nBOT> but is not\n"
    (dolist (entry gmacs-test-chat--extractors)
      (ert-info ((symbol-name (car entry)))
        (should-not (gmacs-test-call (plist-get (cdr entry) :probe)
                                     (current-buffer)))))))

(ert-deftest gmacs-test-chat-probe-agent-shell-is-feature-guarded ()
  "The agent-shell probe claims 0.95 only when the feature is present.
API.org section 1: the probe begins with a `featurep' guard, so a buffer
claiming `agent-shell-mode' on a machine without agent-shell is declined
without signalling."
  (gmacs-test-chat--with-text "Claude Agent> hello\n"
    (setq major-mode 'agent-shell-mode)
    (gmacs-test-chat--with-features '(agent-shell)
      (should (equal 0.95 (gmacs-test-call 'gmacs-chat-probe-agent-shell
                                           (current-buffer)))))
    (gmacs-test-chat--without-features '(agent-shell)
      (should-not (gmacs-test-call 'gmacs-chat-probe-agent-shell
                                   (current-buffer))))))

(ert-deftest gmacs-test-chat-probe-eat-is-feature-guarded ()
  "The eat probe claims 0.90 only when the feature is present.
An `eat-mode' buffer on a machine without eat is declined without
signalling (API.org section 1)."
  (gmacs-test-chat--with-text "> hello\n"
    (setq major-mode 'eat-mode)
    (gmacs-test-chat--with-features '(eat)
      (should (equal 0.90 (gmacs-test-call 'gmacs-chat-probe-eat
                                           (current-buffer)))))
    (gmacs-test-chat--without-features '(eat)
      (should-not (gmacs-test-call 'gmacs-chat-probe-eat
                                   (current-buffer))))))

(defconst gmacs-test-chat--synthetic-transcript
  (concat "> please write hello world\n"
          "⏺ Here it is:\n"
          "```python\n"
          "print(\"hello world\")\n"
          "```\n")
  "Chat-looking text for the synthetic selection tests.")

(defun gmacs-test-chat--call-with-mode (mode fn)
  "Call FN in a scratch buffer whose `major-mode' is MODE.
The buffer holds `gmacs-test-chat--synthetic-transcript'.  The mode
function is never run, so the test does not need the package that
defines it; `gmacs-extractor-overrides' is bound to nil so the user's
customisation cannot decide selection (API.org 5.5 step 2)."
  (let ((gmacs-extractor-overrides nil))
    (gmacs-test-chat--call-with-text
     gmacs-test-chat--synthetic-transcript
     (lambda ()
       (setq major-mode mode)
       (funcall fn)))))

(defun gmacs-test-chat--selected-name ()
  "Return the name of the extractor selected for the current buffer."
  (plist-get (gmacs-test-call 'gmacs-select-extractor (current-buffer))
             :name))

(ert-deftest gmacs-test-chat-package-probes-outrank-procedural ()
  "agent-shell and eat buffers are won by their chat extractors.
API.org 5.4-5.5: with the package present, the probe registry's highest
priority claimant wins, so neither the procedural cascade (priority 0)
nor the comint chat extractor (70) takes the buffer."
  (gmacs-test-require-api 'gmacs-select-extractor 'gmacs-extractor-get)
  (should (gmacs-test-call 'gmacs-extractor-get 'gmacs-extractor-procedural))
  (dolist (case '((agent-shell-mode agent-shell gmacs-extractor-agent-shell)
                  (eat-mode eat gmacs-extractor-eat)))
    (ert-info ((symbol-name (car case)))
      (gmacs-test-chat--call-with-mode
       (nth 0 case)
       (lambda ()
         (gmacs-test-chat--with-features (list (nth 1 case))
           (should (eq (nth 2 case) (gmacs-test-chat--selected-name)))))))))

(ert-deftest gmacs-test-chat-soft-dependency-without-packages ()
  "With agent-shell and eat missing, their buffers degrade, never signal.
API.org section 1: the probes do not claim, selection falls to another
registered extractor, and extraction yields a real model, not the error
fallback, that still accounts for all the text (I2)."
  (gmacs-test-require-api 'gmacs-select-extractor 'gmacs-extractor-get
                          'gmacs-extract)
  (dolist (mode '(agent-shell-mode eat-mode))
    (ert-info ((symbol-name mode))
      (gmacs-test-chat--call-with-mode
       mode
       (lambda ()
         (gmacs-test-chat--without-features '(agent-shell eat)
           (should-not (gmacs-test-call 'gmacs-chat-probe-agent-shell
                                        (current-buffer)))
           (should-not (gmacs-test-call 'gmacs-chat-probe-eat
                                        (current-buffer)))
           (let ((name (gmacs-test-chat--selected-name)))
             (should (gmacs-test-call 'gmacs-extractor-get name))
             (should-not (memq name '(gmacs-extractor-agent-shell
                                      gmacs-extractor-eat))))
           (let* ((model (gmacs-test-extract (current-buffer)))
                  (extractor (gmacs-test-call 'gmacs-model-extractor model)))
             (should (gmacs-test-call 'gmacs-extractor-get (intern extractor)))
             (should-not (gmacs-test-chat--content-loss model)))))))))

;;;; Fixture checks

(defun gmacs-test-chat--call-with-chat-fixture (fixture fn)
  "Call FN with FIXTURE loaded and its extractor's feature forced present.
Fails first when FIXTURE has no pinned expectations.  The user's
`gmacs-extractor-overrides' is bound to nil so it cannot decide
selection."
  (gmacs-test-chat--expectation fixture)
  (let ((gmacs-extractor-overrides nil))
    (gmacs-test-with-fixture fixture
      (gmacs-test-chat--call-with-fixture-features fixture fn))))

(defmacro gmacs-test-chat--with-chat-fixture (fixture &rest body)
  "Run BODY in FIXTURE; see `gmacs-test-chat--call-with-chat-fixture'."
  (declare (indent 1) (debug t))
  `(gmacs-test-chat--call-with-chat-fixture ,fixture (lambda () ,@body)))

(defun gmacs-test-chat--check-selection (fixture)
  "Assert FIXTURE is won by its chat extractor, not the procedural cascade.
The procedural extractor must be registered, so that winning over it
means something (API.org 5.5 step 4)."
  (let* ((expect (gmacs-test-chat--expectation fixture))
         (name (plist-get expect :extractor))
         (entry (gmacs-test-chat--extractor-entry name)))
    (should (gmacs-test-call 'gmacs-extractor-get 'gmacs-extractor-procedural))
    (gmacs-test-chat--with-chat-fixture fixture
      (should (equal (plist-get entry :confidence)
                     (gmacs-test-call (plist-get entry :probe)
                                      (current-buffer))))
      (should (eq name (gmacs-test-chat--selected-name)))
      (let ((model (gmacs-test-extract (current-buffer))))
        (should (equal (symbol-name name)
                       (gmacs-test-call 'gmacs-model-extractor model)))
        (should (equal "chat" (gmacs-test-model-category model)))
        (should (= (plist-get entry :confidence)
                   (gmacs-test-model-confidence model)))
        (should (= 1 (length (gmacs-test-chat--nodes-of-type
                              (gmacs-test-call 'gmacs-model-view model)
                              "chat"))))))))

(defun gmacs-test-chat--check-turns (fixture)
  "Assert FIXTURE's exact turn count, roles, authors and boundaries."
  (let ((expect (gmacs-test-chat--expectation fixture)))
    (gmacs-test-chat--with-chat-fixture fixture
      (let* ((model (gmacs-test-extract (current-buffer)))
             (turns (gmacs-test-call 'gmacs-chat-turns model))
             (texts (gmacs-test-chat--turn-texts turns))
             (chats (gmacs-test-chat--nodes-of-type
                     (gmacs-test-call 'gmacs-model-view model) "chat"))
             (pinned (plist-get expect :turns)))
        (should (vectorp turns))
        (should (= 1 (length chats)))
        (should (equal turns (plist-get (car chats) :turns)))
        (gmacs-test-chat--check-pinned-turns pinned turns)
        (when (plist-get expect :texts)
          (should (equal (plist-get expect :texts)
                         (mapcar #'gmacs-test-chat--norm texts))))
        (when (plist-get expect :positions)
          (should (equal (plist-get expect :positions)
                         (mapcar #'gmacs-test-chat--pos turns))))
        (when (plist-get expect :pos-keyed)
          (let ((chat-id (gmacs-test-chat--id (car chats))))
            (seq-doseq (turn turns)
              (should (equal (gmacs-test-call
                              'gmacs-make-id chat-id
                              (gmacs-test-call 'gmacs-pos-key
                                               (gmacs-test-chat--pos turn)))
                             (gmacs-test-chat--id turn))))))
        (dolist (probe (plist-get expect :contains))
          (ert-info ((format "turn %d contains %S" (car probe) (cadr probe)))
            (should (string-search (cadr probe) (nth (car probe) texts)))))
        (seq-doseq (turn turns)
          (should (stringp (gmacs-test-chat--id turn)))
          (should (integerp (gmacs-test-chat--pos turn)))
          (should (member (plist-get turn :role) gmacs-test-chat--roles)))
        (should (apply #'< (mapcar #'gmacs-test-chat--pos turns)))))))

(defun gmacs-test-chat--check-role-at (fixture)
  "Assert `gmacs-chat-role-at' agrees with every turn of FIXTURE.
The role at a turn's first position is the role of that turn."
  (gmacs-test-chat--expectation fixture)
  (gmacs-test-chat--with-chat-fixture fixture
    (let ((turns (gmacs-test-call 'gmacs-chat-turns
                                  (gmacs-test-extract (current-buffer)))))
      (should (< 0 (length turns)))
      (seq-doseq (turn turns)
        (let ((pos (gmacs-test-chat--pos turn)))
          (ert-info ((format "turn at %d" pos))
            (should (equal (plist-get turn :role)
                           (gmacs-test-call 'gmacs-chat-role-at pos)))))))))

(defun gmacs-test-chat--check-code (fixture)
  "Assert the code nodes inside FIXTURE's turns, by turn and language."
  (let ((expect (gmacs-test-chat--expectation fixture)))
    (gmacs-test-chat--with-chat-fixture fixture
      (let ((turns (gmacs-test-call 'gmacs-chat-turns
                                    (gmacs-test-extract (current-buffer)))))
        (should (< 0 (length turns)))
        (should (equal (plist-get expect :code)
                       (gmacs-test-chat--code-index turns)))))))

(defun gmacs-test-chat--content-loss (model)
  "Return nil when MODEL accounts for its region's text, else a description."
  (let* ((region (gmacs-test-model-region model))
         (start (plist-get region :start))
         (end (plist-get region :end))
         (model-text (gmacs-test-chat--norm (gmacs-test-model-text model)))
         (buffer-text (gmacs-test-chat--norm
                       (gmacs-test-chat--region-text
                        start end (gmacs-test-model-opaque-ranges model)))))
    (unless (equal model-text buffer-text)
      (let ((i (compare-strings model-text nil nil buffer-text nil nil)))
        (setq i (if (eq i t) 0 (1- (abs i))))
        (list :extractor (gmacs-test-call 'gmacs-model-extractor model)
              :index i
              :model (substring model-text (max 0 (- i 30))
                                (min (length model-text) (+ i 40)))
              :buffer (substring buffer-text (max 0 (- i 30))
                                 (min (length buffer-text) (+ i 40))))))))

(defun gmacs-test-chat--check-i2 (fixture)
  "Assert invariant I2 for FIXTURE under its chat extractor."
  (let ((expect (gmacs-test-chat--expectation fixture)))
    (gmacs-test-chat--with-chat-fixture fixture
      (let ((model (gmacs-test-extract (current-buffer))))
        (should (equal (symbol-name (plist-get expect :extractor))
                       (gmacs-test-call 'gmacs-model-extractor model)))
        (should-not (gmacs-test-chat--content-loss model))))))

(defun gmacs-test-chat--check-json (fixture)
  "Assert FIXTURE's chat model survives the wire with valid turn fields.
Decodes `gmacs-model-to-json' and checks every turn against API.org 4.2
and the nil trap of 3.3: an elisp nil author or time would come back as
an empty object, not :null.  Every turn's id, pos, role, author and
time must come back exactly as the in-memory turn had it."
  (progn
    (gmacs-test-chat--expectation fixture)
    (gmacs-test-chat--with-chat-fixture fixture
      (let* ((model (gmacs-test-extract (current-buffer)))
             (memory (gmacs-test-call 'gmacs-chat-turns model))
             (wire (gmacs-test-json-decode
                    (gmacs-test-call 'gmacs-model-to-json model)))
             (chats (gmacs-test-chat--nodes-of-type (plist-get wire :view)
                                                    "chat")))
        (should (= 1 (length chats)))
        (should (< 0 (length memory)))
        (let ((turns (plist-get (car chats) :turns)))
          (should (vectorp turns))
          (should (= (length memory) (length turns)))
          (dolist (key '(:id :pos :role :author :time))
            (ert-info ((symbol-name key))
              (should (equal (mapcar (lambda (turn) (plist-get turn key)) memory)
                             (mapcar (lambda (turn) (plist-get turn key))
                                     turns)))))
          (seq-doseq (turn turns)
            (should (stringp (plist-get turn :id)))
            (should (integerp (plist-get turn :pos)))
            (should (member (plist-get turn :role) gmacs-test-chat--roles))
            (should (or (stringp (plist-get turn :author))
                        (eq :null (plist-get turn :author))))
            (should (or (integerp (plist-get turn :time))
                        (eq :null (plist-get turn :time))))
            (should (vectorp (plist-get turn :children)))))))))

(defun gmacs-test-chat--check-soft-dependency (fixture absent)
  "Assert FIXTURE degrades cleanly with features ABSENT forced missing.
No chat probe for an absent package claims, nothing signals, the model
comes from a registered extractor rather than the error fallback, and
I2 still holds."
  (gmacs-test-chat--expectation fixture)
  (let ((gmacs-extractor-overrides nil))
    (gmacs-test-with-fixture fixture
      (gmacs-test-chat--without-features absent
        (when (memq 'agent-shell absent)
          (should-not (gmacs-test-call 'gmacs-chat-probe-agent-shell
                                       (current-buffer))))
        (when (memq 'eat absent)
          (should-not (gmacs-test-call 'gmacs-chat-probe-eat
                                       (current-buffer))))
        (let* ((model (gmacs-test-extract (current-buffer)))
               (extractor (gmacs-test-call 'gmacs-model-extractor model)))
          (should (gmacs-test-call 'gmacs-extractor-get (intern extractor)))
          (when (memq 'agent-shell absent)
            (should-not (equal "gmacs-extractor-agent-shell" extractor)))
          (when (memq 'eat absent)
            (should-not (equal "gmacs-extractor-eat" extractor)))
          (should-not (gmacs-test-chat--content-loss model)))))))

;;;; agent-shell-convo

(ert-deftest gmacs-test-chat-agent-shell-convo-selects-agent-shell ()
  "agent-shell-convo is won by the agent-shell extractor at 0.95."
  (gmacs-test-chat--check-selection "agent-shell-convo"))

(ert-deftest gmacs-test-chat-agent-shell-convo-turns ()
  "agent-shell-convo segments into the pinned roles and authors."
  (gmacs-test-chat--check-turns "agent-shell-convo"))

(ert-deftest gmacs-test-chat-agent-shell-convo-code-blocks ()
  "Code in agent-shell-convo's assistant turns is detected with its language."
  (gmacs-test-chat--check-code "agent-shell-convo"))

(ert-deftest gmacs-test-chat-agent-shell-convo-no-content-loss ()
  "Invariant I2 holds for agent-shell-convo."
  (gmacs-test-chat--check-i2 "agent-shell-convo"))

(ert-deftest gmacs-test-chat-agent-shell-convo-wire-shape ()
  "agent-shell-convo's turns serialise with valid roles, authors and times."
  (gmacs-test-chat--check-json "agent-shell-convo"))

(ert-deftest gmacs-test-chat-agent-shell-convo-without-agent-shell ()
  "With agent-shell and eat absent, agent-shell-convo degrades without loss."
  (gmacs-test-chat--check-soft-dependency "agent-shell-convo"
                                          '(agent-shell eat)))

;;;; eat-claude

(ert-deftest gmacs-test-chat-eat-claude-selects-eat ()
  "eat-claude is won by the eat extractor at 0.90."
  (gmacs-test-chat--check-selection "eat-claude"))

(ert-deftest gmacs-test-chat-eat-claude-turns ()
  "eat-claude segments into the pinned roles and authors."
  (gmacs-test-chat--check-turns "eat-claude"))

(ert-deftest gmacs-test-chat-eat-claude-code-blocks ()
  "Code in eat-claude's assistant turns is detected with its language."
  (gmacs-test-chat--check-code "eat-claude"))

(ert-deftest gmacs-test-chat-eat-claude-no-content-loss ()
  "Invariant I2 holds for eat-claude."
  (gmacs-test-chat--check-i2 "eat-claude"))

(ert-deftest gmacs-test-chat-eat-claude-wire-shape ()
  "eat-claude's turns serialise with valid roles, authors and times."
  (gmacs-test-chat--check-json "eat-claude"))

(ert-deftest gmacs-test-chat-eat-claude-without-eat ()
  "With eat and agent-shell absent, eat-claude degrades without loss."
  (gmacs-test-chat--check-soft-dependency "eat-claude" '(eat agent-shell)))

;;;; comint-shell

(ert-deftest gmacs-test-chat-comint-shell-selects-comint-chat ()
  "comint-shell is won by the comint chat extractor at 0.75, not procedural."
  (gmacs-test-chat--check-selection "comint-shell"))

(ert-deftest gmacs-test-chat-comint-shell-turns ()
  "comint-shell segments into the pinned roles, authors, texts and ids."
  (gmacs-test-chat--check-turns "comint-shell"))

(ert-deftest gmacs-test-chat-comint-shell-role-at-agrees-with-turns ()
  "`gmacs-chat-role-at' at each comint-shell turn start is that turn's role."
  (gmacs-test-chat--check-role-at "comint-shell"))

(ert-deftest gmacs-test-chat-comint-shell-code-blocks ()
  "comint-shell's indented wc output is not mistaken for a code block."
  (gmacs-test-chat--check-code "comint-shell"))

(ert-deftest gmacs-test-chat-comint-shell-no-content-loss ()
  "Invariant I2 holds for comint-shell."
  (gmacs-test-chat--check-i2 "comint-shell"))

(ert-deftest gmacs-test-chat-comint-shell-wire-shape ()
  "comint-shell's turns serialise with valid roles, authors and times."
  (gmacs-test-chat--check-json "comint-shell"))

(ert-deftest gmacs-test-chat-comint-shell-independent-of-optional-packages ()
  "comint-shell is still won by comint chat with agent-shell and eat absent."
  (gmacs-test-chat--check-soft-dependency "comint-shell" '(agent-shell eat))
  (let ((gmacs-extractor-overrides nil))
    (gmacs-test-with-fixture "comint-shell"
      (gmacs-test-chat--without-features '(agent-shell eat)
        (should (eq 'gmacs-extractor-comint-chat
                    (gmacs-test-chat--selected-name)))))))

(provide 'gmacs-test-chat)

;;; gmacs-test-chat.el ends here
