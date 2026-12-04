;;; gmacs-actions.el --- Keymap harvest, curated bars and the palette for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>
;; Maintainer: John Liu <John.Liu@mesaaz.gov>
;; URL: https://github.com/johnliumesa-sudo/Gmacs

;; This file is part of Gmacs.

;;; Commentary:

;; Beginner-friendliness is not corner radius.  Under DESIGN.org D1 it has
;; a structural meaning: every available action must become a visible,
;; labelled thing you can click (DESIGN.org section 6).  This file is that
;; machinery, and API.org section 10.6 is its contract.
;;
;; - The harvest.  `gmacs-actions-harvest-keymaps' walks every keymap in
;;   `current-active-maps' for a buffer (prefix maps, `remap' entries and
;;   menu items included, `:filter' menus excluded because they run code)
;;   and returns every command symbol bound there.  That set is what
;;   TESTING.org's feat/actions row asserts is wholly reachable from the
;;   action bar or the palette, and `gmacs-actions-for-buffer' returns an
;;   action for every member of it.
;;
;; - Curation.  DESIGN.org section 6 calls the hand-written list of primary
;;   actions per category permanent debt.  It is data, registered with
;;   `gmacs-actions-register-curated'; this file pays the debt for every
;;   category of `gmacs-categories', and any adapter may replace a list
;;   from its own file.  A curated command reaches the bar only when it is
;;   reachable by a key in the buffer at hand, which is how one "outline"
;;   list serves Org, Markdown and plain Outline buffers alike.
;;
;; - Category.  The bar is the curated list of the category the buffer's
;;   view model carries.  The extraction result decides that category
;;   (API.org section 5.1), so the category each extraction reports is
;;   remembered per buffer and used while the major mode and any forced
;;   extractor stay the same; before the first extraction it is predicted
;;   from the selected extractor's registration and the major mode.
;;
;; - Bindings and docstrings.  Every action carries its real key binding,
;;   from `where-is-internal' over the buffer's own active maps, and the
;;   first line of its real docstring.  Gmacs teaches Emacs rather than
;;   hiding it.
;;
;; - Destructiveness.  An action is destructive when undo cannot reverse it:
;;   closing buffers, deleting files, discarding version-control changes,
;;   ending processes, leaving Emacs.  Killing text into the kill ring is
;;   not destructive, since undo restores it and a confirmation on every
;;   C-k would teach people to click through confirmations.  A command
;;   Emacs itself marks `disabled' is treated as destructive, so the
;;   browser confirms where Emacs would have.
;;
;; - Invocation.  `gmacs-actions-invoke' is the single path from a browser
;;   gesture to a command.  It consults `gmacs-server-command-allowed-p',
;;   runs the command in the buffer's window when it has one (a window
;;   command such as scrolling gets a temporary one), carries
;;   `last-command' from one invocation in a buffer to the next, makes
;;   one gesture one undo step, and never blocks the daemon unboundedly:
;;   a command that prompts or waits for a key with no Emacs frame on
;;   screen to answer in is refused at once, a prompt is cut off after
;;   `gmacs--actions-input-timeout' seconds, and any run after
;;   `gmacs--actions-run-timeout'.
;;
;; Cost.  Walking every active keymap takes several milliseconds and
;; resolving a thousand bindings takes tens, while a render happens after
;; nearly every keystroke.  So the walk is cached per keymap object and
;; validated by a structural fingerprint, and the finished action vector is
;; cached per keymap set.  A cache hit costs well under a millisecond.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url-util)
(require 'gmacs-core)
;; API.org section 1 layers this file on gmacs-settings.el.  The settings
;; consulted here are read through `gmacs--actions-setting', which supplies
;; their documented defaults, so loading succeeds even before that file
;; exists.
(require 'gmacs-settings nil t)

;; Customization variables owned by gmacs-settings.el (API.org section 10.7).
(defvar gmacs-actions-exclude-regexps)
(defvar gmacs-palette-max-results)
;; Owned by gmacs-server.el, which is not a dependency of this file.
(defvar gmacs-command-filter-functions)

(declare-function gmacs-server-command-allowed-p "gmacs-server" (command args))
(declare-function gmacs-settings-advanced-p "gmacs-settings" ())
(declare-function org-link-search "ol" (s &optional avoid-pos stealth new-heading-container))
(declare-function org-id-find "org-id" (id &optional markerp))

;; Owned by Org (ol.el); let-bound by `gmacs--actions-link-search'.
(defvar org-link-search-must-match-exact-headline)


;;;; Constants and state

(defconst gmacs--actions-default-exclude-regexps
  '("\\`mouse-" "\\`mwheel-" "\\`scroll-bar-")
  "Default of `gmacs-actions-exclude-regexps', used until settings load.")

(defconst gmacs--actions-always-excluded '(self-insert-command undefined ignore)
  "Commands the harvest never reports, whatever the settings say.")

(defconst gmacs--actions-max-depth 8
  "Deepest prefix nesting the keymap walk follows.")

(defconst gmacs--actions-full-map-interval 1.0
  "Seconds a verified walk of a keymap holding a char-table is trusted as is.
Such a full keymap (`global-map' above all) is large, so it is not
fingerprinted on every render; a change to it shows within this long.")

(defconst gmacs--actions-char-table-ttl 5.0
  "Seconds a cached walk of a keymap holding a char-table stays trusted.
The structural fingerprint cannot see inside a char-table, so a full
keymap such as `global-map' is walked again at most this often.")

(defconst gmacs--actions-set-cache-size 24
  "How many keymap sets keep their finished action vectors cached.")

(defconst gmacs--actions-query-max 256
  "Longest palette query honoured; longer queries are truncated.")

(defconst gmacs--actions-doc-max 2000
  "Longest docstring line carried on an action; longer lines are cut.")

(defconst gmacs--actions-link-max 4096
  "Longest link `gmacs-follow-link' accepts.")

(defconst gmacs--actions-input-timeout 60
  "Seconds a browser-invoked command may wait for input before it is cut off.
A command waiting on a prompt that is shown in an Emacs frame gets this
long, counted from its first prompt, for the user to answer it there;
nothing else on the daemon's single thread runs meanwhile, so the wait
must be bounded.  Work that does not prompt is not held to it.")

(defconst gmacs--actions-run-timeout 300
  "Seconds a browser-invoked command may run in all before it is stopped.
The outer bound for work that never waits for input, such as a long
`accept-process-output' loop or a loop of timed `sit-for' calls, which
neither `gmacs--actions-prompt-guard' nor `gmacs--actions-key-guard'
can see.")

(defconst gmacs--actions-key-poll 0.2
  "Seconds between checks for a browser-invoked command waiting on a key.
`gmacs--actions-key-guard' runs this often while a command waits, and
not at all while it computes, since timers only run during a wait.")

(defconst gmacs--actions-timed-key-readers
  '(read-event read-char read-char-exclusive)
  "Functions that wait for a key unless their third argument, SECONDS, is set.")

(defconst gmacs--actions-key-readers
  '(read-key-sequence read-key-sequence-vector recursive-edit
    call-interactively)
  "Functions that wait for a key, with no timeout, when timers run in them.
`call-interactively' is here for the interactive codes that read a key
from C, such as \"k\" and \"c\".  Minibuffer readers are not: their
prompts are bounded by `gmacs--actions-prompt-guard'.")

(defconst gmacs--actions-file-link-types
  '("file" "file+emacs")
  "Link types `gmacs-follow-link' opens as a file inside Emacs.
file+sys is deliberately absent: it hands the file to the system's
opener, which runs it when it is a program.")

(defconst gmacs--actions-window-commands
  '(recenter recenter-top-bottom recenter-other-window
    move-to-window-line move-to-window-line-top-bottom
    scroll-left scroll-right)
  "Commands that act on the selected window rather than on point alone.
Besides these, any command with a non-nil `scroll-command' property is
one.  When no window shows the target buffer they are run in a temporary
window showing it, so they act on that buffer and not another.")

(defconst gmacs--actions-categories
  '("chat" "outline" "code" "table" "diff" "chart" "generic")
  "The categories of API.org section 5.1, used when gmacs-core.el has none.")

(defvar gmacs--actions-curated (make-hash-table :test 'equal)
  "Category string to its list of curated specs (COMMAND LABEL DESTRUCTIVE).")

(defvar gmacs--actions-labels (make-hash-table :test 'eq)
  "Command symbol to its curated label, across every category.")

(defvar gmacs--actions-curated-destructive (make-hash-table :test 'eq)
  "Command symbols some curated list marks destructive.")

(defvar gmacs--actions-generation 0
  "Bumped on every curation change, so cached action vectors are refreshed.")

(defvar gmacs--actions-map-cache (make-hash-table :test 'eq :weakness 'key)
  "Keymap object to its cached walk.
Each value is a plist (:fp :sig :time :checked :tables :commands).")

(defvar gmacs--actions-set-cache nil
  "Most-recent-first list of cached keymap-set results.
Each element is a plist (:key KEY :harvest LIST :local LIST :actions VECTOR).")

(defvar gmacs--actions-extracted (make-hash-table :test 'eq :weakness 'key)
  "Buffer to (MAJOR-MODE FORCED-EXTRACTOR CATEGORY) from its last extraction.
FORCED-EXTRACTOR is the buffer's `gmacs-buffer-extractor' at the time.
Weak on the buffer, so a killed buffer's entry goes with it.")

(defvar gmacs--actions-last-commands (make-hash-table :test 'eq :weakness 'key)
  "Buffer to (COMMAND TICK UNDO KILL) for its last browser invocation.
COMMAND is the final `this-command' of the last command
`gmacs-actions-invoke' ran there, which the next invocation sees as
`last-command', so commands that continue from their previous run (undo,
visibility cycling, kill appending) behave as they do from the keyboard.
TICK is the buffer's `buffer-chars-modified-tick' afterwards, UNDO the
value of `pending-undo-list' and KILL of `kill-ring'; when any of them
has changed since, something else happened in between and the entry is
ignored.  Weak on the buffer.")

(defvar gmacs--actions-invoking nil
  "Non-nil while `gmacs-actions-invoke' runs a command.
Its value is the catch tag the prompt guard throws to.")

(defvar gmacs--actions-prompt-timer nil
  "The timer bounding the current invocation's wait for an answer, or nil.
Armed by `gmacs--actions-prompt-guard' at the first prompt, or by
`gmacs--actions-key-guard' at the first wait for a key.")

(defvar gmacs--actions-label-cache (make-hash-table :test 'eq)
  "Command symbol to the label humanised from its name.
A name never changes, so entries never go stale; the table is cleared
with the other caches by `gmacs--actions-clear-cache'.")

(defvar gmacs--actions-doc-cache (make-hash-table :test 'eq :weakness 'key)
  "Command symbol to (DEFINITION RAW DYNAMIC STYLE DOC).
RAW is the first raw docstring line or nil; DYNAMIC is non-nil when it
refers to keymaps; DOC is the finished line for `text-quoting-style'
STYLE, or nil when not yet computed.")


;;;; Small helpers

(defun gmacs--actions-command-symbol (command)
  "Return COMMAND as a symbol, or nil.
COMMAND may be a symbol or a string naming one; a string never interns
a new symbol."
  (cond ((and command (symbolp command) (not (keywordp command))) command)
        ((and (stringp command) (not (string-empty-p command)))
         (intern-soft command))
        (t nil)))

(defun gmacs--actions-buffer (buffer)
  "Return the live buffer BUFFER designates, or nil.
BUFFER may be a buffer or a buffer name."
  (let ((buf (cond ((bufferp buffer) buffer)
                   ((stringp buffer) (get-buffer buffer))
                   (t nil))))
    (and (buffer-live-p buf) buf)))

(defun gmacs--actions-clamp (pos)
  "Return POS clamped to the accessible part of the current buffer.
Return nil when POS is not an integer."
  (and (integerp pos) (max (point-min) (min (point-max) pos))))

(defun gmacs--actions-setting (symbol default)
  "Return the value of the gmacs-settings.el option SYMBOL, or DEFAULT.
DEFAULT is used when SYMBOL is unbound, which happens only when this file
is loaded without gmacs-settings.el."
  (if (boundp symbol) (symbol-value symbol) default))

(defun gmacs--actions-category-list ()
  "Return the list of category strings, as gmacs-core.el defines it."
  (if (and (boundp 'gmacs-categories) (consp (symbol-value 'gmacs-categories)))
      (symbol-value 'gmacs-categories)
    gmacs--actions-categories))

(defun gmacs--actions-exclude-regexps ()
  "Return the valid regexps of `gmacs-actions-exclude-regexps'."
  (let ((value (gmacs--actions-setting 'gmacs-actions-exclude-regexps
                               gmacs--actions-default-exclude-regexps)))
    (and (listp value) (seq-filter #'stringp value))))

(defun gmacs--actions-palette-max ()
  "Return the palette cap from `gmacs-palette-max-results', validated."
  (let ((value (gmacs--actions-setting 'gmacs-palette-max-results 200)))
    (if (natnump value) value 200)))

(defun gmacs--actions-excluded-p (command regexps)
  "Return non-nil when COMMAND must be left out of the harvest.
REGEXPS is the list of exclusion regexps in force."
  (or (memq command gmacs--actions-always-excluded)
      ;; An uninterned symbol, such as the `menu-function-N' commands
      ;; easy-menu makes, cannot be named back from the browser.
      (not (eq (intern-soft (symbol-name command)) command))
      (not (fboundp command))
      (not (commandp command))
      (let ((name (symbol-name command)))
        (seq-some (lambda (re)
                    (condition-case nil (string-match-p re name) (error nil)))
                  regexps))))


;;;; Curation
;;
;; Every category owes a hand-written list of primary actions (DESIGN.org
;; section 6).  Commands that would only open a prompt nobody in the
;; browser can see are kept off the bars where a non-prompting command does
;; the job; they remain in the palette.  Lists may name commands from
;; packages the user does not have: a curated command reaches a bar only
;; when it is reachable by a key in the buffer at hand.

(defconst gmacs--actions-default-curation
  '(("chat"
     ;; agent-shell remaps `comint-send-input' to its own submit command,
     ;; and the remap is followed, so "Send" serves both.
     (comint-send-input "Send")
     (agent-shell-interrupt "Stop")
     (comint-interrupt-subjob "Stop")
     (agent-shell-cycle-session-mode "Switch Mode")
     (agent-shell-previous-item "Previous Item")
     (agent-shell-next-item "Next Item")
     (comint-previous-prompt "Previous Turn")
     (comint-next-prompt "Next Turn")
     (eat-previous-shell-prompt "Previous Turn")
     (eat-next-shell-prompt "Next Turn")
     (comint-previous-input "Previous Message")
     (comint-next-input "Next Message")
     (comint-kill-input "Clear Input")
     (eat-semi-char-mode "Terminal Keys")
     (eat-emacs-mode "Emacs Keys")
     (comint-clear-buffer "Clear Transcript" t)
     (eat-kill-process "End Session" t)
     (comint-send-eof "End Session" t))
    ("outline"
     ;; Org, then magit-status (whose extractor yields "outline", API.org
     ;; section 5.4), then Markdown and plain Outline.
     (org-cycle "Fold or Unfold")
     (org-shifttab "Fold or Unfold All")
     (org-insert-heading-respect-content "New Heading")
     (org-metaup "Move Up")
     (org-metadown "Move Down")
     (org-metaleft "Promote")
     (org-metaright "Demote")
     (org-todo "Cycle To-Do State")
     (magit-section-toggle "Fold or Unfold")
     (magit-stage "Stage")
     (magit-unstage "Unstage")
     (magit-commit "Commit")
     (magit-push "Push")
     (magit-pull "Pull")
     (magit-refresh "Refresh")
     (magit-discard "Discard Changes" t)
     (markdown-cycle "Fold or Unfold")
     (markdown-shifttab "Fold or Unfold All")
     (outline-cycle "Fold or Unfold")
     (outline-cycle-buffer "Fold or Unfold All"))
    ("code"
     (save-buffer "Save")
     (undo "Undo")
     (undo-redo "Redo")
     (comment-dwim "Comment or Uncomment")
     (completion-at-point "Complete")
     (xref-find-definitions "Go to Definition")
     (xref-find-references "Find References")
     (xref-go-back "Go Back")
     (eval-defun "Run This Definition")
     (elisp-eval-region-or-buffer "Run Buffer")
     (next-error "Next Problem")
     (previous-error "Previous Problem"))
    ("table"
     (tabulated-list-sort "Sort by This Column")
     (revert-buffer "Refresh")
     (package-menu-describe-package "Describe")
     (package-menu-mark-install "Mark for Install")
     (package-menu-mark-upgrades "Mark Upgrades")
     (package-menu-mark-delete "Mark for Removal")
     (package-menu-mark-unmark "Unmark")
     (package-menu-execute "Apply Marks" t)
     (Buffer-menu-this-window "Open")
     (Buffer-menu-save "Mark to Save")
     (Buffer-menu-delete "Mark to Close")
     (Buffer-menu-unmark "Unmark")
     (Buffer-menu-execute "Apply Marks" t)
     (proced-mark "Mark")
     (proced-unmark "Unmark")
     (proced-send-signal "Send Signal" t))
    ("diff"
     (diff-hunk-next "Next Change")
     (diff-hunk-prev "Previous Change")
     (diff-file-next "Next File")
     (diff-file-prev "Previous File")
     (diff-goto-source "Open in Source")
     (diff-apply-hunk "Apply This Change")
     (diff-refine-hunk "Highlight Word Changes")
     (diff-split-hunk "Split Change")
     (diff-revert-and-kill-hunk "Undo This Change in Source" t)
     (magit-section-toggle "Fold or Unfold")
     (magit-visit-thing "Open")
     (magit-stage "Stage")
     (magit-unstage "Unstage")
     (magit-discard "Discard Changes" t)
     (vc-next-action "Commit or Next Step")
     (vc-diff "Show Changes")
     (vc-print-log "History")
     (vc-revert "Discard Changes" t))
    ("chart"
     (revert-buffer "Refresh")
     (beginning-of-buffer "Go to Top")
     (end-of-buffer "Go to Bottom"))
    ("generic"
     (save-buffer "Save")
     (undo "Undo")
     (undo-redo "Redo")
     (beginning-of-buffer "Go to Top")
     (end-of-buffer "Go to Bottom")
     (scroll-up-command "Page Down")
     (scroll-down-command "Page Up")
     (revert-buffer-quick "Reload from Disk")
     (read-only-mode "Toggle Read-Only")
     (widen "Show Whole Buffer")
     (kill-current-buffer "Close Buffer" t)))
  "The curated primary actions Gmacs ships, per category.
Each value is a list of (COMMAND LABEL &optional DESTRUCTIVE) specs in
bar order.  Installed at load time by `gmacs-actions-register-curated'.")

(defconst gmacs--actions-destructive-commands
  '(kill-buffer kill-current-buffer kill-this-buffer kill-buffer-and-window
    kill-some-buffers kill-matching-buffers kill-emacs save-buffers-kill-emacs
    save-buffers-kill-terminal delete-file delete-directory erase-buffer
    package-menu-execute Buffer-menu-execute ibuffer-do-delete
    dired-do-delete dired-do-flagged-delete bookmark-delete
    bookmark-bmenu-execute-deletions proced-send-signal
    comint-kill-subjob comint-quit-subjob comint-send-eof comint-clear-buffer
    comint-delete-output eat-kill-process term-kill-subjob
    org-archive-subtree org-archive-subtree-default
    vc-revert vc-delete-file vc-dir-delete-file
    diff-revert-and-kill-hunk
    magit-discard magit-reset magit-reset-hard magit-reset-quickly
    magit-reset-worktree magit-branch-delete magit-stash-drop
    magit-stash-clear magit-file-delete magit-worktree-delete
    magit-remote-remove magit-tag-delete magit-clean
    agent-shell-restart)
  "Commands known to do something undo cannot reverse.")

(defconst gmacs--actions-destructive-regexp
  (concat "\\(?:\\`\\|-\\)"
          (regexp-opt '("kill-buffer" "kill-buffers" "kill-process"
                        "kill-emacs" "kill-terminal" "kill-subjob"
                        "delete-file" "delete-files" "delete-directory"
                        "discard" "purge" "wipe" "reset-hard" "erase-buffer"
                        "do-delete" "flagged-delete" "execute-deletions"))
          "\\(?:-\\|\\'\\)")
  "Command names matching this are treated as destructive by name.
Matched on whole hyphen-separated components, and never applied to a
command whose name ends in \"-mode\", which only toggles a mode.")

(defun gmacs--actions-valid-spec (spec)
  "Return SPEC normalised to (COMMAND LABEL DESTRUCTIVE), or nil if invalid."
  (when (and (consp spec) (proper-list-p spec))
    (let ((command (gmacs--actions-command-symbol (car spec)))
          (label (cadr spec)))
      (when (and command (stringp label)
                 (not (string-empty-p (string-trim label))))
        (list command (substring-no-properties (string-trim label))
              (and (nth 2 spec) (not (eq (nth 2 spec) :false)) t))))))

(defun gmacs--actions-reindex ()
  "Rebuild the label and destructive indexes from the curated lists.
Categories are indexed in `gmacs-categories' order and the first label
registered for a command wins, so the result is deterministic."
  (clrhash gmacs--actions-labels)
  (clrhash gmacs--actions-curated-destructive)
  (let* ((known (gmacs--actions-category-list))
         (categories (append known
                             (seq-remove (lambda (c) (member c known))
                                         (sort (hash-table-keys gmacs--actions-curated)
                                               #'string<)))))
    (dolist (category categories)
      (dolist (spec (gethash category gmacs--actions-curated))
        (unless (gethash (car spec) gmacs--actions-labels)
          (puthash (car spec) (nth 1 spec) gmacs--actions-labels))
        (when (nth 2 spec)
          (puthash (car spec) t gmacs--actions-curated-destructive)))))
  (setq gmacs--actions-generation (1+ gmacs--actions-generation))
  (setq gmacs--actions-set-cache nil))

(defun gmacs--actions-category-name (category)
  "Return CATEGORY as a category string, or nil when it cannot be one.
CATEGORY is a non-empty string or a non-nil, non-keyword symbol.  Any
such name is accepted, not only the seven of API.org section 5.1, so an
adapter or a test may curate a category of its own."
  (let ((name (cond ((stringp category) (substring-no-properties category))
                    ((and category (symbolp category) (not (keywordp category)))
                     (symbol-name category))
                    (t nil))))
    (and name (not (string-empty-p (string-trim name))) name)))

(defun gmacs-actions-register-curated (category specs)
  "Replace the curated primary actions for CATEGORY with SPECS.
CATEGORY is a category name, normally one of the seven of API.org
section 5.1 (\"chat\" \"outline\" \"code\" \"table\" \"diff\" \"chart\"
\"generic\"), as a string or symbol.  SPECS is a list of
\(COMMAND LABEL &optional DESTRUCTIVE), in the order the action bar shows
them.  LABEL is the plain-English text a beginner sees; DESTRUCTIVE
non-nil makes the browser confirm before running COMMAND.

This is the hand-written curation DESIGN.org section 6 calls permanent
debt: every category owes one, and an adapter registers its own from its
own file.  A malformed spec is skipped and logged rather than signalled,
so a bad list cannot break loading.  Registering nil for a category of
one's own forgets it entirely.  Signals `gmacs-error' only when CATEGORY
is not a usable name.  Returns CATEGORY as a string."
  (let ((name (gmacs--actions-category-name category)))
    (unless name
      (gmacs-error "Gmacs: %S is not a category name" category))
    (unless (proper-list-p specs)
      (gmacs-log 'warn "Curated actions for %s are not a list; ignoring them" name)
      (setq specs nil))
    (let ((valid nil) (seen nil))
      (dolist (spec specs)
        (let ((normal (gmacs--actions-valid-spec spec)))
          (cond ((null normal)
                 (gmacs-log 'warn "Skipping malformed curated action for %s: %S"
                            name spec))
                ((memq (car normal) seen))
                (t (push (car normal) seen)
                   (push normal valid)))))
      (if (or valid (member name (gmacs--actions-category-list)))
          (puthash name (nreverse valid) gmacs--actions-curated)
        (remhash name gmacs--actions-curated)))
    (gmacs--actions-reindex)
    name))

(defun gmacs-actions-curated (category)
  "Return the curated primary command symbols for CATEGORY, in bar order.
CATEGORY is a category string or symbol; a category nothing was
registered for yields nil.  The list is fresh and may be modified by
the caller."
  (let ((name (gmacs--actions-category-name category)))
    (and name (mapcar #'car (gethash name gmacs--actions-curated)))))

(defun gmacs--actions-curated-specs (category)
  "Return the normalised curated specs registered for CATEGORY."
  (let ((name (gmacs--actions-category-name category)))
    (and name (gethash name gmacs--actions-curated))))

(defun gmacs-actions-destructive-p (command)
  "Return t when COMMAND does something undo cannot reverse, else nil.
COMMAND is a symbol or a command name.  True when a curated list marks it
destructive, when it is on Gmacs' own list of such commands, when Emacs
marks it `disabled', or when its name says it closes buffers, deletes
files, discards changes or ends processes.  The browser confirms before
running a destructive action (DESIGN.org section 7)."
  (let ((symbol (gmacs--actions-command-symbol command)))
    (and symbol
         (or (gethash symbol gmacs--actions-curated-destructive)
             (memq symbol gmacs--actions-destructive-commands)
             (get symbol 'disabled)
             (let ((name (symbol-name symbol)))
               (and (not (string-suffix-p "-mode" name))
                    (string-match-p gmacs--actions-destructive-regexp name))))
         t)))


;;;; Labels and documentation

(defun gmacs--actions-capitalize-word (word)
  "Return WORD with its first letter upcased and the rest left alone.
The first letter, not the first character: \"5x5\" becomes \"5X5\"."
  (let ((case-fold-search nil)
        (index (string-match "[[:alpha:]]" word)))
    (if index
        (concat (substring word 0 index)
                (upcase (substring word index (1+ index)))
                (substring word (1+ index)))
      word)))

(defun gmacs--actions-humanize (command)
  "Return a readable label for COMMAND from its name.
Hyphens and other separators become spaces and each word is capitalised,
so a raw symbol never reaches a Beginner-mode surface.  A name with no
letters at all is prefixed with \"Run\" so the label still reads as an
action."
  (let* ((name (symbol-name command))
         (words (split-string (replace-regexp-in-string "[-_/:]+" " " name)
                              " " t))
         (label (if words
                    (mapconcat #'gmacs--actions-capitalize-word words " ")
                  name)))
    (if (string-match-p "[[:alpha:]]" label)
        label
      (concat "Run " label))))

(defun gmacs--actions-label (command)
  "Return the label for COMMAND: curated if one exists, else humanised."
  (or (gethash command gmacs--actions-labels)
      (gethash command gmacs--actions-label-cache)
      (puthash command (gmacs--actions-humanize command)
               gmacs--actions-label-cache)))

(defun gmacs--actions-raw-first-line (command)
  "Return the first line of COMMAND's raw docstring, or nil.
Raw means before `substitute-command-keys'.  Reading it may touch the
disk for a lazily loaded docstring, which is why it is cached."
  (let ((raw (condition-case nil (documentation command t) (error nil))))
    (and (stringp raw)
         (substring-no-properties (car (split-string raw "\n"))))))

(defun gmacs--actions-finish-line (line)
  "Return LINE, a raw first docstring line, as the action's :doc.
Markup is substituted exactly as `documentation' does it, with the
current buffer's keymaps; the line is otherwise kept as is, so the
browser shows what \\[describe-function] would.  `:null' when empty."
  (let ((line (if (and line (string-match-p "[\\`']" line))
                  (condition-case nil
                      (substring-no-properties (substitute-command-keys line))
                    (error line))
                line)))
    (cond ((or (null line) (string-empty-p (string-trim line))) :null)
          ((> (length line) gmacs--actions-doc-max)
           (concat (substring line 0 (1- gmacs--actions-doc-max)) "…"))
          (t line))))

(defun gmacs--actions-doc (command)
  "Return the first line of COMMAND's documentation, or `:null'.
The line is the first line of what `documentation' returns: markup
substituted with the current buffer's keymaps, so quotes and key
references read as they do in *Help*.  Only the first line is ever
substituted, which keeps a thousand commands cheap.  The raw line is
cached per command and refreshed when its definition changes; the
finished line is cached too unless it refers to keymaps (\\=\\[...],
\\=\\<...>, \\=\\{...}), whose text depends on the buffer."
  (let* ((definition (and (fboundp command) (symbol-function command)))
         (style (bound-and-true-p text-quoting-style))
         (cached (gethash command gmacs--actions-doc-cache)))
    (unless (and cached (eq (nth 0 cached) definition))
      (let ((raw (gmacs--actions-raw-first-line command)))
        (setq cached (list definition raw
                           (and raw (string-match-p "\\\\[[<{]" raw) t)
                           nil nil))
        (puthash command cached gmacs--actions-doc-cache)))
    (pcase-let ((`(,_ ,raw ,dynamic ,done-style ,done) cached))
      (if (and done (not dynamic) (eq done-style style))
          done
        (let ((doc (gmacs--actions-finish-line raw)))
          (unless dynamic
            (setcar (nthcdr 3 cached) style)
            (setcar (nthcdr 4 cached) doc))
          doc)))))


;;;; Bindings

(defun gmacs--actions-key-description (keys)
  "Return the description of the key sequence KEYS, or `:null'."
  (or (and (or (vectorp keys) (stringp keys)) (> (length keys) 0)
           (condition-case nil
               (substring-no-properties (key-description keys))
             (error nil)))
      :null))

(defun gmacs--actions-binding-in (command maps)
  "Return the key description binding COMMAND in MAPS, or `:null'.
MAPS nil means the current buffer's active keymaps."
  (gmacs--actions-key-description
   (condition-case nil (where-is-internal command maps t) (error nil))))

(defun gmacs--actions-binding-here (command)
  "Return the key description that runs COMMAND in the current buffer.
`where-is-internal' over the active keymaps, exactly as \\[where-is]
computes it; `:null' when COMMAND has no key here."
  (gmacs--actions-key-description
   (condition-case nil (where-is-internal command nil t) (error nil))))

(defun gmacs-actions-binding (command buffer)
  "Return the key description that runs COMMAND in BUFFER, or `:null'.
Computed with `where-is-internal' over BUFFER's active keymaps with BUFFER
current, so buffer-local, minor-mode and text-property maps at point are
all seen, and shadowed or remapped bindings are not reported.  COMMAND is
a symbol or a command name.  `:null' when it has no binding there or
BUFFER is not live."
  (let ((symbol (gmacs--actions-command-symbol command))
        (buf (gmacs--actions-buffer buffer)))
    (if (not (and symbol buf))
        :null
      (with-current-buffer buf
        (gmacs--actions-binding-here symbol)))))

(defun gmacs-actions-describe-command (command)
  "Return a plist describing COMMAND for the GUI.
The shape is (:id S :label S :binding S-or-:null :doc S-or-:null
:destructive BOOL), with BOOL t or `:false'.  :id is the command name.
:label is the curated label when one exists, otherwise the name with
hyphens turned to spaces and each word capitalised -- never the raw
symbol.  :binding is computed in the current buffer.  :doc is the first
line of the command's documentation.  COMMAND is a symbol or a command
name; anything else signals `gmacs-error'."
  (let ((symbol (gmacs--actions-command-symbol command)))
    (unless symbol
      (gmacs-error "Gmacs: %S does not name a command" command))
    (list :id (symbol-name symbol)
          :label (gmacs--actions-label symbol)
          :binding (if (fboundp symbol)
                       (gmacs--actions-binding-here symbol)
                     :null)
          :doc (if (fboundp symbol) (gmacs--actions-doc symbol) :null)
          :destructive (if (gmacs-actions-destructive-p symbol) t :false))))


;;;; The keymap walk

(defun gmacs--actions-menu-item-def (binding)
  "Return the real definition inside BINDING, a menu item, or BINDING.
For an extended `menu-item' this is its static definition; a `:filter'
is never run, because running it executes arbitrary code, but the
definition it would filter still counts as bound, as it does for
`where-is-internal'."
  (cond
   ((and (consp binding) (eq (car binding) 'menu-item))
    (nth 2 binding))
   ;; Old-style menu entries: (STRING . DEF) and (STRING HELP . DEF).
   ((and (consp binding) (stringp (car binding)))
    (let ((rest (cdr binding)))
      (if (and (consp rest) (stringp (car rest))) (cdr rest) rest)))
   (t binding)))

(defun gmacs--actions-submap (binding)
  "Return the keymap BINDING denotes as a prefix, or nil.
Never triggers an autoload: a prefix command still autoloaded is skipped."
  (cond
   ((and (consp binding) (eq (car binding) 'keymap)) binding)
   ((and binding (symbolp binding) (fboundp binding))
    (let ((function (condition-case nil (indirect-function binding) (error nil))))
      (and (consp function) (eq (car function) 'keymap) function)))
   (t nil)))

(defun gmacs--actions-autoload-keymap-p (symbol)
  "Return non-nil when SYMBOL is a prefix keymap that is still autoloaded.
Such a symbol, `2C-command' for instance, names a keymap rather than a
command once its file loads, so it is a prefix, not an action; loading
the file just to look inside would run arbitrary code on a render."
  (let ((function (condition-case nil (indirect-function symbol) (error nil))))
    (and (autoloadp function) (eq (nth 4 function) 'keymap))))

(defun gmacs--actions-walk (map)
  "Walk MAP and its prefix maps, returning (:commands LIST :sig N :tables BOOL).
LIST holds every symbol bound in MAP, in walk order, without duplicates.
SIG is a hash of every event and definition seen, so two walks of a map
that has not changed produce the same SIG.  TABLES is non-nil when a
char-table was met, which the structural fingerprint cannot see into."
  (let ((visited (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq))
        (commands nil)
        (sig 0)
        (tables nil))
    (cl-labels
        ((mix (object)
           (setq sig (logand (+ (* sig 31) (sxhash-eq object))
                             most-positive-fixnum)))
         (walk (keymap depth)
           (unless (or (gethash keymap visited) (> depth gmacs--actions-max-depth))
             (puthash keymap t visited)
             (when (seq-some #'char-table-p (cdr-safe keymap))
               (setq tables t))
             (map-keymap
              (lambda (event binding)
                (mix (if (consp event) (car event) event))
                (let* ((def (gmacs--actions-menu-item-def binding))
                       (submap (gmacs--actions-submap def)))
                  (mix def)
                  (cond
                   (submap (walk submap (1+ depth)))
                   ((and def (symbolp def) (not (keywordp def))
                         (not (gethash def seen))
                         (not (gmacs--actions-autoload-keymap-p def)))
                    (puthash def t seen)
                    (push def commands)))))
              keymap))))
      (condition-case err
          (walk map 0)
        (error (gmacs-log 'warn "Walking a keymap failed: %s"
                          (error-message-string err)))))
    (list :commands (nreverse commands) :sig sig :tables tables)))

(defun gmacs--actions-fingerprint (map)
  "Return a cheap structural fingerprint of MAP and its sparse prefix maps.
Mixes every event and definition stored in alist form, so adding,
removing or rebinding a key there changes it.  Char-table contents are
not visited; `gmacs--actions-char-table-ttl' covers those."
  (let ((visited (make-hash-table :test 'eq))
        (fp 0)
        (budget 20000))
    (cl-labels
        ((mix (object)
           (setq fp (logand (+ (* fp 33) (sxhash-eq object)) most-positive-fixnum)))
         (walk (keymap depth)
           (unless (or (gethash keymap visited) (> depth gmacs--actions-max-depth))
             (puthash keymap t visited)
             (let ((tail (cdr-safe keymap)))
               (while (and (consp tail) (> budget 0))
                 (setq budget (1- budget))
                 (let ((element (car tail)))
                   (cond
                    ((eq element 'keymap)
                     ;; The parent keymap starts here.
                     (mix 'parent)
                     (walk tail (1+ depth))
                     (setq tail nil))
                    ((consp element)
                     (mix (car element))
                     (let* ((def (gmacs--actions-menu-item-def (cdr element)))
                            (submap (gmacs--actions-submap def)))
                       (mix def)
                       (when submap (walk submap (1+ depth)))))
                    ((vectorp element) (mix (length element)))))
                 (when tail (setq tail (cdr tail))))))))
      (condition-case nil (walk map 0) (error nil)))
    fp))

(defun gmacs--actions-map-entry (map now)
  "Return the cached walk of MAP, walking it again when stale.
NOW is the current `float-time'.  A sparse keymap is fingerprinted on
every call, so a key bound a moment ago is seen at once.  A full keymap
such as `global-map', which holds a char-table and is large enough that
fingerprinting it costs milliseconds, is fingerprinted at most every
`gmacs--actions-full-map-interval' seconds and walked again at least
every `gmacs--actions-char-table-ttl' seconds.  An entry whose walk
turns out unchanged is kept as the same object, so keymap-set caches
built on it stay valid."
  (let ((cached (gethash map gmacs--actions-map-cache)))
    (if (and cached
             (plist-get cached :tables)
             (< (- now (plist-get cached :checked))
                gmacs--actions-full-map-interval)
             (< (- now (plist-get cached :time)) gmacs--actions-char-table-ttl))
        cached
      (let ((fp (gmacs--actions-fingerprint map)))
        (if (and cached
                 (equal (plist-get cached :fp) fp)
                 (or (not (plist-get cached :tables))
                     (< (- now (plist-get cached :time))
                        gmacs--actions-char-table-ttl)))
            (plist-put cached :checked now)
          (let ((walk (gmacs--actions-walk map)))
            (if (and cached (equal (plist-get cached :sig) (plist-get walk :sig)))
                (progn (plist-put cached :fp fp)
                       (plist-put cached :time now)
                       (plist-put cached :checked now))
              (let ((entry (list :fp fp :sig (plist-get walk :sig)
                                 :time now :checked now
                                 :tables (plist-get walk :tables)
                                 :commands (plist-get walk :commands))))
                (puthash map entry gmacs--actions-map-cache)
                entry))))))))

(defun gmacs--actions-active-maps (pos)
  "Return the current buffer's active keymaps, at POS when it is an integer.
Overriding maps are left out: they belong to whatever transient state the
keyboard is in, not to the buffer."
  (let ((pos (gmacs--actions-clamp pos)))
    (seq-filter #'keymapp
                (condition-case nil
                    (if pos (current-active-maps nil pos) (current-active-maps))
                  (error (list global-map))))))


;;;; Category
;;
;; The bar shows the curated list of the category the buffer's view model
;; will carry.  `gmacs-extract' asks for the actions before it has built
;; the model, so the category is predicted the way extraction will decide
;; it: by the extractor `gmacs-select-extractor' picks, whose registered
;; category is what a specific extractor yields, and, for the procedural
;; floor, by mirroring its cascade from the major mode and buffer-local
;; declarations alone.  No probe is re-implemented and nothing is
;; extracted.

(defconst gmacs--actions-procedural-name 'gmacs-extractor-procedural
  "The name of the priority-0 procedural extractor (API.org section 5.4).")

(defconst gmacs--actions-terminal-modes
  '(term-mode vterm-mode eat-mode eshell-mode shell-mode)
  "Modes the procedural cascade reads as a conversation with a process.")

(defconst gmacs--actions-mode-categories
  '(("table" tabulated-list-mode)
    ("chat" agent-shell-mode eat-mode comint-mode term-mode vterm-mode
     eshell-mode)
    ("diff" diff-mode)
    ("outline" org-mode markdown-mode gfm-mode outline-mode rst-mode
     Info-mode texinfo-mode magit-status-mode magit-section-mode)
    ("code" prog-mode))
  "Major-mode families mapped to the category their view usually has.
Used when no extractor registry is loaded.  Tried in order; the first
family the buffer's mode derives from wins.")

(defun gmacs--actions-mode-p (modes)
  "Return non-nil when the current major mode derives from one of MODES."
  (seq-some (lambda (mode)
              (condition-case nil (derived-mode-p mode) (error nil)))
            modes))

(defun gmacs--actions-procedural-category ()
  "Return the category the procedural cascade will most likely yield here.
Mirrors the order of API.org section 10.5 using only cheap tests: a
tabulated list is a table, a terminal or a live comint process a chat,
a buffer with an outline or an imenu declaration an outline, source
code code, and anything else generic."
  (cond
   ((and (gmacs--actions-mode-p '(tabulated-list-mode))
         (let ((format (bound-and-true-p tabulated-list-format)))
           (and (vectorp format) (> (length format) 0))))
    "table")
   ((or (gmacs--actions-mode-p gmacs--actions-terminal-modes)
        (and (let ((process (get-buffer-process (current-buffer))))
               (and process (process-live-p process)))
             (or (gmacs--actions-mode-p '(comint-mode))
                 (local-variable-p 'comint-prompt-regexp))))
    "chat")
   ((and (not (gmacs--actions-mode-p '(prog-mode diff-mode)))
         (or (gmacs--actions-mode-p '(outline-mode))
             (bound-and-true-p outline-minor-mode)
             (bound-and-true-p imenu-generic-expression)
             (and (local-variable-p 'imenu-create-index-function)
                  (bound-and-true-p imenu-create-index-function))))
    "outline")
   ((gmacs--actions-mode-p '(prog-mode)) "code")
   (t "generic")))

(defun gmacs--actions-mode-category ()
  "Return the category for the current buffer from its major mode alone."
  (or (car (seq-find (lambda (entry) (gmacs--actions-mode-p (cdr entry)))
                     gmacs--actions-mode-categories))
      "generic"))

(defun gmacs--actions-predicted-category ()
  "Return the category the current buffer's view will most likely carry.
Read from the selected extractor's registration, or, for the procedural
floor, from `gmacs--actions-procedural-category'."
  (if (not (fboundp 'gmacs-select-extractor))
      (gmacs--actions-mode-category)
    (let* ((registration (gmacs-select-extractor (current-buffer)))
           (name (plist-get registration :name))
           (category (plist-get registration :category)))
      (cond
       ;; Nothing registered: `gmacs-extract' falls back to "generic".
       ((null registration) "generic")
       ((eq name gmacs--actions-procedural-name)
        (gmacs--actions-procedural-category))
       ((and (stringp category)
             (member category (gmacs--actions-category-list)))
        category)
       (t (gmacs--actions-procedural-category))))))

(defun gmacs--actions-forced-extractor ()
  "Return the current buffer's `gmacs-buffer-extractor', or nil."
  (and (boundp 'gmacs-buffer-extractor)
       (symbol-value 'gmacs-buffer-extractor)))

(defun gmacs--actions-category ()
  "Return the category whose curated bar suits the current buffer.
That is the category of the buffer's view model.  The extraction result
is the authority (API.org section 5.1: a registration's category is
advisory), so the category the last extraction of this buffer reported
is used while the major mode and the buffer's forced extractor are
unchanged; see `gmacs--actions-record-extraction'.  Before the first
extraction it is predicted with `gmacs--actions-predicted-category'.
Never signals."
  (condition-case err
      (let ((recorded (gethash (current-buffer) gmacs--actions-extracted)))
        (if (and recorded
                 (eq (nth 0 recorded) major-mode)
                 (eq (nth 1 recorded) (gmacs--actions-forced-extractor)))
            (nth 2 recorded)
          (gmacs--actions-predicted-category)))
    (error
     (gmacs-log 'debug "Finding the category of %s failed: %s"
                (buffer-name) (error-message-string err))
     (gmacs--actions-mode-category))))

(defun gmacs--actions-record-extraction (result)
  "Remember RESULT's category as the current buffer's, and return RESULT.
RESULT is an extraction result being returned by `gmacs-extraction'.
Extract functions run with the buffer they extract current (API.org
section 5.3), and `gmacs-extract' asks this file for the buffer's
actions only after its extractor has returned, so by then the category
the model will carry is known here.  Installed as `:filter-return'
advice on `gmacs-extraction', because `gmacs-extract' passes only the
buffer to `gmacs-actions-for-buffer'.  Never signals."
  (condition-case err
      (let ((category (and (consp result) (proper-list-p result)
                           (plist-get result :category))))
        (when (and (stringp category) (not (string-empty-p category)))
          (puthash (current-buffer)
                   (list major-mode (gmacs--actions-forced-extractor)
                         (substring-no-properties category))
                   gmacs--actions-extracted)))
    (error
     (gmacs-log 'debug "Recording an extraction category failed: %s"
                (error-message-string err))))
  result)


;;;; Building the action vector

(defun gmacs--actions-set-key (maps entries category lookup)
  "Return the cache key for MAPS with walk ENTRIES in CATEGORY.
LOOKUP is the list of keymaps bindings are looked up in, or nil for the
buffer's own active maps."
  (list maps entries category gmacs--actions-generation
        (gmacs--actions-exclude-regexps)
        (bound-and-true-p where-is-preferred-modifier)
        (bound-and-true-p text-quoting-style)
        (and lookup t)))

(defun gmacs--actions-same-key-p (a b)
  "Return non-nil when cache keys A and B are equal.
Keymaps and walk entries compare by identity, the rest by value."
  (and (= (length (nth 0 a)) (length (nth 0 b)))
       (cl-every #'eq (nth 0 a) (nth 0 b))
       (cl-every #'eq (nth 1 a) (nth 1 b))
       (equal (nthcdr 2 a) (nthcdr 2 b))))

(defun gmacs--actions-primary (category harvest lookup)
  "Return the curated primary actions for CATEGORY as a list of plists.
HARVEST is a hash of the harvested commands and LOOKUP the keymaps
bindings are looked up in (nil for the buffer's own).  Every curated
command of CATEGORY that is bound in the buffer is primary, in curated
order, and nothing else is (API.org section 10.6).  A curated command
a `remap' entry replaces here still counts, under its own name:
`gmacs-actions-invoke' follows the remap, as the key would."
  (let ((result nil))
    (dolist (spec (gmacs--actions-curated-specs category))
      (let ((command (car spec)))
        (when (gethash command harvest)
          (push (gmacs-action
                 :id (symbol-name command)
                 :label (nth 1 spec)
                 :binding (gmacs--actions-binding-in command lookup)
                 :doc (gmacs--actions-doc command)
                 :primary t
                 :destructive (or (nth 2 spec)
                                  (gmacs-actions-destructive-p command)))
                result))))
    (nreverse result)))

(defun gmacs--actions-sort-key (action)
  "Return the string ACTION sorts by: its label, case folded, then its id."
  (concat (downcase (plist-get action :label)) "\0" (plist-get action :id)))

(defun gmacs--actions-sorted (actions)
  "Return ACTIONS sorted by label, case-insensitively, ties by id.
Each sort key is computed once, not once per comparison."
  (mapcar #'cdr
          (sort (mapcar (lambda (action)
                          (cons (gmacs--actions-sort-key action) action))
                        actions)
                (lambda (a b) (string< (car a) (car b))))))

(defun gmacs--actions-build (maps entries category lookup)
  "Build the cache record for MAPS, whose walks are ENTRIES, in CATEGORY.
LOOKUP is as for `gmacs--actions-primary'."
  (let* ((regexps (gmacs--actions-exclude-regexps))
         (harvest-table (make-hash-table :test 'eq))
         (local-table (make-hash-table :test 'eq))
         (harvest nil)
         (global-entry (and (memq global-map maps)
                            (nth (seq-position maps global-map #'eq) entries))))
    (dolist (entry entries)
      (dolist (command (plist-get entry :commands))
        (unless (or (gethash command harvest-table)
                    (gmacs--actions-excluded-p command regexps))
          (puthash command t harvest-table)
          (push command harvest))
        (unless (eq entry global-entry)
          (puthash command t local-table))))
    (setq harvest (nreverse harvest))
    (let* ((primary (gmacs--actions-primary category harvest-table lookup))
           (taken (make-hash-table :test 'equal))
           (local nil)
           (global nil))
      (dolist (action primary)
        (puthash (plist-get action :id) t taken))
      (dolist (command harvest)
        (unless (gethash (symbol-name command) taken)
          (let ((action (gmacs-action
                         :id (symbol-name command)
                         :label (gmacs--actions-label command)
                         :binding (gmacs--actions-binding-in command lookup)
                         :doc (gmacs--actions-doc command)
                         :primary nil
                         :destructive (gmacs-actions-destructive-p command))))
            (if (gethash command local-table)
                (push action local)
              (push action global)))))
      (let ((actions (vconcat primary
                              (gmacs--actions-sorted local)
                              (gmacs--actions-sorted global))))
        (list :harvest harvest
              :actions actions
              :folded (vconcat
                       (mapcar (lambda (action)
                                 (cons (downcase (plist-get action :label))
                                       (downcase (plist-get action :id))))
                               actions)))))))

(defun gmacs--actions-record (buffer pos)
  "Return the cached action record for BUFFER at POS, building it if needed.
The record is a plist (:harvest LIST :actions VECTOR :folded VECTOR
:key KEY), :folded holding each action's downcased (LABEL . ID) for the
palette, in the order of :actions."
  (with-current-buffer buffer
    (let* ((now (float-time))
           (pos (gmacs--actions-clamp pos))
           (maps (gmacs--actions-active-maps pos))
           (lookup (and pos maps))
           (entries (mapcar (lambda (map) (gmacs--actions-map-entry map now)) maps))
           (category (gmacs--actions-category))
           (key (gmacs--actions-set-key maps entries category lookup))
           (hit (seq-find (lambda (record)
                            (gmacs--actions-same-key-p (plist-get record :key) key))
                          gmacs--actions-set-cache)))
      (if hit
          (progn
            (unless (eq hit (car gmacs--actions-set-cache))
              (setq gmacs--actions-set-cache
                    (cons hit (delq hit gmacs--actions-set-cache))))
            hit)
        (let ((record (plist-put (gmacs--actions-build maps entries category
                                                       lookup)
                                 :key key)))
          (setq gmacs--actions-set-cache
                (seq-take (cons record gmacs--actions-set-cache)
                          gmacs--actions-set-cache-size))
          record)))))

(defun gmacs--actions-clear-cache ()
  "Forget every cached keymap walk, action vector and docstring."
  (clrhash gmacs--actions-map-cache)
  (clrhash gmacs--actions-doc-cache)
  (clrhash gmacs--actions-label-cache)
  (setq gmacs--actions-set-cache nil)
  t)


;;;; Public entry points

(defun gmacs-actions-harvest-keymaps (buffer)
  "Return the command symbols bound in BUFFER's active keymaps.
Every keymap of `current-active-maps' in BUFFER is walked, prefix maps,
`remap' entries and menu items included.  The result is deduplicated, in
keymap precedence order, and excludes `self-insert-command', `undefined',
`ignore', anything matching `gmacs-actions-exclude-regexps', and any
symbol that is not a defined command.  BUFFER is a buffer or a buffer
name; nil is returned when it is not live.  The list is fresh."
  (let ((buf (gmacs--actions-buffer buffer)))
    (and buf (copy-sequence (plist-get (gmacs--actions-record buf nil) :harvest)))))

(defun gmacs-actions-for-buffer (buffer &optional pos)
  "Return the vector of actions (API.org section 4.2) for BUFFER.
The curated primary actions for BUFFER's category come first, with
:primary t, in their curated order; then every other harvested command,
those bound by the buffer's own and minor-mode keymaps before those bound
only globally, each group sorted by label.  Together they cover all of
`gmacs-actions-harvest-keymaps'.  POS, when an integer, is the position
whose text-property keymaps are included; it defaults to point.  BUFFER
is a buffer or a buffer name; an empty vector is returned when it is not
live.  The vector is fresh; the action plists in it are shared and must
not be modified."
  (let ((buf (gmacs--actions-buffer buffer)))
    (if (not buf)
        (vector)
      (copy-sequence (plist-get (gmacs--actions-record buf pos) :actions)))))


;;;; The palette

(defun gmacs--actions-subsequence-p (needle haystack)
  "Return non-nil when NEEDLE's characters occur in HAYSTACK in order."
  (let ((i 0) (n (length needle)) (j 0) (m (length haystack)))
    (while (and (< i n) (< j m))
      (when (eq (aref needle i) (aref haystack j))
        (setq i (1+ i)))
      (setq j (1+ j)))
    (= i n)))

(defun gmacs--actions-rank (query dashed folded)
  "Return a palette tier for the downcased QUERY against FOLDED, or nil.
FOLDED is (LABEL . ID), an action's label and command name downcased;
DASHED is QUERY with its spaces turned to hyphens, for matching the
name.  Tier 0 is a prefix match on the label or the command name, tier
1 a subsequence match on either; nil means no match."
  (let ((label (car folded))
        (id (cdr folded)))
    (cond ((or (string-prefix-p query label) (string-prefix-p dashed id)) 0)
          ((or (gmacs--actions-subsequence-p query label)
               (gmacs--actions-subsequence-p dashed id))
           1)
          (t nil))))

(defun gmacs-actions-palette (buffer &optional query)
  "Return the command palette for BUFFER: a vector of actions.
The actions are those of `gmacs-actions-for-buffer', fuzzy-filtered by
QUERY against each action's label and command name, case-insensitively,
and ranked: exact prefix matches first, then subsequence matches, each
tier ordered by label with `string<', ties by command name.  A nil,
blank or non-string QUERY matches everything.  At most
`gmacs-palette-max-results' actions are returned.  BUFFER is a buffer
or a buffer name; an empty vector is returned when it is not live."
  (let* ((query (if (stringp query)
                    (downcase (string-trim (substring-no-properties query)))
                  ""))
         (query (if (> (length query) gmacs--actions-query-max)
                    (substring query 0 gmacs--actions-query-max)
                  query))
         (dashed (replace-regexp-in-string " +" "-" query))
         (buf (gmacs--actions-buffer buffer))
         (record (and buf (gmacs--actions-record buf nil)))
         (actions (or (plist-get record :actions) (vector)))
         (folded (plist-get record :folded))
         (ranked nil))
    (dotimes (index (length actions))
      (let ((tier (if (string-empty-p query)
                      0
                    (gmacs--actions-rank query dashed (aref folded index)))))
        (when tier (push (cons tier (aref actions index)) ranked))))
    (setq ranked (sort ranked
                       (lambda (a b)
                         (cond ((/= (car a) (car b)) (< (car a) (car b)))
                               ((not (equal (plist-get (cdr a) :label)
                                            (plist-get (cdr b) :label)))
                                (string< (plist-get (cdr a) :label)
                                         (plist-get (cdr b) :label)))
                               (t (string< (plist-get (cdr a) :id)
                                           (plist-get (cdr b) :id)))))))
    (vconcat (mapcar #'cdr (seq-take ranked (gmacs--actions-palette-max))))))


;;;; Invocation

(defun gmacs--actions-command-allowed-p (command args)
  "Return non-nil when the browser command filter permits COMMAND with ARGS.
Uses `gmacs-server-command-allowed-p' when gmacs-server.el is loaded and
otherwise applies the same rule to `gmacs-command-filter-functions'
directly.  Fails closed: a signal is a denial."
  (condition-case err
      (if (fboundp 'gmacs-server-command-allowed-p)
          (and (gmacs-server-command-allowed-p command args) t)
        ;; `run-hook-with-args-until-failure' accepts every legal hook
        ;; value: nil, a single function, a list, and t standing for the
        ;; global value.  Any other value makes it signal, which the
        ;; handler below turns into a denial.
        (or (not (boundp 'gmacs-command-filter-functions))
            (and (run-hook-with-args-until-failure
                  'gmacs-command-filter-functions command args)
                 t)))
    (error
     (gmacs-log 'warn "The command filter signalled for %s, denying it: %s"
                command (error-message-string err))
     nil)))

(defun gmacs--actions-frame-usable-p (frame)
  "Return non-nil when FRAME is on screen where a person could answer a prompt.
The daemon's own initial frame, on the `initial_terminal', never is."
  (and (frame-live-p frame)
       (eq (frame-visible-p frame) t)
       (not (equal (condition-case nil
                       (terminal-name (frame-terminal frame))
                     (error "initial_terminal"))
                   "initial_terminal"))))

(defun gmacs--actions-prompt-expired (tag)
  "End the invocation whose catch TAG is given: its prompt went unanswered.
Run from the timer `gmacs--actions-prompt-guard' arms.  Throws only while
an invocation with that TAG is running, so the timer never signals."
  (when (and gmacs--actions-invoking (eq gmacs--actions-invoking tag))
    (throw tag 'timeout)))

(defun gmacs--actions-prompt-guard ()
  "Bound a browser-invoked command's minibuffer prompt.
On `minibuffer-setup-hook' globally, and inert unless
`gmacs--actions-invoking' is set.  A prompt with no Emacs frame on
screen to answer it in is refused at once; otherwise the first prompt
arms a `gmacs--actions-input-timeout' second timer.  Without this a
prompt on a daemon would wait forever and wedge every client."
  (let ((tag gmacs--actions-invoking))
    (when tag
      (if (not (gmacs--actions-frame-usable-p (selected-frame)))
          (throw tag 'unanswerable)
        (unless gmacs--actions-prompt-timer
          (setq gmacs--actions-prompt-timer
                (run-with-timer gmacs--actions-input-timeout nil
                                #'gmacs--actions-prompt-expired tag)))))))

(defun gmacs--actions-key-wait-p ()
  "Return non-nil when the running timer interrupted a wait for a key.
Called from a timer function.  The wait is the innermost function call
below `timer-event-handler', named by its symbol or, when advice calls
the primitive, by the subr itself.  It is a wait for a key when that is one of
the functions of `gmacs--actions-key-readers' and, for those taking a
SECONDS argument, that argument is nil: a wait with a timeout, which is
how `sit-for' pauses, ends by itself.  `waiting-for-user-input-p' alone
does not settle it, since it also holds while `input-pending-p' or a
redisplay runs timers under a caller that itself waits for input."
  (let ((below nil) (waiting nil))
    (catch 'found
      (mapbacktrace
       (lambda (evald function args _flags)
         (cond ((and below evald)
                ;; Advice calls the primitive as a bare subr object.
                (when (subrp function)
                  (setq function (intern-soft (subr-name function))))
                (setq waiting
                      (cond ((memq function gmacs--actions-timed-key-readers)
                             (null (nth 2 args)))
                            ((memq function gmacs--actions-key-readers) t)))
                (throw 'found nil))
               ((eq function 'timer-event-handler)
                (setq below t))))))
    (and waiting (waiting-for-user-input-p) t)))

(defun gmacs--actions-key-guard (tag)
  "Bound a browser-invoked command's wait for a key; TAG is its catch tag.
Run every `gmacs--actions-key-poll' seconds while the invocation with
that TAG waits.  `gmacs--actions-prompt-guard' only sees prompts that
enter the minibuffer; `read-event', `read-key-sequence', `recursive-edit'
and their kin wait for keys without one.  With no Emacs frame on screen
no key can ever arrive, so such a wait is refused at once; otherwise the
first one arms the same `gmacs--actions-input-timeout' second timer a
prompt does.  A wait with a timeout of its own, as in `sit-for', and a
wait for a subprocess are left alone.  Inert for any other invocation,
so the timer never signals."
  (when (and gmacs--actions-invoking
             (eq gmacs--actions-invoking tag)
             (gmacs--actions-key-wait-p))
    (if (not (gmacs--actions-frame-usable-p (selected-frame)))
        (throw tag 'keyless)
      (unless gmacs--actions-prompt-timer
        (setq gmacs--actions-prompt-timer
              (run-with-timer gmacs--actions-input-timeout nil
                              #'gmacs--actions-prompt-expired tag))))))

(defun gmacs--actions-failure (code message detail)
  "Return the `:error' result with CODE, MESSAGE and DETAIL, and log it.
A nil DETAIL becomes `:null', as API.org section 3.3 requires."
  (gmacs-log 'info "Invocation refused (%s): %s" code message)
  (list :error (list :code code :message message :detail (or detail :null))))

(defun gmacs--actions-normalise-args (args)
  "Return ARGS as a list of plain values, or the symbol `invalid'.
ARGS may be nil, a list or a vector; JSON null and false become nil."
  (let ((list (cond ((null args) nil)
                    ((vectorp args) (append args nil))
                    ((proper-list-p args) args)
                    (t 'invalid))))
    (if (eq list 'invalid)
        'invalid
      (mapcar (lambda (arg) (if (memq arg '(:null :false)) nil arg)) list))))

(defun gmacs--actions-window-for (buffer)
  "Return a live window showing BUFFER, preferring the selected frame, or nil."
  (or (get-buffer-window buffer)
      (get-buffer-window buffer 'visible)))

(defun gmacs--actions-last-command (buffer)
  "Return the command BUFFER's previous browser invocation ran, or nil.
Nil as well when the buffer, the undo chain or the kill ring changed
since, since then that command is no longer the one just before."
  (let ((entry (gethash buffer gmacs--actions-last-commands)))
    (and entry
         (eql (nth 1 entry) (buffer-chars-modified-tick buffer))
         (eq (nth 2 entry) pending-undo-list)
         (eq (nth 3 entry) kill-ring)
         (car entry))))

(defun gmacs--actions-remember-command (buffer command)
  "Record COMMAND as BUFFER's last browser-invoked command; nil forgets it."
  (if (and command (buffer-live-p buffer))
      (puthash buffer
               (list command (buffer-chars-modified-tick buffer)
                     pending-undo-list kill-ring)
               gmacs--actions-last-commands)
    (remhash buffer gmacs--actions-last-commands)))

(defun gmacs--actions-apply (command args)
  "Call COMMAND with ARGS, or interactively when ARGS is nil.
Return (:ok VALUE), or the symbol `escaped' when COMMAND threw to
`top-level' or `exit' -- `top-level', `exit-minibuffer' and the like --
which would otherwise unwind past `gmacs-actions-invoke' and its caller
without a reply, or the symbol `recording' when COMMAND started
recording a keyboard macro, which is stopped again: a macro records keys
read by the command loop, and browser gestures never pass through it."
  (let ((escaped t) (value nil) (recording defining-kbd-macro))
    (catch 'exit
      (catch 'top-level
        (setq value (if args (apply command args) (call-interactively command)))
        (setq escaped nil)))
    (cond (escaped 'escaped)
          ((and defining-kbd-macro (not recording))
           (setq defining-kbd-macro nil)
           (force-mode-line-update t)
           'recording)
          (t (list :ok value)))))

(defun gmacs--actions-call (command args label)
  "Run COMMAND with ARGS in the current buffer, at point.
LABEL names the gesture in messages.  Return (:ok VALUE) or an `:error'
result for a signal, a quit, a throw out of the command, an unanswerable
prompt or wait for a key, either left unanswered for
`gmacs--actions-input-timeout' seconds, a keyboard macro left recording,
or a run longer than `gmacs--actions-run-timeout' seconds.
`last-command' is the command this buffer's previous invocation ran,
when nothing has happened in the buffer since."
  (let* ((buffer (current-buffer))
         (tag (list 'gmacs--actions-prompt))
         (previous (gmacs--actions-last-command buffer))
         (final nil)
         (outcome nil))
    (undo-boundary)
    (setq outcome
          (catch tag
            (let ((gmacs--actions-invoking tag)
                  (gmacs--actions-prompt-timer nil)
                  (key-timer (run-with-timer
                              gmacs--actions-key-poll gmacs--actions-key-poll
                              #'gmacs--actions-key-guard tag)))
              (unwind-protect
                  (condition-case err
                      (let ((this-command command)
                            (real-this-command command)
                            (last-command previous)
                            (real-last-command previous))
                        (prog1 (with-timeout (gmacs--actions-run-timeout 'overrun)
                                 (gmacs--actions-apply command args))
                          (setq final this-command)))
                    ((error quit)
                     (gmacs--actions-failure
                      "command-failed"
                      (if (eq (car err) 'quit)
                          (format "%s was cancelled." label)
                        (format "%s did not complete: %s" label
                                (error-message-string err)))
                      (symbol-name command))))
                (cancel-timer key-timer)
                (when (timerp gmacs--actions-prompt-timer)
                  (cancel-timer gmacs--actions-prompt-timer))))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (undo-boundary)))
    (gmacs--actions-remember-command
     buffer (and (eq (car-safe outcome) :ok) final (symbolp final) final))
    (pcase outcome
      ('unanswerable
       (gmacs--actions-failure
        "command-failed"
        (format "%s needs an answer typed into Emacs, and no Emacs window is open to ask it in."
                label)
        (symbol-name command)))
      ('keyless
       (gmacs--actions-failure
        "command-failed"
        (format "%s waits for a key typed into Emacs, and no Emacs window is open to type it in."
                label)
        (symbol-name command)))
      ('recording
       (gmacs--actions-failure
        "command-failed"
        (format "%s records keys typed into Emacs, which the browser cannot supply, so the recording was stopped."
                label)
        (symbol-name command)))
      ('timeout
       (gmacs--actions-failure
        "command-failed"
        (format "%s waited too long for an answer and was stopped." label)
        (symbol-name command)))
      ('overrun
       (gmacs--actions-failure
        "command-failed"
        (format "%s ran for more than %s and was stopped." label
                (if (< gmacs--actions-run-timeout 120)
                    (format "%d seconds" gmacs--actions-run-timeout)
                  (format "%d minutes" (/ gmacs--actions-run-timeout 60))))
        (symbol-name command)))
      ('escaped
       (gmacs--actions-failure
        "command-failed"
        (format "%s was cancelled." label)
        (symbol-name command)))
      (_ outcome))))

(defun gmacs--actions-window-command-p (command)
  "Return non-nil when COMMAND acts on the selected window, not just point."
  (or (memq command gmacs--actions-window-commands)
      (get command 'scroll-command)))

(defun gmacs--actions-call-in-window (command args label)
  "Run COMMAND like `gmacs--actions-call', in a temporary window.
The current buffer is shown in the selected window for the duration of
the call, starting at the line point is on, and the window configuration
is restored afterwards; the point COMMAND leaves in that window becomes
the buffer's point.  No screen position survives between calls, so
scrolling keeps point's position in the window, as
`scroll-preserve-screen-position' does: one Page Down then moves point
by one window's height."
  (let ((buffer (current-buffer))
        (pos (point))
        (window (selected-window))
        (result nil)
        (end nil))
    (if (or (window-minibuffer-p window) (window-dedicated-p window))
        (gmacs--actions-call command args label)
      (save-window-excursion
        (set-window-buffer window buffer)
        (set-window-start window (save-excursion (goto-char pos)
                                                 (line-beginning-position)))
        (set-window-point window pos)
        (with-selected-window window
          (setq result (let ((scroll-preserve-screen-position
                              (or scroll-preserve-screen-position t)))
                         (gmacs--actions-call command args label)))
          (when (eq (window-buffer window) buffer)
            (setq end (window-point window)))))
      (when (and end (buffer-live-p buffer))
        (with-current-buffer buffer (goto-char end)))
      result)))

(defun gmacs--actions-remapped (command)
  "Return the command a key bound to COMMAND would run here.
That is COMMAND itself unless a `remap' entry in the current buffer's
active keymaps replaces it with another command."
  (let ((target (condition-case nil (command-remapping command) (error nil))))
    (if (and target (symbolp target) (fboundp target) (commandp target))
        target
      command)))

(defun gmacs--actions-advanced-p ()
  "Return non-nil when Gmacs is in Advanced mode."
  (and (fboundp 'gmacs-settings-advanced-p)
       (condition-case nil (gmacs-settings-advanced-p) (error nil))))

(defun gmacs--actions-advanced-refusal (command args)
  "Return why COMMAND with ARGS needs Advanced mode here, or nil.
Called at the invocation's position in the target buffer.  Only
`gmacs-follow-link' is gated this way, for a link to a file on another
machine; a link that would run code is refused by the command itself in
every mode."
  (and (eq command 'gmacs-follow-link)
       (= (length args) 1)
       (stringp (car args))
       (not (gmacs--actions-advanced-p))
       (gmacs--actions-link-refusal (car args))))

(defun gmacs--actions-run (command args pos windowed)
  "Move to POS, consult the command filter, and run COMMAND with ARGS.
Called with the target buffer current, in a window showing it when
WINDOWED.  An interactive call (ARGS nil) follows a `remap' of COMMAND,
as its key would; both COMMAND and the command it is remapped to must
pass the filter.  A command refused by the filter or needing Advanced
mode leaves point where it was."
  (let* ((origin (point))
         (target (gmacs--actions-clamp pos))
         (label (gmacs--actions-label command))
         (effective (progn (when target (goto-char target))
                           (if args command (gmacs--actions-remapped command))))
         (refusal nil))
    (cond
     ((not (and (gmacs--actions-command-allowed-p command args)
                (or (eq effective command)
                    (gmacs--actions-command-allowed-p effective args))))
      (goto-char origin)
      (gmacs--actions-failure
       "command-denied"
       (format "%s is not allowed from the Gmacs interface." label)
       (symbol-name command)))
     ((setq refusal (gmacs--actions-advanced-refusal effective args))
      (goto-char origin)
      (gmacs--actions-failure "advanced-only" refusal (symbol-name command)))
     ((and (not windowed) (gmacs--actions-window-command-p effective))
      (gmacs--actions-call-in-window effective args label))
     (t (gmacs--actions-call effective args label)))))

(defun gmacs--actions-invoke (buffer command args pos)
  "Validate and run COMMAND for `gmacs-actions-invoke'.
BUFFER, COMMAND, ARGS and POS are as for that function."
  (let ((buf (gmacs--actions-buffer buffer))
        (symbol (gmacs--actions-command-symbol command))
        (arglist (gmacs--actions-normalise-args args)))
    (cond
     ((null buf)
      (gmacs--actions-failure
       "no-such-buffer"
       (format "There is no buffer called %s."
               (if (stringp buffer) buffer "that"))
       (and (stringp buffer) buffer)))
     ((not (and symbol (fboundp symbol) (commandp symbol)))
      (gmacs--actions-failure
       "unknown-command"
       (format "There is no command called %s."
               (if (or (stringp command) (symbolp command)) command "that"))
       (and (or (stringp command) (symbolp command)) (format "%s" command))))
     ((eq arglist 'invalid)
      ;; The command never ran, so this is not "command-failed"; a
      ;; malformed request falls under "internal" (API.org section 9.4).
      (gmacs--actions-failure
       "internal"
       (format "%s was sent arguments Gmacs could not read."
               (gmacs--actions-label symbol))
       (symbol-name symbol)))
     (t
      (let ((window (gmacs--actions-window-for buf)))
        (if (window-live-p window)
            (with-selected-window window
              (gmacs--actions-run symbol arglist pos t))
          (with-current-buffer buf
            (gmacs--actions-run symbol arglist pos nil))))))))

(defun gmacs-actions-invoke (buffer command args pos)
  "Run COMMAND in BUFFER on behalf of the browser.
Returns (:ok VALUE) or (:error PLIST), PLIST being
\(:code CODE :message MESSAGE :detail DETAIL) with CODE from API.org
section 9.4.  Never signals: the whole body runs inside `gmacs-safely'.

BUFFER is a buffer or a buffer name, COMMAND a command symbol or name,
ARGS a list or vector, POS an integer or nil/`:null'.  With BUFFER
current -- in a window showing it, when there is one, so commands that
act on a window act on BUFFER's -- point moves to POS when POS is an
integer, `gmacs-server-command-allowed-p' is consulted with COMMAND and
ARGS (a denial puts point back and runs nothing), and COMMAND is called
interactively with `call-interactively' when ARGS is empty, following
any `remap' of it in BUFFER as its key would, otherwise with `apply'.
A command that acts on the selected window, such as scrolling, runs in
a temporary window showing BUFFER when no window shows it.
`last-command' is the command BUFFER's previous invocation ran, unless
the buffer, the undo chain or the kill ring changed since, so repeated
clicks of Undo or of a cycling command continue as repeated keys do.
Undo boundaries before and after make one gesture one undo step.

A signal, quit or throw to `top-level' inside COMMAND becomes
\"command-failed\"; so does a prompt or a wait for a key when no Emacs
frame is on screen to answer it in, either left unanswered for
`gmacs--actions-input-timeout' seconds, a command that leaves a keyboard
macro recording, and a run longer than `gmacs--actions-run-timeout'
seconds.
Following a link to a file on another machine outside Advanced mode is
\"advanced-only\"; malformed ARGS are \"internal\"."
  (let ((result (gmacs-safely (format "invoking %s" command)
                  (gmacs--actions-invoke buffer command args pos))))
    (if (gmacs-result-ok-p result)
        (gmacs-result-value result)
      result)))


;;;; Following links
;;
;; A contract gap, filled here.  API.org section 8.8 has the browser turn
;; a click on a `.gmacs-span--link' into an `invoke' of
;; "gmacs-follow-link" "with the link as its argument", but section 10
;; assigns that command to no module.  It lives in this file because it
;; is reached only through `gmacs-actions-invoke'.  Its argument shape
;; follows section 7.2's `invoke' message: "args" is the one-element
;; array [LINK], LINK being the span's :link string, and "pos" is the
;; span's position, which `gmacs-actions-invoke' moves point to first.
;;
;; A link is text the buffer supplied, and a page of fetched HTML or a
;; chat transcript can put any text there.  So the command opens and
;; never runs: a file inside Emacs, a place in a buffer, or an http/https
;; address through `browse-url'.  It does not push buttons or hand the
;; link to Org's dispatcher, because either can evaluate elisp or start
;; a program (elisp:, shell:, a button's action); every other scheme is
;; refused with a `user-error', in Beginner and Advanced mode alike.

(defun gmacs--actions-link-target (link)
  "Return LINK without Org brackets, description or surrounding blanks."
  (let ((text (string-trim link)))
    (if (string-match "\\`\\[\\[\\(\\(?:.\\|\n\\)*?\\)\\(?:\\]\\[\\|\\]\\]\\)" text)
        (string-trim (match-string 1 text))
      text)))

(defun gmacs--actions-link-parts (link)
  "Return (TYPE . PATH) for LINK.
TYPE is the downcased Org link type or URL scheme, or nil when LINK has
none, as a plain file name or an Org heading link has none; PATH is the
rest."
  (let ((target (gmacs--actions-link-target link)))
    (if (string-match "\\`\\([[:alpha:]][[:alnum:]+.-]*\\):\\(\\(?:.\\|\n\\)*\\)\\'"
                      target)
        (cons (downcase (match-string 1 target)) (match-string 2 target))
      (cons nil target))))

(defun gmacs--actions-link-file-name-p (path)
  "Return non-nil when PATH, a link with no scheme, is written as a file name."
  (or (file-name-absolute-p path)
      (string-match-p "\\`\\.\\.?/" path)))

(defun gmacs--actions-link-file (type path)
  "Return (FILE . SEARCH) when a link of TYPE to PATH names a file, else nil.
FILE is the file name as written, without a file: URL's slashes; SEARCH
is the Org search option after \"::\", or nil.  A file: URL naming
another host yields nil."
  (when (or (member type gmacs--actions-file-link-types)
            (and (null type) (gmacs--actions-link-file-name-p path)))
    (let ((name (cond ((null type) path)
                      ((string-match "\\`//\\(?:localhost\\)?/" path)
                       (substring path (1- (match-end 0))))
                      ((string-prefix-p "//" path) nil)
                      (t path))))
      (when (and name (not (string-empty-p name)))
        (if (string-match "::\\(\\(?:.\\|\n\\)*\\)\\'" name)
            (cons (substring name 0 (match-beginning 0)) (match-string 1 name))
          (cons name nil))))))

(defun gmacs--actions-remote-file-p (file)
  "Return non-nil when FILE names a file on another machine.
A file on the machine the current buffer's own `default-directory' is
on does not count: that connection is already open.  Only the name is
examined, no connection is made; when even that fails, FILE counts as
remote."
  (condition-case nil
      (let ((remote (or (file-remote-p file)
                        (and (not (file-name-absolute-p file))
                             (file-remote-p default-directory)))))
        (and remote (not (equal remote (file-remote-p default-directory)))))
    (error t)))

(defun gmacs--actions-link-refusal (link)
  "Return why following LINK needs Advanced mode, or nil.
Only a link to a file on another machine does: visiting it opens a
connection.  The name is checked as written and without its search
option, since a TRAMP name such as /sudo::/etc contains \"::\" too.
Does not consult the mode itself."
  (pcase-let* ((`(,type . ,path) (gmacs--actions-link-parts link))
               (file (gmacs--actions-link-file type path))
               (whole (and file (if type
                                    (replace-regexp-in-string "\\`//" "" path)
                                  path))))
    (and file
         (seq-some #'gmacs--actions-remote-file-p
                   (delete-dups (list whole (car file))))
         "Links to files on other machines can only be followed in Advanced mode.")))

(defun gmacs--actions-link-search (search)
  "Move point to what SEARCH, an Org search option, names in this buffer.
A number is a line.  In an Org buffer anything else is searched for as
Org does (a heading, a custom id, a target, then text) without ever
offering to create it; elsewhere it is searched for as plain text.
Signals a `user-error' when nothing matches."
  (let ((origin (point))
        (search (string-trim search)))
    (cond
     ((string-empty-p search) nil)
     ((string-match-p "\\`[0-9]+\\'" search)
      (goto-char (point-min))
      (forward-line (1- (max 1 (string-to-number search)))))
     ((and (derived-mode-p 'org-mode) (fboundp 'org-link-search))
      (let ((org-link-search-must-match-exact-headline nil))
        (condition-case nil
            (org-link-search search nil t)
          (error (goto-char origin)
                 (user-error "Nothing here matches the link %s" search)))))
     (t
      (goto-char (point-min))
      (unless (search-forward (string-remove-prefix "*" search) nil t)
        (goto-char origin)
        (user-error "Nothing here matches the link %s" search))
      (goto-char (match-beginning 0))))
    (point)))

(defun gmacs--actions-open-file (file search)
  "Visit FILE inside Emacs, go to SEARCH in it when non-nil, and show it.
FILE is taken relative to the current buffer's directory and must
exist; a file: URL's percent escapes are decoded when the name as
written names nothing.  File-local variables that are not known safe
are ignored rather than asked about, and none is evaluated.  Returns
the file's buffer."
  (let* ((literal (expand-file-name file))
         (path (cond ((file-exists-p literal) literal)
                     ((file-exists-p (expand-file-name (url-unhex-string file)))
                      (expand-file-name (url-unhex-string file)))
                     (t (user-error "There is no file called %s" file))))
         (buffer (let ((enable-local-variables :safe)
                       (enable-local-eval nil))
                   (find-file-noselect path))))
    (unless (bufferp buffer)
      (user-error "Gmacs could not open %s" file))
    (when search
      (with-current-buffer buffer
        (let ((place (save-excursion (gmacs--actions-link-search search))))
          (goto-char place)
          (dolist (window (get-buffer-window-list buffer nil t))
            (set-window-point window place)))))
    (condition-case nil (display-buffer buffer) (error nil))
    buffer))

(defun gmacs--actions-open-id (id)
  "Go to the Org entry whose ID property is ID, and return its buffer.
Only when Org's id support is already available; nothing is created."
  (let ((place (and (derived-mode-p 'org-mode)
                    (require 'org-id nil t)
                    (fboundp 'org-id-find)
                    (not (string-empty-p (string-trim id)))
                    (condition-case nil
                        (org-id-find (string-trim id))
                      (error nil)))))
    (unless (and (consp place) (stringp (car place)) (integerp (cdr place)))
      (user-error "Gmacs cannot find the entry that link points to"))
    (let ((buffer (gmacs--actions-open-file (car place) nil)))
      (with-current-buffer buffer
        (goto-char (max (point-min) (min (point-max) (cdr place)))))
      buffer)))

(defun gmacs-follow-link (link)
  "Follow LINK, the target of a link clicked in the Gmacs browser.
The browser's `.gmacs-span--link' gesture invokes this command with the
span's :link as its one argument and the span's position as the
invocation's pos (API.org sections 7.2 and 8.8), so point is already on
the clicked text.

LINK is opened, never run.  An http or https address goes to
`browse-url'.  A file -- a file: or file+emacs: link, an absolute name,
or one starting with ./ or ../ -- is visited inside Emacs, at the line
or place its \"::\" search option names; the file must exist, and one on
another machine is opened only in Advanced mode.  In an Org buffer an
id: link and a link with no scheme go to the entry, heading, custom id
or target they name.  Everything else is refused with a `user-error',
in every mode: elisp:, shell: and the other Org link types that run
code, mailto:, and any scheme not listed here.  Buttons are not pushed
and Org's own link dispatcher is not used, since both can run code.

Returns the buffer the link led to, or what `browse-url' returned."
  (interactive (list (read-string "Link: ")))
  (unless (and (stringp link)
               (not (string-empty-p (string-trim link)))
               (<= (length link) gmacs--actions-link-max))
    (user-error "That link is empty or too long to follow"))
  (pcase-let* ((link (gmacs--actions-link-target (substring-no-properties link)))
               (`(,type . ,path) (gmacs--actions-link-parts link))
               (file (gmacs--actions-link-file type path)))
    (cond
     ((string-empty-p link)
      (user-error "That link is empty or too long to follow"))
     ((member type '("http" "https"))
      (unless (string-match-p "\\`https?://[^[:space:][:cntrl:]]+\\'" link)
        (user-error "That web address cannot be opened"))
      (browse-url link))
     (file
      (unless (gmacs--actions-advanced-p)
        (let ((refusal (gmacs--actions-link-refusal link)))
          (when refusal (user-error "%s" refusal))))
      (gmacs--actions-open-file (car file) (cdr file)))
     ((and type (member type gmacs--actions-file-link-types))
      (user-error "That file link cannot be opened"))
     ((equal type "id")
      (gmacs--actions-open-id path))
     (type
      (user-error "Gmacs does not open %s: links" type))
     ((derived-mode-p 'org-mode)
      (gmacs--actions-link-search link)
      (current-buffer))
     (t (user-error "Gmacs does not know how to open that link")))))


;;;; Registration

(dolist (entry gmacs--actions-default-curation)
  (gmacs-actions-register-curated (car entry) (cdr entry)))

;; Inert unless `gmacs--actions-invoking' is set.  Installed globally,
;; not let-bound around each invocation: a let-binding would discard any
;; change the invoked command itself makes to the hook, as a minor mode
;; that adds to it does.
(add-hook 'minibuffer-setup-hook #'gmacs--actions-prompt-guard)

;; See `gmacs--actions-record-extraction' for why this advice exists.
(when (fboundp 'gmacs-extraction)
  (advice-add 'gmacs-extraction :filter-return
              #'gmacs--actions-record-extraction))

(defun gmacs-actions-unload-function ()
  "Remove what loading gmacs-actions.el added outside its own definitions.
Called by `unload-feature'.  Returns nil so the standard unloading
proceeds."
  (advice-remove 'gmacs-extraction #'gmacs--actions-record-extraction)
  (remove-hook 'minibuffer-setup-hook #'gmacs--actions-prompt-guard)
  nil)

(provide 'gmacs-actions)

;;; gmacs-actions.el ends here
