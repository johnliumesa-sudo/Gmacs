;;; gmacs-settings.el --- Customization, persistence and Beginner/Advanced mode for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>
;; Maintainer: John Liu <John.Liu@mesaaz.gov>
;; URL: https://github.com/johnliumesa-sudo/Gmacs

;; This file is part of Gmacs.

;;; Commentary:

;; Every `defcustom' in Gmacs lives in this file and nowhere else
;; (API.org sections 3.1 and 11.2).  Other modules read these variables;
;; none of them defines one.
;;
;; The file has four jobs:
;;
;; - Define the options, each exactly once, with a precise `:type'.  A
;;   numeric option's type states the range Gmacs enforces, so Customize,
;;   `setopt' and the validation below all agree.
;;
;; - Persist them safely.  DESIGN.org section 8 records why this is
;;   mandatory rather than polite: on the target machine `custom-file' is
;;   unset, so a bare `customize-save-variable' writes into a 2200-line
;;   init.el, and Custom has done exactly that there before.  Every save
;;   therefore let-binds `custom-file' to `gmacs-custom-file' (API.org
;;   section 11.11).  On top of that mandated binding this file adds the
;;   guards a save from inside a daemon needs: it refuses a
;;   `gmacs-custom-file' that resolves to the user's init file or early
;;   init file, it never lets Custom copy foreign customizations into a
;;   Gmacs-only file, it re-reads the file before each save so that one
;;   daemon never erases what another daemon saved into the same file, it
;;   refuses to rewrite a file that did not load, does not read as Lisp or
;;   is not UTF-8, and it removes every way the save could stop and ask a
;;   question (lock files, stale buffers, a missing directory, file local
;;   variables, the choice of encoding), and turns any question left into
;;   an error, because a prompt inside the daemon wedges the single thread
;;   every Gmacs client shares.
;;
;;   A user who deliberately points `gmacs-custom-file' at their own
;;   `custom-file' gets an ordinary Custom save into it: that file is
;;   Custom's to rewrite in full, so nothing is hidden from Custom then,
;;   and the user's other saved options stay in it.
;;
;; - Describe the options the GUI may change.  `gmacs-settings-schema' is
;;   the allowlist the `set-setting' message is checked against; a setting
;;   absent from it cannot be changed over the wire whatever its
;;   `defcustom' says.  Options that would weaken the transport's security
;;   (`gmacs-hello-timeout', `gmacs-http-max-header-bytes'), redirect where
;;   Gmacs reads and writes elisp (`gmacs-custom-file'), change id stability
;;   (`gmacs-id-max-length') or are not scalar (the regexp lists and the
;;   extractor overrides) are deliberately absent.
;;
;; - Answer the Beginner/Advanced question, through
;;   `gmacs-settings-advanced-p', for the evaluator gate and the
;;   `ready'/bootstrap payloads.
;;
;; Every value that reaches `gmacs-settings-set' or `gmacs-settings-save'
;; is validated against the option's specification first, and a value
;; found invalid when `gmacs-settings-load' runs -- loaded from
;; `gmacs-custom-file' or set by the init file outside the range its
;; `:type' states -- is reset to the option's standard value, logged, and
;; dropped from the file at the next save.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gmacs-core)

;; The `gmacs' group these options belong to is defined by gmacs.el alone
;; (API.org sections 1 and 10.1).  This file declares no group of its
;; own: `:group' only records membership, so the options below load
;; cleanly when this file is loaded on its own, and the group gains its
;; documentation when gmacs.el defines it.

;;;; Specifications
;;
;; One entry per option defined below, and nothing else.  The keys are:
;;
;;   :check    how a value is validated and normalised, see
;;             `gmacs--settings-normalize'.
;;   :wire     non-nil when the option is in `gmacs-settings-schema' and may
;;             therefore be changed over the wire.
;;   :label    plain-English label for the settings panel.
;;   :type     the settings-panel control: "boolean", "choice", "integer",
;;             "number" or "string".
;;   :choices  for "choice", the allowed symbols in display order.
;;   :advanced non-nil when the setting is shown only in Advanced mode.

(defconst gmacs--settings-specs
  '((gmacs-advanced-mode
     :check (boolean)
     :wire t :label "Advanced mode" :type "boolean" :advanced nil)
    (gmacs-theme
     :check (choice auto light dark)
     :wire t :label "Theme" :type "choice" :choices (auto light dark)
     :advanced nil)
    (gmacs-export-directory
     :check (directory)
     :wire t :label "Export folder" :type "string" :advanced nil)
    (gmacs-confirm-destructive
     :check (boolean)
     :wire t :label "Confirm destructive actions" :type "boolean"
     :advanced t)
    (gmacs-debug
     :check (boolean)
     :wire t :label "Debug logging" :type "boolean" :advanced t)
    (gmacs-render-idle
     :check (number 0.01 5.0)
     :wire t :label "Refresh delay (seconds)" :type "number" :advanced t)
    (gmacs-render-margin
     :check (integer 0 1000000)
     :wire t :label "Render margin (characters)" :type "integer"
     :advanced t)
    (gmacs-render-span
     :check (integer 1000 10000000)
     :wire t :label "Render span for hidden buffers (characters)"
     :type "integer" :advanced t)
    (gmacs-patch-max-ops
     :check (integer 0 100000)
     :wire t :label "Largest incremental update" :type "integer"
     :advanced t)
    (gmacs-fontify-timeout
     :check (number 0.01 30.0)
     :wire t :label "Highlighting time limit (seconds)" :type "number"
     :advanced t)
    (gmacs-imenu-timeout
     :check (number 0.01 30.0)
     :wire t :label "Outline index time limit (seconds)" :type "number"
     :advanced t)
    (gmacs-palette-max-results
     :check (integer 1 10000)
     :wire t :label "Command palette size" :type "integer" :advanced t)
    (gmacs-vcs-git-timeout
     :check (number 0.1 120.0)
     :wire t :label "Git time limit (seconds)" :type "number" :advanced t)
    ;; Not changeable over the wire; see the Commentary.
    (gmacs-custom-file      :check (file))
    (gmacs-extractor-overrides :check (overrides))
    (gmacs-id-max-length    :check (integer 24 4096))
    (gmacs-hello-timeout    :check (number 0.1 300.0))
    (gmacs-http-max-header-bytes :check (integer 1024 1048576))
    (gmacs-hidden-buffer-regexps :check (regexps))
    (gmacs-actions-exclude-regexps :check (regexps)))
  "Validation and presentation data for every Gmacs option.
Each element is (SYMBOL . PLIST); see the comment above the definition
for the keys.  Order is the order of the settings panel.")

(defun gmacs--settings-spec (symbol)
  "Return the specification plist of the Gmacs option SYMBOL, or nil."
  (and (symbolp symbol) (cdr (assq symbol gmacs--settings-specs))))

(defun gmacs--settings-require-option (symbol)
  "Return the specification of SYMBOL, or signal `gmacs-error'.
SYMBOL must be one of the options defined in this file."
  (or (gmacs--settings-spec symbol)
      (gmacs-error "Gmacs: %S is not a Gmacs setting" symbol)))

(defun gmacs--settings-custom-type (symbol)
  "Return the Custom `:type' of the numeric option SYMBOL.
The type states the range of SYMBOL's `:check', so Customize and
`setopt' enforce the same limits as `gmacs-settings-set' and the
validation of loaded values, instead of accepting a value that Gmacs
then resets."
  (let* ((check (plist-get (gmacs--settings-spec symbol) :check))
         (integer (eq (car check) 'integer))
         (range (format "%s to %s" (nth 1 check) (nth 2 check))))
    (unless (memq (car check) '(integer number))
      (error "Gmacs: %S is not a numeric option" symbol))
    `(,(if integer 'integer 'number)
      :tag ,(format "%s, %s" (if integer "Whole number" "Number") range)
      :type-error ,(format "This field should contain a %s from %s"
                           (if integer "whole number" "number") range)
      :match-alternatives
      (,(lambda (value)
          (and (if integer (integerp value) (numberp value))
               (gmacs--settings-acceptable-p symbol value)))))))

;;;; Persistence

(defcustom gmacs-custom-file
  (expand-file-name "gmacs-settings.el" user-emacs-directory)
  "File where Gmacs saves the settings you change from the browser.
Gmacs never writes your settings into your init file.  Every save binds
`custom-file' to this file, and Gmacs refuses to save when it names your
init file.  It may name your own `custom-file', in which case Gmacs
settings are saved there alongside your other customizations.  It is
loaded by `gmacs-start'.

This option cannot be changed from the browser.  Set it in your init
file, before Gmacs starts, if you want the settings somewhere else."
  :type 'file
  :group 'gmacs)

;;;; Presentation

(defcustom gmacs-advanced-mode nil
  "Show the advanced tools as well as the beginner ones.
Advanced mode adds real command names, the full keymap, an Emacs Lisp
evaluator, the extractor override picker and the view-model inspector.
It only ever adds; it never moves or removes anything Beginner mode
shows."
  :type 'boolean
  :group 'gmacs)

(defcustom gmacs-theme 'auto
  "Colour theme of the Gmacs window.
Auto follows the light or dark appearance of your system; light and
dark always use that appearance."
  :type '(choice (const :tag "Follow the system" auto)
                 (const :tag "Light" light)
                 (const :tag "Dark" dark))
  :group 'gmacs)

(defcustom gmacs-confirm-destructive t
  "Ask for confirmation before running an action that deletes or discards.
When off, destructive actions run as soon as they are clicked."
  :type 'boolean
  :group 'gmacs)

(defcustom gmacs-export-directory "~/Downloads"
  "Folder where exported files are written.
The folder is created when it does not exist.  An existing file is never
overwritten; a numbered name is chosen instead."
  :type 'directory
  :group 'gmacs)

;;;; Extraction

(defcustom gmacs-extractor-overrides nil
  "Extractors forced for some buffers, ahead of automatic selection.
Each element is (MATCHER . EXTRACTOR).  MATCHER is either a major-mode
symbol, matched with `derived-mode-p', or a string, matched as a regexp
against the buffer name.  EXTRACTOR is the name of a registered
extractor, such as `gmacs-extractor-procedural'.  The first matching
element wins.  An element naming an extractor that is not registered is
ignored and logged.  The buffer-local `gmacs-buffer-extractor' takes
precedence over this option."
  :type '(repeat (cons :tag "Override"
                       (choice :tag "Buffers"
                               (symbol :tag "Major mode")
                               (regexp :tag "Buffer name regexp"))
                       (symbol :tag "Extractor")))
  :group 'gmacs)

(defcustom gmacs-render-margin 4000
  "Characters rendered beyond each edge of the visible window.
The view model only ever covers the visible part of a buffer plus this
margin, so that large buffers stay fast.  From 0 to 1000000."
  :type (gmacs--settings-custom-type 'gmacs-render-margin)
  :group 'gmacs)

(defcustom gmacs-render-span 40000
  "Characters rendered for a buffer that is not shown in any window.
Rendering starts at the beginning of the buffer and covers at most this
many characters, from 1000 to 10000000."
  :type (gmacs--settings-custom-type 'gmacs-render-span)
  :group 'gmacs)

(defcustom gmacs-render-idle 0.08
  "Seconds of idle time after a change before open views are refreshed.
Changes made within this time are rendered together.  From 0.01 to 5
seconds."
  :type (gmacs--settings-custom-type 'gmacs-render-idle)
  :group 'gmacs)

(defcustom gmacs-patch-max-ops 200
  "Largest number of changes sent as an update rather than a full redraw.
When more parts of a view changed than this, the whole view is sent.
From 0 to 100000."
  :type (gmacs--settings-custom-type 'gmacs-patch-max-ops)
  :group 'gmacs)

(defcustom gmacs-fontify-timeout 1.0
  "Seconds Gmacs waits for syntax highlighting before rendering anyway.
Highlighting that takes longer is skipped for that render, so a slow mode
can never freeze Emacs.  From 0.01 to 30 seconds."
  :type (gmacs--settings-custom-type 'gmacs-fontify-timeout)
  :group 'gmacs)

(defcustom gmacs-imenu-timeout 0.5
  "Seconds Gmacs waits for a buffer's outline index before giving up.
Past this, the outline is built another way, so a slow index can never
freeze Emacs.  From 0.01 to 30 seconds."
  :type (gmacs--settings-custom-type 'gmacs-imenu-timeout)
  :group 'gmacs)

(defcustom gmacs-id-max-length 96
  "Longest view-model node id before it is replaced by a stable hash.
Changing it changes node ids, so it cannot be changed from the browser.
From 24 to 4096."
  :type (gmacs--settings-custom-type 'gmacs-id-max-length)
  :group 'gmacs)

;;;; Transport

(defcustom gmacs-hello-timeout 5.0
  "Seconds a new browser connection has to authenticate.
A connection that has not sent a valid `hello' message within this time
is closed.  This is a security control, so it cannot be changed from the
browser.  From 0.1 to 300 seconds."
  :type (gmacs--settings-custom-type 'gmacs-hello-timeout)
  :group 'gmacs)

(defcustom gmacs-http-max-header-bytes 8192
  "Largest HTTP request header block Gmacs accepts, in bytes.
Larger requests are refused with status 431.  This is a security control,
so it cannot be changed from the browser.  From 1024 to 1048576."
  :type (gmacs--settings-custom-type 'gmacs-http-max-header-bytes)
  :group 'gmacs)

;;;; Buffers and actions

(defcustom gmacs-hidden-buffer-regexps
  '("\\` " "\\`\\*Minibuf" "\\`\\*Echo Area")
  "Regexps matching buffer names that Gmacs never lists.
A buffer whose name matches any of them is left out of the sidebar."
  :type '(repeat regexp)
  :group 'gmacs)

(defcustom gmacs-actions-exclude-regexps
  '("\\`mouse-" "\\`mwheel-" "\\`scroll-bar-")
  "Regexps matching command names that Gmacs never offers as actions.
A command whose name matches any of them is left out of the action bar
and the command palette."
  :type '(repeat regexp)
  :group 'gmacs)

(defcustom gmacs-palette-max-results 200
  "Largest number of commands the command palette shows at once.
From 1 to 10000."
  :type (gmacs--settings-custom-type 'gmacs-palette-max-results)
  :group 'gmacs)

;;;; Version control

(defcustom gmacs-vcs-git-timeout 5.0
  "Seconds Gmacs waits for a git command before giving up.
Charts that need git history are left out when git is slower than this.
From 0.1 to 120 seconds."
  :type (gmacs--settings-custom-type 'gmacs-vcs-git-timeout)
  :group 'gmacs)

;;;; Diagnostics

(defcustom gmacs-debug nil
  "Write detailed diagnostic messages to the Gmacs log.
The log is kept in a hidden Emacs buffer named \" *gmacs-log*\"."
  :type 'boolean
  :group 'gmacs)

;;;; Validation

(defconst gmacs--settings-max-path-length 4096
  "Longest file or directory name accepted for a path setting.")

(defun gmacs--settings-invalid (symbol value why)
  "Signal `gmacs-error' saying VALUE is not valid for SYMBOL because WHY."
  (gmacs-error "Gmacs: invalid value for %s: %s (got %s)"
               symbol why
               (let ((print-length 5) (print-level 2))
                 (truncate-string-to-width (format "%S" value) 80 nil nil
                                           "..."))))

(defun gmacs--settings-valid-regexp-p (string)
  "Return non-nil when STRING is a string that compiles as a regexp."
  (and (stringp string)
       (condition-case nil
           (progn (string-match-p string "") t)
         (invalid-regexp nil))))

(defun gmacs--settings-path (symbol value)
  "Return VALUE normalised as a path for SYMBOL, or signal `gmacs-error'.
VALUE must be a non-empty absolute file name, possibly starting with
\"~\", with no control characters."
  (unless (stringp value)
    (gmacs--settings-invalid symbol value "a file name string is required"))
  (let ((path (string-trim (substring-no-properties value))))
    (cond
     ((string-empty-p path)
      (gmacs--settings-invalid symbol value "the name is empty"))
     ((> (length path) gmacs--settings-max-path-length)
      (gmacs--settings-invalid symbol value "the name is too long"))
     ((string-match-p "[[:cntrl:]]" path)
      (gmacs--settings-invalid symbol value
                               "the name contains control characters"))
     ((not (file-name-absolute-p path))
      (gmacs--settings-invalid
       symbol value "the name must be absolute or start with ~"))
     (t path))))

(defun gmacs--settings-number (symbol value min max integer)
  "Return VALUE as a number for SYMBOL within MIN..MAX, or signal.
When INTEGER is non-nil the result is an integer; a float with no
fractional part, which is how a browser may send a whole number, is
accepted and truncated."
  (let ((number
         (cond
          ((integerp value) value)
          ;; Checked before anything else touches the value: `truncate'
          ;; signals `overflow-error' on an infinity, and a NaN compares
          ;; false against everything.  JSON cannot carry either, but
          ;; `string-to-number' makes one from "1e400".
          ((and (floatp value)
                (or (isnan value) (memql value '(1.0e+INF -1.0e+INF))))
           (gmacs--settings-invalid symbol value "a finite number is required"))
          ((floatp value)
           (if integer
               (if (= value (ffloor value))
                   (truncate value)
                 (gmacs--settings-invalid symbol value
                                          "a whole number is required"))
             value))
          (t (gmacs--settings-invalid
              symbol value
              (if integer "a whole number is required"
                "a number is required"))))))
    (unless (and (<= min number) (<= number max))
      (gmacs--settings-invalid symbol value
                               (format "it must be between %s and %s"
                                       min max)))
    number))

(defun gmacs--settings-normalize (symbol value)
  "Return VALUE validated and normalised for the Gmacs option SYMBOL.
Signal `gmacs-error' when SYMBOL is not a Gmacs option or VALUE is not
acceptable for it.  Normalisation is what lets values decoded from JSON
arrive here unchanged: `:false' and `:null' are nil for a boolean, a
string naming a choice is that choice's symbol, and a whole float is an
integer for an integer option."
  (let* ((spec (gmacs--settings-require-option symbol))
         (check (plist-get spec :check))
         (kind (car check))
         (args (cdr check)))
    (pcase kind
      ('boolean
       (cond ((memq value '(nil :false :null)) nil)
             ((eq value t) t)
             (t (gmacs--settings-invalid symbol value
                                         "true or false is required"))))
      ('choice
       (let ((choice (cond ((stringp value)
                            (intern-soft (substring-no-properties value)))
                           ((symbolp value) value))))
         (if (and choice (memq choice args))
             choice
           (gmacs--settings-invalid
            symbol value
            (format "it must be one of %s"
                    (mapconcat #'symbol-name args ", "))))))
      ('integer (gmacs--settings-number symbol value
                                        (nth 0 args) (nth 1 args) t))
      ('number (float (gmacs--settings-number symbol value
                                              (nth 0 args) (nth 1 args)
                                              nil)))
      ('directory (gmacs--settings-path symbol value))
      ('file
       (let ((path (gmacs--settings-path symbol value)))
         (when (directory-name-p path)
           (gmacs--settings-invalid symbol value "a file name is required"))
         path))
      ('regexps
       (unless (and (proper-list-p value)
                    (cl-every #'gmacs--settings-valid-regexp-p value))
         (gmacs--settings-invalid symbol value
                                  "a list of valid regexps is required"))
       (mapcar #'substring-no-properties value))
      ('overrides
       (unless (and (proper-list-p value)
                    (cl-every
                     (lambda (entry)
                       (and (consp entry)
                            (let ((matcher (car entry))
                                  (extractor (cdr entry)))
                              (and (or (and matcher (symbolp matcher))
                                       (gmacs--settings-valid-regexp-p
                                        matcher))
                                   extractor (symbolp extractor)))))
                     value))
         (gmacs--settings-invalid
          symbol value
          "a list of (MODE-OR-REGEXP . EXTRACTOR) pairs is required"))
       value)
      (_ (gmacs-error "Gmacs: no validator for %S" symbol)))))

(defun gmacs--settings-acceptable-p (symbol value)
  "Return non-nil when VALUE passes the validation of the option SYMBOL."
  (condition-case nil
      (progn (gmacs--settings-normalize symbol value) t)
    (error nil)))

(defun gmacs--settings-standard-value (symbol)
  "Return the standard (default) value of the option SYMBOL."
  (let ((standard (get symbol 'standard-value)))
    (and standard (eval (car standard) t))))

;;;; Setting

(defvar gmacs--settings-session-values nil
  "Alist of (SYMBOL . VALUE) set with `gmacs-settings-set' and not saved.
Re-applied after `gmacs-settings-load', so that loading the saved file
does not silently undo a change made for this session only.")

(defvar gmacs--settings-load-state nil
  "What the last `gmacs-settings-load' found, or nil before the first one.
A plist (:file FILE :ok OK :stamp STAMP :error MESSAGE).  FILE is the
value `gmacs-custom-file' had.  OK is non-nil when the file loaded
cleanly or did not exist.  STAMP is `gmacs--settings-stamp' of FILE at
that time, and MESSAGE says why the load failed when OK is nil.")

(defun gmacs--settings-apply (symbol value)
  "Set the option SYMBOL to VALUE through its Custom setter."
  (funcall (or (get symbol 'custom-set) #'set-default) symbol value))

(defun gmacs-settings-get (symbol)
  "Return the current value of the Gmacs option SYMBOL.
Signal `gmacs-error' when SYMBOL is not a Gmacs option."
  (gmacs--settings-require-option symbol)
  (default-value symbol))

(defun gmacs-settings-set (symbol value)
  "Set the Gmacs option SYMBOL to VALUE for this session only.
VALUE is validated and normalised first (see `gmacs--settings-normalize');
signal `gmacs-error' when it is unacceptable, when SYMBOL is not a Gmacs
option, or when SYMBOL is `gmacs-custom-file', which only the init file
may set.  The option's Custom setter is used and Customize shows it as
set for the current session.  Nothing is written to disk.  Return the
value set."
  (when (eq symbol 'gmacs-custom-file)
    (gmacs-error "Gmacs: gmacs-custom-file can only be set in your init file"))
  (let ((value (gmacs--settings-normalize symbol value)))
    (gmacs--settings-apply symbol value)
    (put symbol 'customized-value (list (custom-quote value)))
    (setf (alist-get symbol gmacs--settings-session-values) value)
    value))

;;;; Saving

(defconst gmacs--settings-max-file-bytes (* 16 1024 1024)
  "Largest settings file Gmacs reads before saving into it, in bytes.")

(defconst gmacs--settings-utf-8-codings
  '(undecided prefer-utf-8 us-ascii utf-8 utf-8-emacs utf-8-auto
              utf-8-with-signature)
  "Base coding systems of a settings file that a UTF-8 save keeps intact.")

(defun gmacs--settings-truename (file)
  "Return the true name of FILE, or nil when FILE is not a usable name."
  (and (stringp file)
       (not (string-empty-p file))
       (condition-case nil
           (file-truename (expand-file-name file))
         (error nil))))

(defun gmacs--settings-same-file-p (file other)
  "Return non-nil when FILE and OTHER name the same existing or new file.
Either may be nil or not a string, in which case the answer is nil.
Two existing files are compared by identity, so a hard link or a name
differing only in case on a case-insensitive file system (the macOS
default) is the same file; for a file that does not exist yet, true
names are compared ignoring case where the file system ignores case."
  (let ((a (gmacs--settings-truename file))
        (b (gmacs--settings-truename other)))
    (and a b
         (or (string= a b)
             (condition-case nil
                 (and (file-exists-p a) (file-exists-p b)
                      (file-equal-p a b))
               (error nil))
             (and (string-equal-ignore-case a b)
                  (condition-case nil
                      (file-name-case-insensitive-p a)
                    (error nil)))))))

(defun gmacs--settings-check-target (file)
  "Return the absolute name of FILE if Gmacs may load or save it.
Signal `gmacs-error' when FILE is not an acceptable `gmacs-custom-file':
not a file name, a directory, or the same file as the user's init file
or early init file.  A Custom save rewrites the whole Custom block of
the file it targets, and writing into the init file is exactly what
DESIGN.org section 8 forbids."
  (let* ((path (gmacs--settings-normalize 'gmacs-custom-file file))
         (absolute (expand-file-name path)))
    (when (file-directory-p absolute)
      (gmacs-error "Gmacs: gmacs-custom-file %s is a directory" absolute))
    (dolist (protected (list (and (boundp 'user-init-file) user-init-file)
                             (and (boundp 'early-init-file) early-init-file)))
      (when (gmacs--settings-same-file-p absolute protected)
        (gmacs-error
         "Gmacs: gmacs-custom-file %s is your init file; Gmacs will not \
write there.  Set gmacs-custom-file to a file of its own"
         absolute)))
    absolute))

(defun gmacs--settings-shared-p (target)
  "Return non-nil when TARGET is also the user's own `custom-file'.
Custom owns that file in full, so a save into it must keep the user's
other saved customizations rather than hide them."
  (and (boundp 'custom-file)
       (gmacs--settings-same-file-p target custom-file)))

(defun gmacs--settings-stamp (file)
  "Return (MODTIME SIZE) of FILE, or nil when it does not exist."
  (condition-case nil
      (let ((attributes (file-attributes (expand-file-name file))))
        (and attributes
             (list (file-attribute-modification-time attributes)
                   (file-attribute-size attributes))))
    (error nil)))

(defun gmacs--settings-read-file (file)
  "Read the settings FILE as data, without evaluating any of it.
Return a plist (:coding CODING :entries ENTRIES).  CODING is the coding
system FILE was decoded with, nil when FILE does not exist.  ENTRIES
lists, in file order, every (SYMBOL EXP [NOW [REQUEST [COMMENT]]])
element of every `custom-set-variables' form in FILE.

Signal `gmacs-error' when FILE is too large or is not a sequence of
complete Lisp forms: Custom rewrites such a file by reading it with the
same reader, and would mangle or duplicate what it cannot read."
  (if (not (file-exists-p file))
      (list :coding nil :entries nil)
    (let ((size (file-attribute-size (file-attributes file))))
      (when (and size (> size gmacs--settings-max-file-bytes))
        (gmacs-error "Gmacs: the settings file %s is too large (%d bytes)"
                     file size)))
    (with-temp-buffer
      (let ((coding-system-for-read nil))
        (insert-file-contents file))
      (let ((coding last-coding-system-used)
            (entries nil))
        (set-syntax-table emacs-lisp-mode-syntax-table)
        (goto-char (point-min))
        (condition-case err
            (while (progn (forward-comment (buffer-size)) (not (eobp)))
              (let ((form (read (current-buffer))))
                (when (eq (car-safe form) 'custom-set-variables)
                  (dolist (argument (cdr-safe form))
                    (let ((element (and (eq (car-safe argument) 'quote)
                                        (car-safe (cdr argument)))))
                      (when (and (consp element) (car element)
                                 (symbolp (car element))
                                 (consp (cdr element)))
                        (push element entries)))))))
          (error
           (gmacs-error
            "Gmacs: the settings file %s cannot be read (%s); fix or remove \
it.  Gmacs will not rewrite it"
            file (error-message-string err))))
        (list :coding coding :entries (nreverse entries))))))

(defun gmacs--settings-constant (form)
  "Return (VALUE) when FORM is a constant evaluating to VALUE, else nil.
FORM is the value expression of a `custom-set-variables' element.  Custom
writes a quoted value or a self-evaluating atom; anything else is code,
which only `load' may evaluate."
  (cond
   ((eq (car-safe form) 'quote)
    (and (consp (cdr form)) (null (cddr form)) (list (cadr form))))
   ((or (memq form '(nil t)) (keywordp form) (numberp form) (stringp form)
        (vectorp form))
    (list form))))

(defun gmacs--settings-refresh-saved (entries shared)
  "Make Custom's saved state agree with ENTRIES, read from the settings file.
ENTRIES is the :entries of `gmacs--settings-read-file'.  Each Gmacs
option takes its `saved-value' and `saved-variable-comment' from its last
element in ENTRIES, or loses them when it has none; an element whose
constant value fails validation is dropped, as `gmacs-settings-load'
drops it.  When SHARED, the user's other options named in ENTRIES take
their saved state from the file too.  Current values are not touched.

The file is shared by every daemon of the user (DESIGN.org section 11),
and Custom rewrites its whole `custom-set-variables' form from what it
believes is saved.  Refreshing that belief from the file just before
each save is what keeps one daemon's save from erasing what another
daemon saved since this one loaded the file."
  (let ((last (reverse entries)))
    (dolist (spec gmacs--settings-specs)
      (let* ((symbol (car spec))
             (element (assq symbol last))
             (constant (and element
                            (gmacs--settings-constant (nth 1 element)))))
        (if (and element
                 (or (null constant)
                     (gmacs--settings-acceptable-p symbol (car constant))))
            (progn
              (put symbol 'saved-value (list (nth 1 element)))
              (put symbol 'saved-variable-comment (nth 4 element)))
          (when element
            (gmacs-log 'warn "Gmacs: dropping the invalid saved value of %s"
                       symbol))
          (put symbol 'saved-value nil)
          (put symbol 'saved-variable-comment nil))))
    (when shared
      (dolist (element last)
        (let ((symbol (car element)))
          (unless (assq symbol gmacs--settings-specs)
            (put symbol 'saved-value (list (nth 1 element)))
            (put symbol 'saved-variable-comment (nth 4 element))))))))

(defun gmacs--settings-hide-foreign ()
  "Hide every non-Gmacs saved customization from Custom, and undo it later.
Return a list of (SYMBOL PROPERTY VALUE) triples to give back to
`gmacs--settings-restore-foreign'.

`customize-save-variable' rewrites the whole `custom-set-variables',
`custom-set-faces' and `custom-set-icons' forms of the custom file from
every symbol Custom considers saved.  Without this, one Gmacs save would
copy the user's other saved options, faces and icons into
`gmacs-custom-file', and loading that file at the next `gmacs-start'
would then quietly restore stale copies of them over the user's real
configuration."
  (let ((stash nil))
    (mapatoms
     (lambda (symbol)
       (unless (assq symbol gmacs--settings-specs)
         (dolist (property '(saved-value saved-face theme-icon))
           (let ((value (get symbol property)))
             (when value
               (push (list symbol property value) stash)
               (put symbol property nil)))))))
    stash))

(defun gmacs--settings-restore-foreign (stash)
  "Restore the properties recorded in STASH by `gmacs--settings-hide-foreign'."
  (dolist (entry stash)
    (put (nth 0 entry) (nth 1 entry) (nth 2 entry))))

(defun gmacs--settings-prepare-buffer (file)
  "Make sure a buffer visiting FILE cannot make the save ask a question.
Signal `gmacs-error' when such a buffer has unsaved edits, and quietly
revert one whose file changed on disk, or whose visited modification
time is unknown; otherwise Custom would prompt about the conflict from
inside the daemon, where nobody can answer, or save the stale text over
the newer file.  Return the buffer, or nil when none visits FILE."
  (let ((buffer (find-buffer-visiting file)))
    (when buffer
      (with-current-buffer buffer
        (cond
         ((buffer-modified-p)
          (gmacs-error
           "Gmacs: %s has unsaved changes in buffer %s; save or revert it first"
           file (buffer-name)))
         ;; `verify-visited-file-modtime' answers t when the modification
         ;; time is unknown (0), which is the state Custom's own save
         ;; leaves a visiting buffer in.
         ((or (equal (visited-file-modtime) 0)
              (not (verify-visited-file-modtime buffer)))
          (revert-buffer t t t)))))
    buffer))

(defun gmacs--settings-check-coding (file coding)
  "Signal `gmacs-error' unless CODING lets FILE be rewritten as UTF-8.
CODING is how FILE was decoded, nil when it does not exist.  Gmacs saves
in UTF-8; rewriting a file that declares or uses another encoding would
either stop to ask which encoding to use, which wedges the daemon, or
leave a file whose coding cookie no longer matches its bytes."
  (when (and coding
             (not (memq (coding-system-base coding)
                        gmacs--settings-utf-8-codings)))
    (gmacs-error
     "Gmacs: the settings file %s is encoded as %s, not UTF-8; convert it \
to UTF-8 (and remove any coding: cookie) so Gmacs can save into it"
     file (coding-system-base coding))))

(defun gmacs--settings-temp-files (target)
  "Return the precious-save temporary files that exist next to TARGET.
`save-buffer' writes TARGET through a \"TARGET.tmpXXXXXX\" file and leaves
it behind when the write fails."
  (let ((files nil))
    (dolist (name (delete-dups
                   (delq nil (list target
                                   (gmacs--settings-truename target)
                                   (condition-case nil
                                       (file-chase-links target)
                                     (error nil))))))
      (let ((directory (file-name-directory name)))
        (when (file-directory-p directory)
          (setq files
                (append (condition-case nil
                            (directory-files
                             directory t
                             (concat "\\`"
                                     (regexp-quote
                                      (file-name-nondirectory name))
                                     "\\.tmp.+\\'")
                             t)
                          (error nil))
                        files)))))
    (delete-dups files)))

(defun gmacs--settings-cleanup (target buffer temp-files)
  "Undo what a failed save of TARGET left behind.
BUFFER is the buffer that visited TARGET before the save, or nil, and
TEMP-FILES the temporary files that existed before it.  A buffer the
save visited is killed and a temporary file it created is deleted."
  (let ((visiting (find-buffer-visiting target)))
    (when (and visiting (not (eq visiting buffer)))
      (with-current-buffer visiting
        (set-buffer-modified-p nil))
      (let ((kill-buffer-query-functions nil)
            (kill-buffer-hook nil))
        (kill-buffer visiting))))
  (dolist (file (gmacs--settings-temp-files target))
    (unless (member file temp-files)
      (condition-case nil
          (delete-file file)
        (error nil)))))

(defun gmacs--settings-ensure-loaded ()
  "Make sure `gmacs-custom-file' loaded cleanly this session.
Load it when it has not been loaded yet, and again when an earlier load
failed and the file has changed since.  Signal `gmacs-error' when it
still has not loaded cleanly: a save rewrites the file, and rewriting a
file whose settings never reached this session could lose them."
  (let ((state gmacs--settings-load-state))
    (unless (and (equal (plist-get state :file) gmacs-custom-file)
                 (or (plist-get state :ok)
                     (equal (plist-get state :stamp)
                            (gmacs--settings-stamp gmacs-custom-file))))
      (gmacs-settings-load)))
  (let ((state gmacs--settings-load-state))
    (unless (plist-get state :ok)
      (gmacs-error
       "Gmacs: the settings file %s did not load (%s); fix or remove it \
first.  Gmacs will not rewrite it"
       (plist-get state :file) (plist-get state :error)))))

(defun gmacs-settings-save (symbol value)
  "Set the Gmacs option SYMBOL to VALUE and save it in `gmacs-custom-file'.
VALUE is validated and normalised first; signal `gmacs-error' when it is
unacceptable, when SYMBOL is not a Gmacs option, or when SYMBOL is
`gmacs-custom-file' itself, which can only be set from the init file.

The save is `customize-save-variable' with `custom-file' let-bound to
`gmacs-custom-file', which is mandatory (API.org sections 10.7 and
11.11): this user's `custom-file' is unset, so an unbound save would
write into their init file.  In addition, the save refuses a
`gmacs-custom-file' that is the init file, did not load, cannot be read
or is not UTF-8; keeps what other daemons saved into the file since it
was loaded; writes only Gmacs options into a Gmacs-only file (but keeps
everything in a `gmacs-custom-file' that is also the user's own
`custom-file'); and cannot stop to ask a question.  Return VALUE as
normalised."
  (when (eq symbol 'gmacs-custom-file)
    (gmacs-error "Gmacs: gmacs-custom-file can only be set in your init file"))
  (let ((value (gmacs--settings-normalize symbol value)))
    (gmacs--settings-ensure-loaded)
    (let* ((target (gmacs--settings-check-target gmacs-custom-file))
           (directory (file-name-directory target)))
      (unless (file-directory-p directory)
        (make-directory directory t))
      ;; `save-buffer' asks before writing a write-protected file; refuse
      ;; here instead, where nobody has to answer.
      (unless (file-writable-p target)
        (gmacs-error "Gmacs: cannot write the settings file %s" target))
      ;; Decided before `custom-file' is rebound below, which would make
      ;; every target look shared.
      (let ((shared (gmacs--settings-shared-p target)))
        ;; The mandatory binding of API.org sections 10.7 and 11.11, written
        ;; against `gmacs-custom-file' itself so the binding is visible to
        ;; the static scan that guards it.  It evaluates to TARGET: the same
        ;; validated, expanded name checked above.
        (let ((custom-file (gmacs--settings-check-target gmacs-custom-file))
              ;; Under "emacs -q" Custom refuses to save anywhere, even to an
              ;; explicit `custom-file'.  The Gmacs file does not depend on
              ;; the init file having been read, so give Custom a non-nil
              ;; name only in that case.  It is never written to:
              ;; `custom-file' is what Custom writes.
              (user-init-file (or user-init-file target))
              ;; Nothing below may stop to ask: a question inside the daemon
              ;; wedges the one thread every client shares.  Any question
              ;; that the bindings below do not already prevent becomes an
              ;; error, which the caller reports.
              (inhibit-interaction t)
              ;; The file was checked to be UTF-8 (or new) below, so this is
              ;; its own encoding, and choosing it here is what keeps
              ;; `save-buffer' from asking for one.
              (coding-system-for-write 'utf-8-unix)
              (create-lockfiles nil)
              (enable-local-variables :safe)
              (enable-dir-local-variables nil)
              (large-file-warning-threshold nil)
              ;; The file is written by machine and visited only for the
              ;; length of this save.  The user's file hooks are for files
              ;; they edit, and some of them ask questions:
              ;; `vc-follow-symlinks' runs from `find-file-hook' when the
              ;; file is a symlink into a dotfiles repository, and
              ;; `copyright-update' is a common `before-save-hook'.
              (find-file-hook nil)
              (before-save-hook nil)
              (after-save-hook nil)
              (write-file-functions nil)
              (require-final-newline t))
          (let* ((buffer (gmacs--settings-prepare-buffer target))
                 (contents (gmacs--settings-read-file target))
                 (temp-files (gmacs--settings-temp-files target))
                 (stash nil)
                 (saved nil))
            (gmacs--settings-check-coding target (plist-get contents :coding))
            (when buffer
              (gmacs--settings-check-coding
               target (buffer-local-value 'buffer-file-coding-system buffer)))
            (gmacs--settings-refresh-saved (plist-get contents :entries) shared)
            (unwind-protect
                (progn
                  (setq stash (unless shared (gmacs--settings-hide-foreign)))
                  (customize-save-variable symbol value)
                  (setq saved t))
              (gmacs--settings-restore-foreign stash)
              (if (not saved)
                  (gmacs--settings-cleanup target buffer temp-files)
                ;; Custom re-visits an already visiting buffer through
                ;; `set-visited-file-name', which forgets its modification
                ;; time.  Record the file just written as current, so a
                ;; later outside change is noticed again.
                (let ((visiting (find-buffer-visiting target)))
                  (when (and visiting
                             (not (buffer-modified-p visiting)))
                    (with-current-buffer visiting
                      (set-visited-file-modtime))))))))))
    (setq gmacs--settings-session-values
          (assq-delete-all symbol gmacs--settings-session-values))
    value))

;;;; Loading

(defun gmacs--settings-sanitize-loaded ()
  "Reset every Gmacs option holding an invalid value to its standard value.
The value comes from a file a person can edit by hand, or from an init
file, so it is external input; each option's `:type' states the same
limits.  The bad saved value is also forgotten, so the next save drops
it from the file.  Each option is checked on its own: one that cannot be
checked at all is reset too, and never stops the others being checked.
Return the list of symbols that were reset."
  (let ((reset nil))
    (dolist (entry gmacs--settings-specs)
      (let ((symbol (car entry)))
        (when (boundp symbol)
          (condition-case err
              (let* ((current (default-value symbol))
                     (normal (gmacs--settings-normalize symbol current)))
                (unless (equal normal current)
                  (gmacs--settings-apply symbol normal)))
            (error
             (gmacs-log 'warn "%s; using the default instead"
                        (if (eq (car err) 'gmacs-error)
                            (cadr err)
                          (format "Gmacs: %s cannot be checked: %s" symbol
                                  (error-message-string err))))
             (put symbol 'saved-value nil)
             (condition-case nil
                 (gmacs--settings-apply
                  symbol (gmacs--settings-standard-value symbol))
               (error nil))
             (push symbol reset))))))
    (nreverse reset)))

(defun gmacs-settings-load ()
  "Load the settings saved in `gmacs-custom-file'.  Return t.
Called by `gmacs-start'.  A missing file is not an error.  A file that
fails to load is logged and otherwise ignored, so a damaged settings
file can never stop Gmacs from starting; `gmacs-settings-save' then
refuses to rewrite it until it loads.  Values that fail validation are
reset to their defaults.  Options set with `gmacs-settings-set' in this
session, not saved since and not changed by anything else since, are
applied again afterwards, so loading never silently undoes them.

The file is refused, and logged, when it is the user's init file, so
loading Gmacs settings can never re-run the init file."
  ;; A session value is kept only while the option still holds it.  When
  ;; something else has changed the option since -- `setq', Customize, a
  ;; test restoring its state -- the record is stale and re-applying it
  ;; would undo that change.
  (setq gmacs--settings-session-values
        (cl-remove-if-not
         (lambda (entry)
           (and (default-boundp (car entry))
                (equal (default-value (car entry)) (cdr entry))))
         gmacs--settings-session-values))
  (let* ((file gmacs-custom-file)
         (stamp (and (stringp file) (gmacs--settings-stamp file))))
    (condition-case err
        (let ((target (gmacs--settings-check-target file)))
          (when (file-exists-p target)
            (unless (file-readable-p target)
              (gmacs-error "Gmacs: cannot read the settings file %s" target))
            (load target t t t))
          (setq gmacs--settings-load-state
                (list :file file :ok t :stamp stamp :error nil)))
      (error
       (let ((message (if (eq (car err) 'gmacs-error)
                          (cadr err)
                        (error-message-string err))))
         (gmacs-log 'warn "Gmacs settings file %s was not loaded: %s"
                    file message)
         (setq gmacs--settings-load-state
               (list :file file :ok nil :stamp stamp :error message))))))
  (condition-case err
      (gmacs--settings-sanitize-loaded)
    (error (gmacs-log 'warn "Gmacs settings were not checked: %s"
                      (error-message-string err))))
  (dolist (entry (reverse gmacs--settings-session-values))
    (condition-case nil
        (gmacs--settings-apply (car entry) (cdr entry))
      (error nil)))
  t)

;;;; Beginner and Advanced

(defun gmacs-settings-advanced-p ()
  "Return t when Advanced mode is on, nil in Beginner mode."
  (and gmacs-advanced-mode t))

;;;; Schema and wire format

(defun gmacs--settings-doc (symbol)
  "Return the first paragraph of SYMBOL's documentation as one line."
  (let ((doc (condition-case nil
                 (documentation-property symbol 'variable-documentation)
               (error nil))))
    (if (not (stringp doc))
        ""
      (let ((paragraph (car (split-string doc "\n[ \t]*\n"))))
        (string-trim
         (replace-regexp-in-string
          "[ \t\n]+" " " (substring-no-properties paragraph)))))))

(defun gmacs--settings-bool (value)
  "Return t when VALUE is non-nil, otherwise `:false'."
  (if value t :false))

(defun gmacs-settings-schema ()
  "Return the settings the GUI may change, in settings-panel order.
Each element is a plist
  (:name SYMBOL :label STRING :type TYPE :doc STRING
   :choices VECTOR-OR-:null :advanced BOOL)
where TYPE is one of \"boolean\", \"choice\", \"integer\", \"number\"
and \"string\", :choices is a vector of choice-name strings for a
\"choice\" and `:null' otherwise, and :advanced is t for a setting shown
only in Advanced mode and `:false' otherwise.

This is the allowlist the `set-setting' message is checked against: a
setting absent from this list cannot be changed over the wire, whatever
its `defcustom' says."
  (let ((schema nil))
    (dolist (entry gmacs--settings-specs)
      (let ((symbol (car entry))
            (spec (cdr entry)))
        (when (plist-get spec :wire)
          (push (list :name symbol
                      :label (plist-get spec :label)
                      :type (plist-get spec :type)
                      :doc (gmacs--settings-doc symbol)
                      :choices (let ((choices (plist-get spec :choices)))
                                 (if choices
                                     (vconcat (mapcar #'symbol-name choices))
                                   :null))
                      :advanced (gmacs--settings-bool
                                 (plist-get spec :advanced)))
                schema))))
    (nreverse schema)))

(defun gmacs--settings-wire-value (type value)
  "Return VALUE, of a setting of panel TYPE, as a JSON-safe value."
  (cond
   ((equal type "boolean") (gmacs--settings-bool value))
   ((null value) :null)
   ((stringp value) (substring-no-properties value))
   ((numberp value) value)
   ((symbolp value) (symbol-name value))
   (t (format "%S" value))))

(defun gmacs-settings-to-wire ()
  "Return the `settings' message payload, a vector of setting objects.
Each element is a plist
  (:name STRING :label STRING :type STRING :value VALUE :doc STRING
   :choices VECTOR-OR-:null :advanced t-OR-:false)
in the field order of API.org section 7.3, with every value already in
the JSON conventions of section 3.3, so it can be handed to
`gmacs-json-encode' as-is."
  (vconcat
   (mapcar
    (lambda (entry)
      (let* ((symbol (plist-get entry :name))
             (type (plist-get entry :type)))
        (list :name (symbol-name symbol)
              :label (plist-get entry :label)
              :type type
              :value (gmacs--settings-wire-value
                      type (and (boundp symbol) (default-value symbol)))
              :doc (plist-get entry :doc)
              :choices (plist-get entry :choices)
              :advanced (plist-get entry :advanced))))
    (gmacs-settings-schema))))

(provide 'gmacs-settings)

;;; gmacs-settings.el ends here
