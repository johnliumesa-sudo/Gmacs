;;; gmacs-test-layout.el --- Tests for Gmacs layout save and restore  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; ERT tests for gmacs-layout.el, API.org 10.12, and the TESTING.org 7
;; row for feat/layouts: "Round-trip save and restore; missing buffers
;; reported, never dropped".
;;
;; DESIGN.org 8 (Layouts) is the source of the meaning checked here:
;;
;; - A layout is the D5 arrangement -- sidebar contents, open tabs, the
;;   primary view and splits -- and it must survive save then load.
;; - Layouts are scoped per daemon, keyed by `server-name': a layout saved
;;   by one daemon is never offered by another.
;; - Restore is best-effort, and an entry whose buffer is gone is reported
;;   as missing, never silently dropped.
;;
;; The layout plist is opaque to the package (API.org 10.12, 7.2), so the
;; sample layouts below carry JSON-shaped values only (vectors, strings,
;; numbers, :null, :false), exactly as `gmacs-json-decode' would hand them
;; over from a browser's `save-layout'.  Buffer names live in :tabs, the
;; one key both DESIGN.org D5 and the shipped gmacs.js agree on, and
;; additionally in :primary, :active and :splits.
;;
;; Every test runs with `user-emacs-directory' let-bound to a fresh
;; temporary directory, so `gmacs-layout-directory' resolves to
;; <tmp>/gmacs/layouts/ and nothing is ever written under the real
;; ~/.emacs.d/gmacs.  `server-name' is let-bound to a test daemon name.
;; Buffers created here are killed, and the temporary tree deleted, in
;; `unwind-protect'.  Every interactive prompt is made to signal for the
;; duration of a test, so a package that asks a question (there is no one
;; to answer in a daemon) fails the test instead of hanging the suite.
;;
;; The protocol tests drive `gmacs-protocol-handle' with JSON strings, as
;; the WebSocket layer would, inside `gmacs-test-with-server' (which
;; supplies a real token and a sandboxed home).  `gmacs-server-send' is
;; replaced by a recorder that serialises each reply with
;; `gmacs-json-encode' and parses it back independently, so assertions
;; are made on what would really cross the wire.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'json)
(require 'gmacs-test-helper)

(defvar server-name)

;;;; Local helpers

(defconst gmacs-test-layout--self-name "gmacs-test-layout-self"
  "The `server-name' the unit tests pretend this daemon has.")

(defconst gmacs-test-layout--other-name "gmacs-test-layout-other"
  "The `server-name' of a second, pretend daemon sharing the same home.")

(defun gmacs-test-layout--truthy (value)
  "Return non-nil when VALUE is true in either elisp or JSON spelling.
API.org 10.12 types :missing as BOOL; nil and :false are false."
  (and value (not (eq value :false))))

(defun gmacs-test-layout--mode (file)
  "Return the permission bits of FILE, or nil when it does not exist."
  (let ((modes (file-modes file)))
    (and modes (logand modes #o777))))

(defconst gmacs-test-layout--prompt-functions
  '(read-from-minibuffer read-string read-passwd yes-or-no-p y-or-n-p
    read-char read-char-choice read-char-exclusive read-multiple-choice
    completing-read read-coding-system
    select-safe-coding-system-interactively)
  "Functions that wait for a human; a daemon running the suite has none.")

(defun gmacs-test-layout--call-without-prompts (fn)
  "Call FN with every function in the prompt list made to signal instead.
A daemon has no one to answer a prompt, so a package that prompts (for
example for a coding system when writing a layout) would hang the whole
suite.  Here it fails the test, naming the prompt, instead."
  (let ((bindings
         (mapcar (lambda (symbol)
                   (cons symbol
                         (lambda (&rest args)
                           (error "Gmacs prompted the user: %s %S"
                                  symbol args))))
                 gmacs-test-layout--prompt-functions))
        (saved (mapcar (lambda (symbol)
                         (cons symbol (symbol-function symbol)))
                       gmacs-test-layout--prompt-functions)))
    (unwind-protect
        (progn
          (dolist (binding bindings)
            (fset (car binding) (cdr binding)))
          (funcall fn))
      (dolist (binding saved)
        (fset (car binding) (cdr binding))))))

(defun gmacs-test-layout--call-with-home (fn)
  "Call FN with layouts confined to a fresh temporary home.
`user-emacs-directory' is bound to a new directory under
`temporary-file-directory' and `server-name' to
`gmacs-test-layout--self-name'.  FN is called with the home directory.
Prompts signal instead of waiting (see
`gmacs-test-layout--call-without-prompts').  The whole tree is deleted
afterwards, whatever happens."
  (let* ((home (file-name-as-directory
                (make-temp-file "gmacs-test-layout-" t)))
         (user-emacs-directory home)
         (server-name gmacs-test-layout--self-name)
         (browse-url-browser-function #'ignore))
    (unwind-protect
        (gmacs-test-layout--call-without-prompts (lambda () (funcall fn home)))
      (ignore-errors
        (dolist (file (directory-files-recursively home "" t))
          (when (file-directory-p file) (set-file-modes file #o700))))
      (delete-directory home t))))

(defmacro gmacs-test-layout--with-home (home-var &rest body)
  "Run BODY with HOME-VAR bound to a temporary `user-emacs-directory'.
See `gmacs-test-layout--call-with-home'."
  (declare (indent 1) (debug (symbolp body)))
  `(gmacs-test-layout--call-with-home (lambda (,home-var) ,@body)))

(defun gmacs-test-layout--call-with-buffers (names fn)
  "Create one fresh buffer per string in NAMES and call FN with their names.
Buffer names are uniquified by `generate-new-buffer', so FN receives the
real names in the same order.  Every buffer still live is killed after."
  (let ((buffers (mapcar #'generate-new-buffer names)))
    (unwind-protect
        (funcall fn (mapcar #'buffer-name buffers))
      (dolist (buffer buffers)
        (gmacs-test--kill-buffer-quietly buffer)))))

(defmacro gmacs-test-layout--with-buffers (vars &rest body)
  "Bind each symbol in VARS to the name of a fresh, live buffer around BODY.
The buffers are killed afterwards."
  (declare (indent 1) (debug (sexp body)))
  (let ((names (make-symbol "names")))
    `(gmacs-test-layout--call-with-buffers
      ',(mapcar (lambda (var) (format "gmacs-test-layout-%s" var)) vars)
      (lambda (,names)
        (let ,(cl-loop for var in vars for i from 0
                       collect `(,var (nth ,i ,names)))
          ,@body)))))

(defun gmacs-test-layout--absent-buffer-name (stem)
  "Return a buffer name built from STEM that no live buffer has."
  (let ((name nil))
    (while (or (null name) (get-buffer name))
      (setq name (format "gmacs-test-layout-gone-%s-%06d" stem
                         (random 1000000))))
    name))

(defun gmacs-test-layout--sample (tabs &optional primary splits)
  "Return a JSON-shaped layout plist with TABS open.
TABS is a list of buffer names.  PRIMARY defaults to the first tab and
SPLITS to no splits.  The sidebar carries a filter, collapsed groups and
a :false, so a round trip that mangles JSON false or arrays is caught."
  (let ((primary (or primary (car tabs))))
    (list :sidebar (list :filter "notes"
                         :collapsed (vector "table" "diff")
                         :width 264
                         :pinned :false)
          :tabs (vconcat tabs)
          :active primary
          :primary primary
          :splits (vconcat splits)
          :mode "beginner"
          :theme "dark")))

(defconst gmacs-test-layout--arrangement-keys
  '(:sidebar :tabs :active :primary :splits :mode :theme)
  "Every key of `gmacs-test-layout--sample' a round trip must preserve.")

(defun gmacs-test-layout--should-preserve (original loaded)
  "Assert LOADED carries every arrangement key of ORIGINAL unchanged."
  (should (consp loaded))
  (dolist (key gmacs-test-layout--arrangement-keys)
    (should (equal (list key (plist-get original key))
                   (list key (plist-get loaded key))))))

(defun gmacs-test-layout--save (name layout)
  "Save LAYOUT as NAME through `gmacs-layout-save' and return the path."
  (gmacs-test-call 'gmacs-layout-save name layout))

(defun gmacs-test-layout--load (name)
  "Load layout NAME through `gmacs-layout-load'."
  (gmacs-test-call 'gmacs-layout-load name))

(defun gmacs-test-layout--list ()
  "Return `gmacs-layout-list' for the current `server-name'."
  (gmacs-test-call 'gmacs-layout-list))

(defun gmacs-test-layout--listed-names ()
  "Return the :name of every layout `gmacs-layout-list' offers."
  (mapcar (lambda (entry) (plist-get entry :name))
          (gmacs-test-layout--list)))

(defun gmacs-test-layout--restore (layout)
  "Restore LAYOUT through `gmacs-layout-restore', leaving windows alone.
Restore is allowed to display buffers; the window configuration and the
current buffer are put back so the test leaves the daemon as it was."
  (save-window-excursion
    (save-current-buffer
      (gmacs-test-call 'gmacs-layout-restore layout))))

(defun gmacs-test-layout--entries (result)
  "Return the :entries of restore RESULT as a list."
  (append (plist-get result :entries) nil))

(defun gmacs-test-layout--entries-for (result buffer-name)
  "Return every entry of restore RESULT whose :buffer is BUFFER-NAME."
  (seq-filter (lambda (entry) (equal (plist-get entry :buffer) buffer-name))
              (gmacs-test-layout--entries result)))

(defun gmacs-test-layout--write-raw (name contents)
  "Write CONTENTS verbatim to the file `gmacs-layout-file' gives for NAME."
  (let ((file (gmacs-test-call 'gmacs-layout-file name)))
    (make-directory (file-name-directory file) t)
    (let ((coding-system-for-write 'utf-8))
      (write-region contents nil file nil 'silent))
    file))

(defun gmacs-test-layout--parse-json (string)
  "Parse STRING as JSON independently of the package's decoder."
  (json-parse-string string :object-type 'plist :array-type 'array
                     :null-object :null :false-object :false))

(defun gmacs-test-layout--no-signal (what fn)
  "Call FN and return its value; fail the test, naming WHAT, if it signals."
  (condition-case err
      (funcall fn)
    (error (ert-fail (list (format "%s signalled" what) err)))))

;;;; Protocol helpers

(defvar gmacs-test-layout--sent nil
  "Replies recorded by `gmacs-test-layout--call-with-client', newest first.
Each is the reply as it would cross the wire: encoded with
`gmacs-json-encode' and parsed back with `json-parse-string'.")

(defun gmacs-test-layout--call-with-client (fn)
  "Call FN with an authenticated pretend client, recording replies.
Runs inside `gmacs-test-with-server' so the token is real and the home is
sandboxed; `server-name' is bound to `gmacs-test-layout--self-name'.
`gmacs-server-send' is replaced by a recorder that serialises each reply
exactly as the real sender does and parses it back.  FN is called with
a function of one argument, a JSON string, that dispatches it through
`gmacs-protocol-handle' and returns the replies it produced, oldest
first.  Prompts signal instead of waiting."
  (gmacs-test-require-api 'gmacs-protocol-handle 'gmacs-server-send
                          'gmacs-layout-save 'gmacs-layout-restore)
  (let ((server-name gmacs-test-layout--self-name))
    (gmacs-test-layout--call-without-prompts
     (lambda ()
       (gmacs-test-with-server
         (let ((gmacs-test-layout--sent nil)
               (client (list :ws nil :id "gmacs-test-layout-client" :buffer nil
                             :model nil :advanced :false
                             :opened (float-time))))
           (cl-letf (((symbol-function 'gmacs-server-send)
                      (lambda (_client plist)
                        (push (gmacs-test-layout--parse-json
                               (gmacs-test-json-encode plist))
                              gmacs-test-layout--sent)
                        t)))
             (let ((dispatch
                    (lambda (json)
                      (setq gmacs-test-layout--sent nil)
                      (should-not (save-window-excursion
                                    (save-current-buffer
                                      (gmacs-test-call 'gmacs-protocol-handle
                                                       client json))))
                      (reverse gmacs-test-layout--sent))))
               (let ((hello (funcall dispatch
                                     (gmacs-test-json-encode
                                      (list :type "hello"
                                            :token (gmacs-test-server-token)
                                            :schemaVersion 1
                                            :client "gmacs-test-layout"
                                            :seq 1)))))
                 (should (equal "ready" (plist-get (car hello) :type))))
               (funcall fn dispatch)))))))))

(defmacro gmacs-test-layout--with-client (dispatch-var &rest body)
  "Run BODY with DISPATCH-VAR bound to a protocol dispatcher.
See `gmacs-test-layout--call-with-client'."
  (declare (indent 1) (debug (symbolp body)))
  `(gmacs-test-layout--call-with-client (lambda (,dispatch-var) ,@body)))

(defun gmacs-test-layout--send (dispatch message)
  "Encode plist MESSAGE as JSON and pass it to DISPATCH; return the replies."
  (funcall dispatch (gmacs-test-json-encode message)))

(defun gmacs-test-layout--only-reply (replies type)
  "Assert REPLIES is exactly one message of TYPE and return it."
  (should (equal (list type) (mapcar (lambda (m) (plist-get m :type))
                                     replies)))
  (car replies))

;;;; Storage location

(ert-deftest gmacs-test-layout-directory-is-private-and-sandboxed ()
  "The layouts directory lives under `user-emacs-directory' at mode 0700.
API.org 10.12 places it at gmacs/layouts/ with mode #o700.  The umask is
opened to 000 first, so a package that relied on the umask instead of an
explicit chmod would create a world-readable directory and fail here."
  (gmacs-test-layout--with-home home
    (let ((saved (default-file-modes)))
      (unwind-protect
          (progn
            (set-default-file-modes #o777)
            (let ((dir (gmacs-test-call 'gmacs-layout-directory))
                  (path (gmacs-test-layout--save
                         "private" (gmacs-test-layout--sample '("a")))))
              (should (equal (file-name-as-directory
                              (expand-file-name "gmacs/layouts/" home))
                             (file-name-as-directory (expand-file-name dir))))
              (should (file-directory-p dir))
              (should (equal #o700 (gmacs-test-layout--mode dir)))
              (should (stringp path))
              (should (file-exists-p path))
              (should (file-in-directory-p path dir))))
        (set-default-file-modes saved)))))

(ert-deftest gmacs-test-layout-file-name-is-sanitised ()
  "A layout name can never steer the file outside the layouts directory.
API.org 10.12: NAME is sanitised to [A-Za-z0-9_-].  A name full of path
separators and dots is saved, and every file in the sandboxed home must
still be inside the layouts directory with a sanitised base name."
  (gmacs-test-layout--with-home home
    (let ((dir (gmacs-test-call 'gmacs-layout-directory)))
      (dolist (name '("../../escape" "/etc/passwd" "a b/c d" "dots..json"
                      "default"))
        (let ((file (gmacs-test-call 'gmacs-layout-file name)))
          (should (file-in-directory-p file dir))
          (should (string-match-p "\\`[A-Za-z0-9_-]+\\'"
                                  (file-name-base file)))))
      (should (string-match-p "default"
                              (file-name-nondirectory
                               (gmacs-test-call 'gmacs-layout-file
                                                "default"))))
      (gmacs-test-layout--save "../../escape"
                               (gmacs-test-layout--sample '("a")))
      (let ((files (directory-files-recursively home "")))
        (should files)
        (dolist (file files)
          (should (file-in-directory-p file dir)))))))

;;;; Save, load, list, delete

(ert-deftest gmacs-test-layout-save-load-round-trips-arrangement ()
  "Saving and loading by name gives back the same D5 arrangement.
Sidebar contents, tabs, the primary view and splits (DESIGN.org 8) must
all survive, including JSON false, arrays and non-ASCII buffer names (a
file written without UTF-8, or a double-encoded string, would mangle
them), and each name must load its own layout rather than the most
recently saved one.  The file on disk is JSON, as DESIGN.org 8 names it
<name>.json."
  (gmacs-test-layout--with-home _home
    (let ((work (gmacs-test-layout--sample
                 '("notes.org" "1:Claude Agent @ .claude" "*shell*"
                   "ノート.org" "café — draft")
                 "notes.org" '("*shell*" "ノート.org")))
          (other (gmacs-test-layout--sample '("init.el") nil '("README.md"))))
      (let ((path (gmacs-test-layout--save "work" work)))
        (should (equal (expand-file-name path)
                       (expand-file-name
                        (gmacs-test-call 'gmacs-layout-file "work"))))
        (should (string-suffix-p ".json" path))
        (should (gmacs-test-layout--parse-json
                 (with-temp-buffer
                   (let ((coding-system-for-read 'utf-8))
                     (insert-file-contents path))
                   (buffer-string)))))
      (gmacs-test-layout--save "other" other)
      (gmacs-test-layout--should-preserve work (gmacs-test-layout--load "work"))
      (gmacs-test-layout--should-preserve other
                                          (gmacs-test-layout--load "other")))))

(ert-deftest gmacs-test-layout-save-overwrites-same-name ()
  "Saving under an existing name replaces that layout, never merges.
A stale tab surviving a re-save would reopen a buffer the user closed.
The old layout carries a key the new one lacks, so a save that merged
into the existing file (rather than replacing it) is caught too."
  (gmacs-test-layout--with-home _home
    (gmacs-test-layout--save "work"
                             (append (gmacs-test-layout--sample
                                      '("old.org" "stale.el"))
                                     (list :legacy "stale-only")))
    (let ((new (gmacs-test-layout--sample '("new.org"))))
      (gmacs-test-layout--save "work" new)
      (let ((loaded (gmacs-test-layout--load "work")))
        (gmacs-test-layout--should-preserve new loaded)
        (should-not (plist-member loaded :legacy)))
      (should (equal '("work")
                     (seq-filter (lambda (n) (equal n "work"))
                                 (gmacs-test-layout--listed-names)))))))

(ert-deftest gmacs-test-layout-load-unknown-name-is-nil ()
  "Loading a name that was never saved returns nil (API.org 10.12)."
  (gmacs-test-layout--with-home _home
    (gmacs-test-layout--save "real" (gmacs-test-layout--sample '("a")))
    (should-not (gmacs-test-layout--no-signal
                 "gmacs-layout-load of an unknown name"
                 (lambda () (gmacs-test-layout--load "never-saved"))))))

(ert-deftest gmacs-test-layout-list-reports-name-time-and-daemon ()
  "Each saved layout is listed with its name, save time and daemon.
API.org 10.12: entries are (:name S :savedAt N :daemon S), and :daemon is
this daemon's `server-name'."
  (gmacs-test-layout--with-home _home
    (let ((before (floor (float-time))))
      (gmacs-test-layout--save "alpha" (gmacs-test-layout--sample '("a")))
      (gmacs-test-layout--save "beta" (gmacs-test-layout--sample '("b")))
      (let ((after (floor (float-time)))
            (entries (gmacs-test-layout--list)))
        (should (equal '("alpha" "beta")
                       (sort (mapcar (lambda (e) (plist-get e :name)) entries)
                             #'string<)))
        (dolist (entry entries)
          (should (equal gmacs-test-layout--self-name
                         (plist-get entry :daemon)))
          (let ((saved-at (plist-get entry :savedAt)))
            (should (integerp saved-at))
            (should (<= before saved-at (1+ after)))))))))

(ert-deftest gmacs-test-layout-delete-removes-only-that-layout ()
  "Deleting a layout removes it from list and load, and nothing else.
API.org 10.12: `gmacs-layout-delete' returns t, or nil when there was
nothing to delete."
  (gmacs-test-layout--with-home _home
    (let ((keep (gmacs-test-layout--sample '("keep.org"))))
      (gmacs-test-layout--save "doomed" (gmacs-test-layout--sample '("x")))
      (gmacs-test-layout--save "keep" keep)
      (should (eq t (gmacs-test-call 'gmacs-layout-delete "doomed")))
      (should-not (gmacs-test-layout--load "doomed"))
      (should-not (member "doomed" (gmacs-test-layout--listed-names)))
      (should-not (gmacs-test-call 'gmacs-layout-delete "doomed"))
      (should (member "keep" (gmacs-test-layout--listed-names)))
      (gmacs-test-layout--should-preserve keep
                                          (gmacs-test-layout--load "keep")))))

;;;; Scoping by server-name

(ert-deftest gmacs-test-layout-list-is-scoped-to-server-name ()
  "A layout saved by one daemon is never offered by another.
DESIGN.org 8: layouts are scoped per daemon, keyed by `server-name',
because buffer names are daemon-numbered.  Two pretend daemons share one
home; each lists only its own layouts."
  (gmacs-test-layout--with-home _home
    (let ((server-name gmacs-test-layout--other-name))
      (gmacs-test-layout--save "other-only"
                               (gmacs-test-layout--sample '("2:Claude"))))
    (gmacs-test-layout--save "self-only"
                             (gmacs-test-layout--sample '("1:Claude")))
    (let ((names (gmacs-test-layout--listed-names)))
      (should (member "self-only" names))
      (should-not (member "other-only" names)))
    (should-not (gmacs-test-layout--load "other-only"))
    (should (gmacs-test-layout--load "self-only"))
    (dolist (entry (gmacs-test-layout--list))
      (should (equal gmacs-test-layout--self-name (plist-get entry :daemon))))
    (let ((server-name gmacs-test-layout--other-name))
      (let ((names (gmacs-test-layout--listed-names)))
        (should (member "other-only" names))
        (should-not (member "self-only" names)))
      (should-not (gmacs-test-layout--load "self-only"))
      (should (gmacs-test-layout--load "other-only")))
    (let ((server-name "gmacs-test-layout-third"))
      (should-not (gmacs-test-layout--list)))))

(ert-deftest gmacs-test-layout-same-name-is-kept-per-server-name ()
  "Two daemons saving the same layout name do not overwrite each other.
Keyed by `server-name' (DESIGN.org 8) means daemon 2 saving \"default\"
must not destroy or replace daemon 1's \"default\"."
  (gmacs-test-layout--with-home _home
    (let ((mine (gmacs-test-layout--sample '("1:Claude Agent @ .claude")))
          (theirs (gmacs-test-layout--sample '("2:Claude Agent @ .claude"))))
      (gmacs-test-layout--save "default" mine)
      (let ((server-name gmacs-test-layout--other-name))
        (gmacs-test-layout--save "default" theirs))
      (should (member "default" (gmacs-test-layout--listed-names)))
      (gmacs-test-layout--should-preserve mine
                                          (gmacs-test-layout--load "default"))
      (let ((server-name gmacs-test-layout--other-name))
        (gmacs-test-layout--should-preserve
         theirs (gmacs-test-layout--load "default"))))))

(ert-deftest gmacs-test-layout-scoping-survives-prefixed-server-names ()
  "A daemon whose name extends another's still keeps its layouts to itself.
Server names are free-form, so daemon \"S\" and daemon \"S--b\" can both
exist.  Keyed by `server-name' (DESIGN.org 8) means neither ever lists the
other's layouts (API.org 10.12: only for the current `server-name'), and
neither's save can replace a layout of the other."
  (gmacs-test-layout--with-home _home
    (let* ((self gmacs-test-layout--self-name)
           (longer (concat self "--b"))
           (mine (gmacs-test-layout--sample '("1:mine"))))
      (gmacs-test-layout--save "b--pane" mine)
      (let ((server-name longer))
        (gmacs-test-layout--save "pane"
                                 (gmacs-test-layout--sample '("2:theirs")))
        (should (equal '("pane") (gmacs-test-layout--listed-names))))
      (should (equal '("b--pane") (gmacs-test-layout--listed-names)))
      (gmacs-test-layout--should-preserve mine
                                          (gmacs-test-layout--load "b--pane")))))

(ert-deftest gmacs-test-layout-scoping-survives-look-alike-server-names ()
  "Daemons whose names differ only in punctuation keep separate layouts.
`server-name' is free-form (\"work.1\" and \"work-1\" are two daemons), and
API.org 10.12 lists layouts only for the current `server-name'.  If the
daemon name were reduced to [A-Za-z0-9_-] and used as the only key, both
daemons would share one store: each would list the other's layouts and
\"default\" saved by one would silently replace the other's."
  (gmacs-test-layout--with-home _home
    (let* ((dotted (concat gmacs-test-layout--self-name ".1"))
           (dashed (concat gmacs-test-layout--self-name "-1"))
           (mine (gmacs-test-layout--sample '("1:mine")))
           (theirs (gmacs-test-layout--sample '("2:theirs"))))
      (let ((server-name dotted))
        (gmacs-test-layout--save "default" mine)
        (gmacs-test-layout--save "dotted-only" mine))
      (let ((server-name dashed))
        (gmacs-test-layout--save "default" theirs)
        (should (equal '("default")
                       (sort (gmacs-test-layout--listed-names) #'string<)))
        (dolist (entry (gmacs-test-layout--list))
          (should (equal dashed (plist-get entry :daemon)))))
      (let ((server-name dotted))
        (should (equal '("default" "dotted-only")
                       (sort (gmacs-test-layout--listed-names) #'string<)))
        (gmacs-test-layout--should-preserve
         mine (gmacs-test-layout--load "default"))))))

;;;; Restore

(ert-deftest gmacs-test-layout-restore-round-trip-reports-live-buffers ()
  "Save, load and restore with every buffer alive reports none missing.
Every tab, the primary view and every split has an entry, and none is
flagged missing."
  (gmacs-test-layout--with-home _home
    (gmacs-test-layout--with-buffers (a b c)
      (gmacs-test-layout--save "live" (gmacs-test-layout--sample
                                       (list a b) a (list c)))
      (let ((result (gmacs-test-layout--restore
                     (gmacs-test-layout--load "live"))))
        (should (gmacs-test-layout--entries result))
        (dolist (name (list a b c))
          ;; The name rides along so a failure says which one was dropped.
          (should (equal (list name :reported)
                         (list name (and (gmacs-test-layout--entries-for
                                          result name)
                                         :reported)))))
        (dolist (entry (gmacs-test-layout--entries result))
          (should (stringp (plist-get entry :buffer)))
          (should-not (gmacs-test-layout--truthy (plist-get entry :missing))))))))

(ert-deftest gmacs-test-layout-restore-reports-killed-buffer-as-missing ()
  "A buffer killed after the save is reported missing, never dropped.
This is the daemon-restart case of DESIGN.org 8.  The killed buffer's
entry is present, names it, is flagged :missing t with a readable
:reason, and its neighbours are still restored."
  (gmacs-test-layout--with-home _home
    (gmacs-test-layout--with-buffers (first doomed last)
      (gmacs-test-layout--save "restart"
                               (gmacs-test-layout--sample
                                (list first doomed last) first))
      (gmacs-test--kill-buffer-quietly (get-buffer doomed))
      (should-not (get-buffer doomed))
      (let* ((result (gmacs-test-layout--restore
                      (gmacs-test-layout--load "restart")))
             (gone (gmacs-test-layout--entries-for result doomed)))
        (should gone)
        (dolist (entry gone)
          (should (eq t (plist-get entry :missing)))
          (should (stringp (plist-get entry :reason)))
          (should-not (string-empty-p
                       (string-trim (plist-get entry :reason)))))
        (dolist (name (list first last))
          (let ((entries (gmacs-test-layout--entries-for result name)))
            (should entries)
            (dolist (entry entries)
              (should-not (gmacs-test-layout--truthy
                           (plist-get entry :missing))))))))))

(ert-deftest gmacs-test-layout-restore-never-drops-when-all-missing ()
  "A layout whose every buffer is gone still reports every one of them.
An implementation that filtered out unknown buffers would return an
empty report here, and the user would never learn the layout was lost."
  (gmacs-test-layout--with-home _home
    (let* ((names (list (gmacs-test-layout--absent-buffer-name "x")
                        (gmacs-test-layout--absent-buffer-name "y")
                        (gmacs-test-layout--absent-buffer-name "z")))
           (result (gmacs-test-layout--restore
                    (gmacs-test-layout--sample names))))
      (should (>= (length (gmacs-test-layout--entries result)) (length names)))
      (dolist (name names)
        (let ((entries (gmacs-test-layout--entries-for result name)))
          (should entries)
          (dolist (entry entries)
            (should (eq t (plist-get entry :missing)))
            (should (stringp (plist-get entry :reason)))))))))

(ert-deftest gmacs-test-layout-restore-reports-gone-primary-and-split ()
  "A gone buffer named only as the primary view or a split is reported.
DESIGN.org D5 and 8 make the primary view and the splits part of a
layout, and API.org 10.12 says an entry whose buffer is gone is never
omitted.  Here neither gone buffer is also a tab, so a restore that only
looked at :tabs would silently drop both."
  (gmacs-test-layout--with-home _home
    (gmacs-test-layout--with-buffers (tab)
      (let* ((primary (gmacs-test-layout--absent-buffer-name "primary"))
             (split (gmacs-test-layout--absent-buffer-name "split"))
             (result (gmacs-test-layout--restore
                      (gmacs-test-layout--sample (list tab) primary
                                                 (list split)))))
        (dolist (name (list primary split))
          (let ((entries (gmacs-test-layout--entries-for result name)))
            ;; The name rides along so a failure says which one was dropped.
            (should (equal (list name :reported)
                           (list name (and entries :reported))))
            (dolist (entry entries)
              (should (eq t (plist-get entry :missing))))))))))

(ert-deftest gmacs-test-layout-restore-report-survives-json ()
  "The restore report keeps its meaning once serialised for the browser.
API.org 3.3 and 7.3: entries are a JSON array, a missing entry carries
\"missing\": true and a reason, and a present one \"missing\": false and
\"reason\": null.  An elisp nil in either slot would serialise as {} and
the browser could no longer tell which buffers were lost."
  (gmacs-test-layout--with-home _home
    (gmacs-test-layout--with-buffers (here)
      (let* ((gone (gmacs-test-layout--absent-buffer-name "wire"))
             (result (gmacs-test-layout--restore
                      (gmacs-test-layout--sample (list here gone))))
             (wire (gmacs-test-layout--parse-json
                    (gmacs-test-json-encode result)))
             (entries (plist-get wire :entries)))
        (should (vectorp entries))
        (let ((present (seq-filter (lambda (e) (equal here (plist-get e :buffer)))
                                   entries))
              (missing (seq-filter (lambda (e) (equal gone (plist-get e :buffer)))
                                   entries)))
          (should present)
          (should missing)
          (dolist (entry present)
            (should (eq :false (plist-get entry :missing)))
            (should (eq :null (plist-get entry :reason))))
          (dolist (entry missing)
            (should (eq t (plist-get entry :missing)))
            (should (stringp (plist-get entry :reason)))))))))

;;;; Malformed files

(ert-deftest gmacs-test-layout-malformed-json-loads-as-nil-without-signal ()
  "A corrupt layout file yields nil from load and never a signal.
API.org 10.12 documents `gmacs-layout-load' as returning the layout or
nil, and API.org 9.1 forbids a signal escaping into a handler.  The
listing must survive the corrupt file and still offer the good layouts."
  (gmacs-test-layout--with-home _home
    (let ((good (gmacs-test-layout--sample '("good.org"))))
      (gmacs-test-layout--save "good" good)
      (dolist (contents '("{\"tabs\": [\"a\", " "this is not json" ""
                          "\"just a string\"" "[1, 2, 3]"))
        (gmacs-test-layout--write-raw "broken" contents)
        (should-not (gmacs-test-layout--no-signal
                     (format "gmacs-layout-load of %S" contents)
                     (lambda () (gmacs-test-layout--load "broken"))))
        (let ((names (gmacs-test-layout--no-signal
                      (format "gmacs-layout-list beside %S" contents)
                      #'gmacs-test-layout--listed-names)))
          (should (member "good" names))))
      (gmacs-test-layout--should-preserve good
                                          (gmacs-test-layout--load "good")))))

;;;; Through the protocol

(ert-deftest gmacs-test-layout-protocol-save-load-reports-missing ()
  "save-layout then load-layout over the protocol reports a lost buffer.
API.org 7.2-7.3: save-layout replies with `layouts' listing the name;
load-layout replies with `layouts' whose `restored.entries' has the
killed buffer with \"missing\": true and the live one not missing.  A
layout saved by another `server-name' is not in either listing."
  (gmacs-test-layout--with-client dispatch
    (let ((server-name gmacs-test-layout--other-name))
      (gmacs-test-layout--save "foreign"
                               (gmacs-test-layout--sample '("2:x"))))
    (gmacs-test-layout--with-buffers (keep doomed)
      (let* ((saved (gmacs-test-layout--only-reply
                     (gmacs-test-layout--send
                      dispatch
                      (list :type "save-layout" :name "session"
                            :layout (gmacs-test-layout--sample
                                     (list keep doomed) keep)
                            :seq 8))
                     "layouts"))
             (names (mapcar (lambda (l) (plist-get l :name))
                            (plist-get saved :layouts))))
        (should (equal 8 (plist-get saved :seq)))
        (should (member "session" names))
        (should-not (member "foreign" names)))
      (gmacs-test--kill-buffer-quietly (get-buffer doomed))
      (let* ((loaded (gmacs-test-layout--only-reply
                      (gmacs-test-layout--send
                       dispatch (list :type "load-layout" :name "session"
                                      :seq 9))
                      "layouts"))
             (entries (plist-get (plist-get loaded :restored) :entries)))
        (should (equal 9 (plist-get loaded :seq)))
        (should (vectorp entries))
        (let ((gone (seq-filter (lambda (e) (equal doomed (plist-get e :buffer)))
                                entries))
              (kept (seq-filter (lambda (e) (equal keep (plist-get e :buffer)))
                                entries)))
          (should gone)
          (should kept)
          (dolist (entry gone) (should (eq t (plist-get entry :missing))))
          (dolist (entry kept) (should (eq :false (plist-get entry :missing)))))
        (should-not (member "foreign"
                            (mapcar (lambda (l) (plist-get l :name))
                                    (plist-get loaded :layouts))))))))

(ert-deftest gmacs-test-layout-protocol-malformed-layout-is-documented-error ()
  "load-layout of a corrupt or unknown layout is one no-such-layout error.
API.org 9.4: \"no-such-layout\" is the code for a load-layout naming a
layout that cannot be had, and it is not fatal.  A signal from the
decoder would instead surface as \"internal\"."
  (gmacs-test-layout--with-client dispatch
    (gmacs-test-layout--write-raw "broken" "{\"tabs\": [\"a\", ")
    (dolist (case '(("broken" . 21) ("never-saved" . 22)))
      (let ((reply (gmacs-test-layout--only-reply
                    (gmacs-test-layout--send
                     dispatch (list :type "load-layout" :name (car case)
                                    :seq (cdr case)))
                    "error")))
        (should (equal "no-such-layout" (plist-get reply :code)))
        (should (eq :false (plist-get reply :fatal)))
        (should (equal (cdr case) (plist-get reply :seq)))
        (should (stringp (plist-get reply :message)))))
    (let ((reply (gmacs-test-layout--only-reply
                  (gmacs-test-layout--send
                   dispatch (list :type "delete-layout" :name "never-saved"
                                  :seq 23))
                  "error")))
      (should (equal "no-such-layout" (plist-get reply :code))))))

;;;; Non-ASCII names, the buffer in front, and foreign files

(defun gmacs-test-layout--file-bytes (file)
  "Return FILE's exact bytes as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(ert-deftest gmacs-test-layout-save-non-ascii-never-prompts ()
  "Saving a layout with non-ASCII buffer names asks no coding question.
Real buffer names are not ASCII (\"1:Claude Agent @ ノート\").  With the
default file coding system unable to encode them, a write that left the
choice to Emacs would stop in the daemon to ask for a coding system,
where nobody can answer; every prompt signals here instead.  The file
must be UTF-8 JSON, mode 0600 even under a umask of 000, and load back
unchanged.  The layout's own name and the daemon's name are non-ASCII
too."
  (gmacs-test-layout--with-home home
    (let* ((server-name "デーモン-été")
           (name "日本語 — café")
           (tabs '("1:Claude Agent @ ノート" "naïve café.org" "Ελληνικά 🙂"))
           (layout (gmacs-test-layout--sample tabs (car tabs) (cdr tabs)))
           (saved-modes (default-file-modes))
           path)
      (cl-letf (((default-value 'buffer-file-coding-system) 'us-ascii))
        (let ((coding-system-for-write nil))
          (unwind-protect
              (progn
                (set-default-file-modes #o777)
                (setq path (gmacs-test-layout--save name layout))
                ;; Saving over it takes the read-then-replace path.
                (should (equal path (gmacs-test-layout--save name layout))))
            (set-default-file-modes saved-modes))))
      (should (file-regular-p path))
      (should (file-in-directory-p path (expand-file-name "gmacs/layouts/"
                                                          home)))
      (should (equal #o600 (gmacs-test-layout--mode path)))
      (should (equal #o700 (gmacs-test-layout--mode
                            (file-name-directory path))))
      (ert-info ("the file name itself is plain ASCII")
        (should (string-match-p "\\`[A-Za-z0-9_-]+\\.json\\'"
                                (file-name-nondirectory path))))
      (ert-info ("the bytes on disk are UTF-8 JSON holding the names")
        (let* ((bytes (gmacs-test-layout--file-bytes path))
               (text (decode-coding-string bytes 'utf-8-unix))
               (envelope (gmacs-test-layout--parse-json text)))
          (should (equal bytes (encode-coding-string text 'utf-8-unix)))
          (should (equal name (plist-get envelope :name)))
          (should (equal server-name (plist-get envelope :daemon)))
          (should (equal (vconcat tabs)
                         (plist-get (plist-get envelope :layout) :tabs)))))
      (gmacs-test-layout--should-preserve
       layout (gmacs-test-layout--load name))
      (should (equal (list name) (gmacs-test-layout--listed-names)))
      (ert-info ("restore names the non-ASCII buffers, none of them open")
        (let ((result (gmacs-test-layout--restore
                       (gmacs-test-layout--load name))))
          (dolist (tab tabs)
            (unless (get-buffer tab)
              (let ((entries (gmacs-test-layout--entries-for result tab)))
                (should (eql 1 (length entries)))
                (should (eq t (plist-get (car entries) :missing))))))))
      (should (eq t (gmacs-test-call 'gmacs-layout-delete name)))
      (should-not (file-exists-p path)))))

(ert-deftest gmacs-test-layout-restore-reports-tabs-active-primary-and-splits ()
  "Restore reports every buffer position of a layout, each buffer once.
API.org 10.12: the report is (:entries [(:buffer S :missing BOOL :reason
S-or-:null) ...]).  The buffer in front (`active'), the primary view and
the splits, nested ones included, are reported although none of them is
a tab here; a buffer named in several positions gets one entry; a live
buffer has :missing false and a null :reason, a gone one :missing t and
a readable :reason; tabs come first, in tab order."
  (gmacs-test-layout--with-home _home
    (gmacs-test-layout--with-buffers (tab1 tab2 active split)
      (let* ((gone-primary (gmacs-test-layout--absent-buffer-name "primary"))
             (gone-split (gmacs-test-layout--absent-buffer-name "split"))
             (layout (list :tabs (vector tab1 tab2)
                           :active active
                           :primary gone-primary
                           :splits (vector split (vector gone-split tab1))
                           :sidebar (list :filter tab2 :width 264)
                           :mode "beginner"))
             (result (progn
                       (gmacs-test-layout--save "positions" layout)
                       (gmacs-test-layout--restore
                        (gmacs-test-layout--load "positions"))))
             (entries (gmacs-test-layout--entries result))
             (names (mapcar (lambda (entry) (plist-get entry :buffer))
                            entries)))
        (should (equal '(:entries) (cl-loop for (key _) on result by #'cddr
                                            collect key)))
        (should (vectorp (plist-get result :entries)))
        (ert-info ("every position is reported, each buffer once")
          (should (equal (sort (list tab1 tab2 active split
                                     gone-primary gone-split)
                               #'string<)
                         (sort (copy-sequence names) #'string<))))
        (ert-info ("tabs lead the report, in tab order")
          (should (equal (list tab1 tab2) (seq-take names 2))))
        (dolist (entry entries)
          (let ((name (plist-get entry :buffer)))
            (ert-info ((format "entry for %s" name))
              (should (equal '(:buffer :missing :reason)
                             (cl-loop for (key _) on entry by #'cddr
                                      collect key)))
              (if (member name (list gone-primary gone-split))
                  (progn
                    (should (eq t (plist-get entry :missing)))
                    (should (stringp (plist-get entry :reason)))
                    (should (string-search name (plist-get entry :reason))))
                (should (eq :false (plist-get entry :missing)))
                (should (eq :null (plist-get entry :reason)))))))
        (ert-info ("restoring creates no buffer")
          (should-not (get-buffer gone-primary))
          (should-not (get-buffer gone-split)))))))

(ert-deftest gmacs-test-layout-other-daemons-file-in-our-directory-is-not-ours ()
  "A layout file saved by another daemon is never used as this daemon's.
The per-daemon directory is the first line of scoping; the daemon
recorded in the file is the second.  A file copied by hand from daemon
B's directory into daemon A's is not listed, loaded or deleted by A, and
B's own copy is untouched (DESIGN.org 8: layouts are scoped per daemon)."
  (gmacs-test-layout--with-home _home
    (let ((layout (gmacs-test-layout--sample '("1:Claude Agent @ .claude")))
          theirs ours)
      (let ((server-name gmacs-test-layout--other-name))
        (setq theirs (gmacs-test-layout--save "shared" layout)))
      (setq ours (gmacs-test-call 'gmacs-layout-file "shared"))
      (should-not (equal (file-name-directory theirs)
                         (file-name-directory ours)))
      (copy-file theirs ours)
      (let ((bytes (gmacs-test-layout--file-bytes theirs)))
        (should-not (member "shared" (gmacs-test-layout--listed-names)))
        (should (null (gmacs-test-layout--load "shared")))
        (should (null (gmacs-test-call 'gmacs-layout-delete "shared")))
        (should (file-exists-p ours))
        (should (equal bytes (gmacs-test-layout--file-bytes ours)))
        (should (equal bytes (gmacs-test-layout--file-bytes theirs))))
      (let ((server-name gmacs-test-layout--other-name))
        (should (equal '("shared") (gmacs-test-layout--listed-names)))
        (gmacs-test-layout--should-preserve
         layout (gmacs-test-layout--load "shared"))))))

(ert-deftest gmacs-test-layout-reading-creates-nothing-outside-the-home ()
  "Every layout path follows `user-emacs-directory' at the time of the call.
A directory captured when the file was loaded would send a sandboxed
test, or a daemon with another `user-emacs-directory', to the real
~/.emacs.d.  Two homes in a row each get their own tree, and every file
either home ends up with lies under its own gmacs/layouts/."
  (let ((homes (list (file-name-as-directory
                      (make-temp-file "gmacs-test-layout-a-" t))
                     (file-name-as-directory
                      (make-temp-file "gmacs-test-layout-b-" t))))
        (server-name gmacs-test-layout--self-name)
        (count 0))
    (unwind-protect
        (dolist (home homes)
          (setq count (1+ count))
          (let* ((user-emacs-directory home)
                 (name (format "layout-%d" count))
                 (root (expand-file-name "gmacs/layouts/" home)))
            (should (null (gmacs-test-layout--list)))
            (should (null (gmacs-test-layout--load name)))
            (should (null (gmacs-test-call 'gmacs-layout-delete name)))
            (let ((path (gmacs-test-layout--save
                         name (gmacs-test-layout--sample '("a")))))
              (should (file-in-directory-p path root)))
            (should (equal (list name) (gmacs-test-layout--listed-names)))
            (dolist (file (directory-files-recursively home "" t))
              (should (file-in-directory-p file (expand-file-name "gmacs/"
                                                                  home))))))
      (dolist (home homes)
        (delete-directory home t)))))

(provide 'gmacs-test-layout)

;;; gmacs-test-layout.el ends here
