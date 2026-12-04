;;; gmacs-test-export.el --- Tests for Gmacs export  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; ERT tests for gmacs-export.el, API.org 10.13, and the TESTING.org 7 row
;; for feat/export: "chat-to-Markdown golden; export path reported; no
;; file served over HTTP".
;;
;; Every test that can write binds `gmacs-export-directory' to a fresh
;; directory under `temporary-file-directory' and deletes the whole tree
;; in `unwind-protect'.  Nothing is ever written to ~/Downloads, and the
;; server tests confine the session registry through
;; `gmacs-test-with-server'.
;;
;; What is covered:
;;
;; - `gmacs-export-formats' per category: chat -> markdown, outline in
;;   `org-mode' -> html, markdown, ascii; everything else -> ().
;; - The chat-to-Markdown golden: the agent-shell-convo fixture exported
;;   with `gmacs-export-chat-markdown' equals the hand-written
;;   test/expected/agent-shell-convo.export.md, modulo trailing whitespace,
;;   blank-line runs and date stamps.  The golden was read off one exact
;;   fixture text, pinned by sha1 in
;;   `gmacs-test-export--golden-fixture-sha1', so a recaptured fixture
;;   fails loudly instead of comparing against a stale golden.  A second, markup-independent test checks that every turn's
;;   words survive the export, in order, each announced by its role.
;; - `gmacs-export-buffer' reports (:ok (:path :format :bytes)), writes
;;   under the export directory (creating it), names the file from the
;;   buffer name sanitised to [A-Za-z0-9._-], never escapes the directory,
;;   and uniquifies with a numeric suffix rather than overwriting.
;; - Org export of org-basic in all three formats goes through org-export:
;;   each file equals what `org-export-as' gives for the same buffer
;;   (random reference ids and time stamps masked), via both
;;   `gmacs-export-buffer' and `gmacs-export-org'.
;; - The `export' protocol message, over a real WebSocket, writes the same
;;   file a direct `gmacs-export-buffer' writes and reports its path.
;; - After an export, a real HTTP GET for the file's name, its absolute
;;   path, and traversal variants of both is answered 404 by a running
;;   server, and no response carries the file's content.
;; - `gmacs-export-reveal' lands a dired listing on the file and never
;;   runs the `open' program; when reveal-in-folder is available it goes
;;   through `gmacs-actions-invoke', the one gesture path (DESIGN.org D1).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url-util)
(require 'gmacs-test-helper)

;; Package variables, bound dynamically by these tests.  None is given a
;; global value here.
(defvar gmacs-export-directory)
(defvar org-export-use-babel)
(defvar org-export-with-broken-links)
(defvar dired-directory)

(declare-function org-export-as "ox"
                  (backend &optional subtreep visible-only body-only ext-plist))
(declare-function dired-get-filename "dired" (&optional localp no-error-if-not-filep))
(declare-function websocket-open "websocket")
(declare-function websocket-send-text "websocket" (websocket text))
(declare-function websocket-close "websocket" (websocket))
(declare-function websocket-openp "websocket" (websocket))
(declare-function websocket-conn "websocket" (websocket))
(declare-function websocket-frame-text "websocket" (frame))

;;;; Constants

(defconst gmacs-test-export--golden-fixture-sha1
  "81001a5e2c0d816b7979d4b354d1f5dc28781cf1"
  "Sha1 of agent-shell-convo's unpropertized :text the golden was read off.
When the fixture is recaptured this no longer matches and the golden test
fails, asking for the golden to be re-read and rewritten.

The golden, test/expected/agent-shell-convo.export.md, was written by
hand from that text.  Its decisions: a title line naming the buffer and
an export stamp; one \"## You\" or \"## Assistant\" heading per turn;
the agent-shell banner and session start-up before the first prompt are
not part of the conversation and are left out; shell-maker's invisible
end-of-prompt marker is machinery and never appears; the disclosure and
copy glyphs (the triangles, the star, the tick, the copy sign) are
interface chrome and are dropped, while the collapsed thought and tool
call contents are kept, since export must not lose what the user can
expand; rendered source blocks become fenced blocks tagged with their
language, and the literal console fence is kept as it was.")

(defconst gmacs-test-export--wait 5.0
  "Seconds any single network wait may take before the test gives up.")

(defconst gmacs-test-export--org-formats '("ascii" "html" "markdown")
  "The format ids API.org 10.13 offers for an outline in `org-mode', sorted.")

(defconst gmacs-test-export--org-backends
  '(("html" . html) ("markdown" . md) ("ascii" . ascii))
  "Each org format id and the org-export backend it must go through.")

(defconst gmacs-test-export--extensions
  '(("html" . "html") ("markdown" . "md") ("ascii" . "txt"))
  "The file extension each format id must produce.
These are the extensions org-export itself uses for its backends.")

(defconst gmacs-test-export--probe-org
  (concat "#+TITLE: Export Probe\n"
          "\n"
          "* First heading\n"
          "Alpha paragraph with some words.\n"
          "* Second heading\n"
          "Beta paragraph.\n"
          "- one\n"
          "- two\n")
  "A small, self-contained Org document for tests that need no fixture.")

;;;; Small helpers

(defun gmacs-test-export--call-with-temp-dir (fn)
  "Call FN with a fresh temporary directory name; delete the tree after."
  (let ((dir (file-name-as-directory
              (make-temp-file "gmacs-test-export-" t))))
    (unwind-protect
        (funcall fn dir)
      (delete-directory dir t))))

(defmacro gmacs-test-export--with-export-dir (spec &rest body)
  "Run BODY with `gmacs-export-directory' bound to a fresh temporary path.
SPEC is (DIR-VAR [ROOT-VAR]).  DIR-VAR is bound to the export directory,
a directory name that does not exist yet, three levels below ROOT-VAR,
the temporary root that is deleted afterwards."
  (declare (indent 1) (debug ((symbolp &optional symbolp) body)))
  (let ((root (or (cadr spec) (make-symbol "root"))))
    `(gmacs-test-export--call-with-temp-dir
      (lambda (,root)
        (ignore ,root)
        (let* ((,(car spec) (expand-file-name "a/b/out/" ,root))
               (gmacs-export-directory ,(car spec)))
          ,@body)))))

(defun gmacs-test-export--call-with-org-buffer (name text fn)
  "Call FN in a fresh `org-mode' buffer named after NAME holding TEXT.
Mode hooks are delayed and never run.  The buffer is always killed."
  (require 'org)
  (let ((buffer (generate-new-buffer name)))
    (unwind-protect
        (with-current-buffer buffer
          (delay-mode-hooks (org-mode))
          (insert text)
          (goto-char (point-min))
          (set-buffer-modified-p nil)
          (funcall fn))
      (gmacs-test--kill-buffer-quietly buffer))))

(defmacro gmacs-test-export--with-org-buffer (name text &rest body)
  "Run BODY in a fresh `org-mode' buffer named NAME holding TEXT."
  (declare (indent 2) (debug t))
  `(gmacs-test-export--call-with-org-buffer ,name ,text (lambda () ,@body)))

(defun gmacs-test-export--ok (result)
  "Assert RESULT is (:ok (:path :format :bytes)) and return the value plist.
A failure shows the whole RESULT, so an (:error ...) explains itself."
  (unless (eq :ok (car-safe result))
    (ert-fail (list "Export did not succeed" result)))
  (let ((value (plist-get result :ok)))
    (should (stringp (plist-get value :path)))
    (should (stringp (plist-get value :format)))
    (should (integerp (plist-get value :bytes)))
    value))

(defun gmacs-test-export--export (buffer format)
  "Export BUFFER in FORMAT through `gmacs-export-buffer'; return the value."
  (gmacs-test-export--ok
   (gmacs-test-call 'gmacs-export-buffer buffer format)))

(defun gmacs-test-export--file-size (file)
  "Return FILE's size in bytes, or nil when it does not exist."
  (let ((attributes (file-attributes file)))
    (and attributes (file-attribute-size attributes))))

(defun gmacs-test-export--read (file)
  "Return FILE's contents decoded as UTF-8."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (buffer-string)))

(defun gmacs-test-export--write (file content)
  "Write CONTENT to FILE as UTF-8, creating its directory."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file (insert content))))

(defun gmacs-test-export--true-dir (dir)
  "Return DIR as a true directory name, so /var and /private/var agree."
  (file-name-as-directory (file-truename dir)))

(defun gmacs-test-export--in-dir-p (file dir)
  "Return non-nil when FILE sits directly inside directory DIR."
  (equal (gmacs-test-export--true-dir (file-name-directory file))
         (gmacs-test-export--true-dir dir)))

(defun gmacs-test-export--files-under (root)
  "Return every regular file below ROOT, as true names."
  (mapcar #'file-truename (directory-files-recursively root "" nil)))

(defun gmacs-test-export--check-reported (value buffer-format dir)
  "Assert the export VALUE for BUFFER-FORMAT is a real file in DIR.
The path is absolute, exists as a regular file directly in DIR, has the
format's extension, and its size equals the reported :bytes."
  (let ((path (plist-get value :path)))
    (should (file-name-absolute-p path))
    (should (file-regular-p path))
    (should (gmacs-test-export--in-dir-p path dir))
    (should (equal buffer-format (plist-get value :format)))
    (should (equal (cdr (assoc buffer-format gmacs-test-export--extensions))
                   (file-name-extension path)))
    (should (> (plist-get value :bytes) 0))
    (should (equal (plist-get value :bytes)
                   (gmacs-test-export--file-size path)))
    path))

(defun gmacs-test-export--format-ids (formats)
  "Assert FORMATS is a list of (:id S :label S) plists; return the ids."
  (should (listp formats))
  (dolist (format formats)
    (should (gmacs-test--keyword-plist-p format))
    (should (stringp (plist-get format :id)))
    (should (stringp (plist-get format :label)))
    (should-not (string-empty-p (string-trim (plist-get format :label)))))
  (mapcar (lambda (format) (plist-get format :id)) formats))

;;;; Markdown and text comparison

(defun gmacs-test-export--md-normalize (string)
  "Return STRING with CRLF as LF, trailing blanks per line removed,
runs of blank lines collapsed to one, and leading and trailing blank
lines dropped.  This is the whitespace the golden comparison ignores."
  (let ((lines (mapcar #'string-trim-right
                       (split-string (replace-regexp-in-string
                                      "\r\n" "\n" string)
                                     "\n")))
        (out nil)
        (blank nil))
    (dolist (line lines)
      (if (string-empty-p line)
          (setq blank t)
        (when (and blank out) (push "" out))
        (setq blank nil)
        (push line out)))
    (string-join (nreverse out) "\n")))

(defun gmacs-test-export--mask-volatile (string)
  "Return STRING with org-export's volatile parts masked.
Random reference ids such as org1a2b3c4 become orgREF, and date or
date-time stamps become <DATE>, so two exports of one buffer a moment
apart compare equal.  Whitespace is normalised too."
  (gmacs-test-export--md-normalize
   (replace-regexp-in-string
    (concat "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}"
            "\\(?: [A-Za-z]\\{2,3\\}\\.?\\)?"
            "\\(?: [0-9]\\{1,2\\}:[0-9]\\{2\\}\\(?::[0-9]\\{2\\}\\)?\\)?")
    "<DATE>"
    (replace-regexp-in-string
     "\\(?:\\`\\|[^[:alnum:]]\\)\\(org[0-9a-f]\\{7\\}\\)\\(?:[^[:alnum:]]\\|\\'\\)"
     "orgREF" string t t 1)
    t t)))

(defun gmacs-test-export--words (string)
  "Return the downcased alphanumeric words of STRING, as a vector."
  (vconcat (mapcar #'downcase (split-string string "[^[:alnum:]]+" t))))

(defun gmacs-test-export--subsequence-end (needle haystack start)
  "Match the words NEEDLE in order inside HAYSTACK from index START.
Both are vectors.  Return the index just after the last matched word,
or nil when NEEDLE is not a subsequence of HAYSTACK from START."
  (let ((i 0) (j start))
    (while (and (< i (length needle)) (< j (length haystack)))
      (when (equal (aref needle i) (aref haystack j))
        (setq i (1+ i)))
      (setq j (1+ j)))
    (and (= i (length needle)) j)))

(defun gmacs-test-export--collect-turns (node)
  "Return every turn plist (one carrying :role) under NODE, in order."
  (let ((found nil))
    (cl-labels
        ((walk (value)
           (cond
            ((gmacs-test--keyword-plist-p value)
             (when (stringp (plist-get value :role))
               (push value found))
             (cl-loop for (_key child) on value by #'cddr
                      do (walk child)))
            ((and (vectorp value) (not (recordp value)))
             (mapc #'walk value)))))
      (walk node))
    (nreverse found)))

(defun gmacs-test-export--whole-region ()
  "Return the API.org 5.6 region covering the current buffer."
  (list :start (point-min) :end (point-max) :bufferEnd (point-max)))

;;;; HTTP over a real socket

(defun gmacs-test-export--pump-until (predicate)
  "Pump process output until PREDICATE is non-nil or the wait runs out.
Return PREDICATE's last value."
  (let ((deadline (+ (float-time) gmacs-test-export--wait))
        (value nil))
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    value))

(defun gmacs-test-export--parse-response (raw)
  "Parse the raw HTTP response RAW into (:status N :body BYTES), or nil."
  (when (and (stringp raw) (string-match "\r\n\r\n" raw))
    (let ((end (match-beginning 0)))
      (list :status (and (string-match "\\`HTTP/1\\.[01] \\([0-9]\\{3\\}\\)"
                                       raw)
                         (string-to-number (match-string 1 raw)))
            :head (substring raw 0 end)
            :body (substring raw (+ end 4))))))

(defun gmacs-test-export--http-get (target)
  "GET TARGET from the running server with a valid Host header.
TARGET is sent verbatim as the request target.  Return the parsed
response plist, or nil when nothing parseable arrived.  The client
process is always deleted."
  (let* ((port (gmacs-test-server-http-port))
         (chunks nil)
         (process nil))
    (should (integerp port))
    (setq process (make-network-process
                   :name "gmacs-test-export-http" :host "127.0.0.1"
                   :service port :family 'ipv4 :coding 'binary :noquery t
                   :buffer nil
                   :filter (lambda (_process string) (push string chunks))
                   :sentinel #'ignore))
    (unwind-protect
        (progn
          (process-send-string
           process
           (concat "GET " target " HTTP/1.1\r\n"
                   (format "Host: 127.0.0.1:%d\r\n" port)
                   "Connection: close\r\n\r\n"))
          ;; One request per connection: the server closes when done.
          (gmacs-test-export--pump-until
           (lambda () (not (process-live-p process)))))
      (delete-process process))
    (gmacs-test-export--parse-response (apply #'concat (reverse chunks)))))

;;;; WebSocket client

(defun gmacs-test-export--ws-connect ()
  "Open a WebSocket client to the running server.
Return a state plist (:ws WS :opened BOOL :messages LIST) whose
:messages, oldest first, are every received frame parsed as JSON."
  (unless (require 'websocket nil t)
    (error "Gmacs test needs the websocket package"))
  (let* ((state (list :ws nil :opened nil :messages nil))
         (ws (websocket-open
              (format "ws://127.0.0.1:%d/" (gmacs-test-server-ws-port))
              :on-open (lambda (_ws) (plist-put state :opened t))
              :on-message
              (lambda (_ws frame)
                (plist-put state :messages
                           (append (plist-get state :messages)
                                   (list (json-parse-string
                                          (websocket-frame-text frame)
                                          :object-type 'plist
                                          :array-type 'array
                                          :null-object :null
                                          :false-object :false)))))
              :on-close #'ignore
              :on-error #'ignore)))
    (plist-put state :ws ws)
    state))

(defun gmacs-test-export--ws-dispose (state)
  "Close the client in STATE and delete its process, ignoring errors."
  (let ((ws (plist-get state :ws)))
    (when ws
      (ignore-errors (when (websocket-openp ws) (websocket-close ws)))
      (ignore-errors (delete-process (websocket-conn ws))))))

(defun gmacs-test-export--ws-send (state plist)
  "Send PLIST as one JSON text frame from the client in STATE."
  (websocket-send-text (plist-get state :ws)
                       (json-serialize plist :null-object :null
                                       :false-object :false)))

(defun gmacs-test-export--ws-reply (state seq)
  "Wait for and return the first message in STATE whose seq is SEQ."
  (gmacs-test-export--pump-until
   (lambda ()
     (seq-find (lambda (m) (equal (plist-get m :seq) seq))
               (plist-get state :messages)))))

;;;; Formats

(ert-deftest gmacs-test-export-formats-chat-is-markdown ()
  "API.org 10.13: a chat offers exactly one format, Markdown."
  (with-temp-buffer
    (should (equal '("markdown")
                   (gmacs-test-export--format-ids
                    (gmacs-test-call 'gmacs-export-formats "chat"))))))

(ert-deftest gmacs-test-export-formats-org-outline ()
  "API.org 10.13: an outline in `org-mode' offers html, markdown, ascii.
Labels are human text and distinct from one another."
  (gmacs-test-export--with-org-buffer "gmacs-test-export-formats"
      gmacs-test-export--probe-org
    (let* ((formats (gmacs-test-call 'gmacs-export-formats "outline"))
           (ids (gmacs-test-export--format-ids formats)))
      (should (equal gmacs-test-export--org-formats
                     (sort (copy-sequence ids) #'string<)))
      (should (= (length ids) (length (seq-uniq ids))))
      (let ((labels (mapcar (lambda (f) (plist-get f :label)) formats)))
        (should (= (length labels) (length (seq-uniq labels))))))))

(ert-deftest gmacs-test-export-formats-everything-else-is-empty ()
  "API.org 10.13: every other category, and outline outside Org, is ().
The other categories are asked with an Org buffer current, so a format
list keyed on the mode alone, ignoring the category, is caught."
  (with-temp-buffer
    (fundamental-mode)
    (should (null (gmacs-test-call 'gmacs-export-formats "outline"))))
  (gmacs-test-export--with-org-buffer "gmacs-test-export-formats-other"
      gmacs-test-export--probe-org
    (dolist (category '("code" "table" "diff" "chart" "generic"))
      (should (equal (list category nil)
                     (list category
                           (gmacs-test-call 'gmacs-export-formats
                                            category)))))))

;;;; The chat-to-Markdown golden

(ert-deftest gmacs-test-export-chat-markdown-golden ()
  "agent-shell-convo exported to Markdown equals the hand-written golden.
Compared modulo trailing whitespace, blank-line runs and date stamps (an
export may say when it was made; the golden writes 2000-01-01 00:00 for
any such stamp).  The bytes returned are the bytes on disk."
  (gmacs-test-require-api 'gmacs-export-chat-markdown)
  (let ((golden-file (expand-file-name "agent-shell-convo.export.md"
                                       gmacs-test-expected-dir)))
    (gmacs-test-with-fixture "agent-shell-convo"
      (let ((sha (secure-hash 'sha1 (buffer-substring-no-properties
                                     (point-min) (point-max)))))
        (unless (equal sha gmacs-test-export--golden-fixture-sha1)
          (ert-fail (list "agent-shell-convo changed since the export golden \
was written; re-read it and rewrite the golden" :sha1 sha)))
        (unless (file-readable-p golden-file)
          (ert-fail (list "Export golden missing" golden-file)))
        (gmacs-test-export--call-with-temp-dir
         (lambda (dir)
           (let* ((path (expand-file-name "convo.md" dir))
                  (bytes (gmacs-test-call 'gmacs-export-chat-markdown
                                          (current-buffer) path)))
             (should (file-regular-p path))
             (should (equal bytes (gmacs-test-export--file-size path)))
             (should (equal (gmacs-test-export--mask-volatile
                             (gmacs-test-export--read golden-file))
                            (gmacs-test-export--mask-volatile
                             (gmacs-test-export--read path)))))))))))

(defconst gmacs-test-export--speaker-names
  '((user "you" "user")
    (other "assistant" "tool" "system"))
  "Heading words that may announce each side of a conversation.
The golden says \"You\" for the user; \"user\" is accepted too, so this
test does not pin that wording, which the golden already does.")

(defun gmacs-test-export--heading-tokens (string)
  "Return the words of STRING as a vector of (WORD . HEADING-P).
WORD is downcased; HEADING-P is non-nil when the word sits on a Markdown
ATX heading line (one starting with #)."
  (let ((tokens nil))
    (dolist (line (split-string string "\n"))
      (let ((heading (string-match-p "\\`[ \t]*#+[ \t]" line)))
        (dolist (word (split-string line "[^[:alnum:]]+" t))
          (push (cons (downcase word) (and heading t)) tokens))))
    (vconcat (nreverse tokens))))

(defun gmacs-test-export--turn-content (turn prompt-regexp)
  "Return TURN's text without shell machinery, as a word vector.
Lines are stripped of a leading match of PROMPT-REGEXP (the buffer's
comint prompt, not part of what anyone said) and every shell-maker
marker such as <shell-maker-end-of-prompt> is removed; the golden's
decisions say both are machinery and never exported."
  (let ((text (gmacs-test-call 'gmacs-node-text turn)))
    (setq text (replace-regexp-in-string "<shell-maker-[a-z-]+>" "" text t t))
    (when (and (stringp prompt-regexp) (not (string-empty-p prompt-regexp)))
      ;; A bare trailing prompt may have lost its trailing blank.
      (setq text (replace-regexp-in-string
                  (concat "^\\(?:" prompt-regexp "\\|"
                          (string-trim-right prompt-regexp) "[ \t]*$\\)")
                  "" text t t)))
    (gmacs-test-export--words text)))

(ert-deftest gmacs-test-export-chat-markdown-keeps-every-turn ()
  "Every conversation turn of agent-shell-convo survives the export, in order.
This is the markup-independent half of the golden and agrees with its
recorded decisions (`gmacs-test-export--golden-fixture-sha1'): the
start-up turns before the first user turn may be left out, and the comint
prompt and shell-maker markers are machinery.  Every other turn the
extractor found must keep all of its words, in order, after the previous
turn's, and every change of speaker between the user and the other side
must be announced by a Markdown heading naming that side (or the turn's
author) before the turn's words.  An export that drops, reorders or
merges turns, or loses who said what, fails here whatever its layout."
  (gmacs-test-require-api 'gmacs-export-chat-markdown 'gmacs-node-text)
  (gmacs-test-with-fixture "agent-shell-convo"
    (let* ((model (gmacs-test-extract (current-buffer)
                                      (gmacs-test-export--whole-region)))
           (prompt (and (boundp 'comint-prompt-regexp)
                        (symbol-value 'comint-prompt-regexp)))
           (turns (gmacs-test-export--collect-turns model))
           (first-user (cl-position "user" turns
                                    :key (lambda (turn) (plist-get turn :role))
                                    :test #'equal))
           (conversation (and first-user (nthcdr first-user turns))))
      (should (equal "chat" (gmacs-test-model-category model)))
      (should first-user)
      (gmacs-test-export--call-with-temp-dir
       (lambda (dir)
         (let ((path (expand-file-name "convo.md" dir)))
           (gmacs-test-call 'gmacs-export-chat-markdown (current-buffer) path)
           (let* ((tokens (gmacs-test-export--heading-tokens
                           (gmacs-test-export--read path)))
                  (words (vconcat (mapcar #'car tokens)))
                  (cursor 0)
                  (index first-user)
                  (speaker nil)
                  (checked nil))
             (dolist (turn conversation)
               (let* ((role (plist-get turn :role))
                      (side (if (equal role "user") 'user 'other))
                      (content (gmacs-test-export--turn-content turn prompt))
                      (start cursor))
                 ;; A turn with no words of its own (the bare trailing
                 ;; prompt) has nothing to keep and nothing to announce.
                 (when (> (length content) 0)
                   (unless (eq side speaker)
                     (let* ((author (plist-get turn :author))
                            (names (append
                                    (cdr (assq side
                                               gmacs-test-export--speaker-names))
                                    (and (stringp author)
                                         (append (gmacs-test-export--words
                                                  author)
                                                 nil))))
                            (heading
                             (cl-position-if
                              (lambda (token)
                                (and (cdr token) (member (car token) names)))
                              tokens :start cursor)))
                       (should (equal (list index role :announced t)
                                      (list index role :announced
                                            (and heading t))))
                       (setq start (1+ heading))))
                   (let ((end (gmacs-test-export--subsequence-end
                               content words start)))
                     (should (equal (list index role :content-in-order t)
                                    (list index role :content-in-order
                                          (and end t))))
                     (push side checked)
                     (setq cursor end
                           speaker side))))
               (setq index (1+ index)))
             ;; Both sides spoke, so the walk above was not vacuous.
             (should (memq 'user checked))
             (should (memq 'other checked)))))))))

(ert-deftest gmacs-test-export-chat-buffer-reports-path ()
  "Exporting a chat buffer reports where the Markdown went.
The reported path is a new .md file in the export directory, which is
created, its size is the reported :bytes, and its content is exactly
what `gmacs-export-chat-markdown' writes for the same buffer."
  (gmacs-test-require-api 'gmacs-export-buffer 'gmacs-export-chat-markdown)
  (gmacs-test-with-fixture "agent-shell-convo"
    (gmacs-test-export--with-export-dir (dir root)
      (should-not (file-exists-p dir))
      (let* ((value (gmacs-test-export--export (current-buffer) "markdown"))
             (path (gmacs-test-export--check-reported value "markdown" dir))
             (direct (expand-file-name "direct.md" root)))
        (gmacs-test-call 'gmacs-export-chat-markdown (current-buffer) direct)
        (should (equal (gmacs-test-export--md-normalize
                        (gmacs-test-export--read direct))
                       (gmacs-test-export--md-normalize
                        (gmacs-test-export--read path))))))))

;;;; File names

(ert-deftest gmacs-test-export-file-name-is-sanitised ()
  "The file name is the buffer name reduced to [A-Za-z0-9._-].
The buffer name's words survive in order, the file lands directly in the
export directory, and a buffer name built to climb out of it does not:
nothing is created anywhere else under the temporary root."
  (gmacs-test-require-api 'gmacs-export-buffer)
  (gmacs-test-export--with-export-dir (dir root)
    (dolist (name '("gmacs-test-export Notes: Q3/plan *draft* \u00fc\u00df"
                    "../../gmacs-test-export-escape"
                    "/tmp/gmacs-test-export-abs"
                    "gmacs-test-export ~/x\\y|z?<>\"'`$(rm)"))
      (gmacs-test-export--with-org-buffer name gmacs-test-export--probe-org
        (let* ((value (gmacs-test-export--export (current-buffer) "html"))
               (path (gmacs-test-export--check-reported value "html" dir))
               (base (file-name-nondirectory path))
               (stem (file-name-sans-extension base)))
          (should (equal (list name base t)
                         (list name base
                               (and (string-match-p
                                     "\\`[A-Za-z0-9._-]+\\'" base)
                                    t))))
          (should-not (string-empty-p stem))
          (should (gmacs-test-export--subsequence-end
                   (vconcat
                    (seq-filter (lambda (w) (string-match-p "\\`[a-z0-9]+\\'" w))
                                (gmacs-test-export--words (buffer-name))))
                   (gmacs-test-export--words stem)
                   0)))))
    ;; A name already inside the set, exported where nothing is in the
    ;; way, is used exactly: no stray suffix, prefix or case change.
    (let ((safe "gmacs-test-export_Safe.name-v2"))
      (gmacs-test-export--with-org-buffer safe gmacs-test-export--probe-org
        (should (equal safe (buffer-name)))
        (should (equal (concat safe ".html")
                       (file-name-nondirectory
                        (gmacs-test-export--check-reported
                         (gmacs-test-export--export (current-buffer) "html")
                         "html" dir))))))
    (let ((out (gmacs-test-export--true-dir dir)))
      (dolist (file (gmacs-test-export--files-under root))
        (should (equal (list file :inside out)
                       (list file :inside
                             (and (string-prefix-p out file) out))))))
    (should (= 5 (length (directory-files dir nil "\\.html\\'"))))))

(ert-deftest gmacs-test-export-never-overwrites ()
  "An existing file is never overwritten; a numeric suffix is added.
A file already sitting at the would-be name keeps its content, and three
exports of the same buffer land in three distinct files whose names are
the stem plus a number."
  (gmacs-test-require-api 'gmacs-export-buffer)
  (gmacs-test-export--with-export-dir (dir)
    (let* ((name "gmacs-test-export-unique")
           (taken (expand-file-name (concat name ".html") dir))
           (sentinel "SENTINEL: the user's own file, not an export.\n"))
      (gmacs-test-export--write taken sentinel)
      (gmacs-test-export--with-org-buffer name gmacs-test-export--probe-org
        (should (equal name (buffer-name)))
        (let* ((paths
                (cl-loop repeat 3
                         collect (gmacs-test-export--check-reported
                                  (gmacs-test-export--export
                                   (current-buffer) "html")
                                  "html" dir)))
               (pattern (concat "\\`" (regexp-quote name)
                                "[-_.]?\\([0-9]+\\)\\.html\\'"))
               (suffixes
                (mapcar (lambda (path)
                          (let ((base (file-name-nondirectory path)))
                            (should (equal (list base :numbered t)
                                           (list base :numbered
                                                 (and (string-match pattern base)
                                                      t))))
                            (match-string 1 base)))
                        paths)))
          (should (equal sentinel (gmacs-test-export--read taken)))
          (should-not (member (file-truename taken)
                              (mapcar #'file-truename paths)))
          (should (= 3 (length (seq-uniq (mapcar #'file-truename paths)))))
          (should (= 3 (length (seq-uniq suffixes))))
          (let ((first (gmacs-test-export--read (car paths))))
            (should (string-search "First heading" first))
            (dolist (path (cdr paths))
              (should (equal (gmacs-test-export--mask-volatile first)
                             (gmacs-test-export--mask-volatile
                              (gmacs-test-export--read path))))))
          (should (= 4 (length (directory-files dir nil "\\.html\\'")))))))))

(ert-deftest gmacs-test-export-refusals-write-nothing ()
  "A format the buffer is not offered is an (:error ...), never a signal.
Neither an unknown format for an Org buffer, nor Markdown for a plain
buffer, nor HTML for a chat (only Markdown is offered for a chat, so
org-export must not be run on it) writes any file."
  (gmacs-test-require-api 'gmacs-export-buffer)
  (gmacs-test-export--with-export-dir (dir root)
    (gmacs-test-export--with-org-buffer "gmacs-test-export-refuse"
        gmacs-test-export--probe-org
      (let ((result (gmacs-test-call 'gmacs-export-buffer
                                     (current-buffer) "pdf")))
        (should (eq :error (car-safe result)))
        (should (stringp (plist-get (plist-get result :error) :message)))))
    (gmacs-test-with-fixture "agent-shell-convo"
      (let ((result (gmacs-test-call 'gmacs-export-buffer
                                     (current-buffer) "html")))
        (should (equal (list :html-of-chat :error)
                       (list :html-of-chat (car-safe result))))))
    (let ((plain (generate-new-buffer "gmacs-test-export-plain")))
      (unwind-protect
          (with-current-buffer plain
            (insert "Just some unstructured prose, nothing to export.\n")
            (let ((result (gmacs-test-call 'gmacs-export-buffer plain
                                           "markdown")))
              (should (eq :error (car-safe result)))))
        (gmacs-test--kill-buffer-quietly plain)))
    (should (null (gmacs-test-export--files-under root)))))

;;;; Org export

(defun gmacs-test-export--org-direct (backend)
  "Return the current buffer exported by `org-export-as' with BACKEND.
Babel is off and broken links are marked, so the reference export can
neither run code nor stop on a link."
  (require 'ox)
  (require (intern (format "ox-%s" backend)))
  (let ((org-export-use-babel nil)
        (org-export-with-broken-links 'mark))
    (org-export-as backend)))

(defun gmacs-test-export--org-titles ()
  "Return the headline titles of the current Org buffer, in order."
  (save-excursion
    (goto-char (point-min))
    (let ((titles nil))
      (while (re-search-forward "^\\*+[ \t]+\\(.*?\\)[ \t]*$" nil t)
        (push (match-string-no-properties 1) titles))
      (nreverse titles))))

(defun gmacs-test-export--titles-in-order-p (titles text)
  "Return non-nil when every one of TITLES occurs in TEXT, in order."
  (let ((start 0))
    (seq-every-p (lambda (title)
                   (let ((at (string-search title text start)))
                     (and at (setq start (+ at (length title))))))
                 titles)))

(ert-deftest gmacs-test-export-org-basic-all-formats ()
  "org-basic exports to html, markdown and ascii through org-export.
Each file is the `org-export-as' output of its backend for the same
buffer, with random ids and time stamps masked, carries every headline
title in order, and is reported with its true size.  The three files are
distinct, and `gmacs-export-org' writes the same text to a given path."
  (gmacs-test-require-api 'gmacs-export-buffer 'gmacs-export-org
                          'gmacs-export-formats)
  (gmacs-test-with-fixture "org-basic"
    (should (derived-mode-p 'org-mode))
    (let ((titles (gmacs-test-export--org-titles)))
      (should (>= (length titles) 2))
      (gmacs-test-export--with-export-dir (dir root)
        (should (equal gmacs-test-export--org-formats
                       (sort (gmacs-test-export--format-ids
                              (gmacs-test-call 'gmacs-export-formats
                                               "outline"))
                             #'string<)))
        (let ((seen nil))
          (dolist (entry gmacs-test-export--org-backends)
            (let* ((format (car entry))
                   (value (gmacs-test-export--export (current-buffer) format))
                   (path (gmacs-test-export--check-reported value format dir))
                   (text (gmacs-test-export--read path))
                   (expected (gmacs-test-export--mask-volatile
                              (gmacs-test-export--org-direct (cdr entry))))
                   (direct (expand-file-name (concat "direct-" format) root)))
              (should (equal (list format :titles t)
                             (list format :titles
                                   (and (gmacs-test-export--titles-in-order-p
                                         titles text)
                                        t))))
              (should (equal expected
                             (gmacs-test-export--mask-volatile text)))
              (should-not (file-exists-p direct))
              (let ((bytes (gmacs-test-call 'gmacs-export-org
                                            (current-buffer) format direct)))
                (should (integerp bytes))
                (should (equal (gmacs-test-export--file-size direct) bytes)))
              (should (equal expected
                             (gmacs-test-export--mask-volatile
                              (gmacs-test-export--read direct))))
              (should-not (member (gmacs-test-export--mask-volatile text)
                                  seen))
              (push (gmacs-test-export--mask-volatile text) seen))))))))

;;;; Over the protocol and over HTTP

(ert-deftest gmacs-test-export-protocol-message-maps-to-export ()
  "The `export' message writes what `gmacs-export-buffer' writes.
Over a real WebSocket, after `hello', an `export' of an Org buffer as
ascii is answered by one `exported' echoing the seq, whose path is a new
file in the export directory of the reported size and format; the same
buffer exported directly yields a second, distinct file with the same
text (TESTING.org 5, command mapping)."
  (gmacs-test-require-api 'gmacs-export-buffer 'gmacs-protocol-handle)
  (gmacs-test-export--with-export-dir (dir)
    (gmacs-test-export--with-org-buffer "gmacs-test-export-wire"
        gmacs-test-export--probe-org
      (let ((buffer (current-buffer)))
        (gmacs-test-with-server
          (let ((state (gmacs-test-export--ws-connect)))
            (unwind-protect
                (progn
                  (should (gmacs-test-export--pump-until
                           (lambda () (plist-get state :opened))))
                  (gmacs-test-export--ws-send
                   state (list :type "hello" :token (gmacs-test-server-token)
                               :schemaVersion 1 :client "ert" :seq 1))
                  (should (equal "ready"
                                 (plist-get (gmacs-test-export--ws-reply
                                             state 1)
                                            :type)))
                  (gmacs-test-export--ws-send
                   state (list :type "export" :buffer (buffer-name buffer)
                               :format "ascii" :seq 9))
                  (let* ((reply (gmacs-test-export--ws-reply state 9))
                         (value (list :path (plist-get reply :path)
                                      :format (plist-get reply :format)
                                      :bytes (plist-get reply :bytes))))
                    (should (equal "exported" (plist-get reply :type)))
                    (let* ((wire (gmacs-test-export--check-reported
                                  value "ascii" dir))
                           (local (gmacs-test-export--check-reported
                                   (gmacs-test-export--export buffer "ascii")
                                   "ascii" dir)))
                      (should-not (equal (file-truename wire)
                                         (file-truename local)))
                      (should (string-search "First heading"
                                             (gmacs-test-export--read wire)))
                      (should (equal (gmacs-test-export--mask-volatile
                                      (gmacs-test-export--read local))
                                     (gmacs-test-export--mask-volatile
                                      (gmacs-test-export--read wire))))))
                  ;; A format the buffer is not offered is answered by an
                  ;; error echoing the seq, never by `exported', and
                  ;; writes nothing.
                  (let ((before (directory-files dir nil "\\`[^.]")))
                    (gmacs-test-export--ws-send
                     state (list :type "export" :buffer (buffer-name buffer)
                                 :format "pdf" :seq 10))
                    (let ((reply (gmacs-test-export--ws-reply state 10)))
                      (should (equal "error" (plist-get reply :type)))
                      (should (stringp (plist-get reply :message))))
                    (should (equal before
                                   (directory-files dir nil "\\`[^.]")))))
              (gmacs-test-export--ws-dispose state))))))))

(ert-deftest gmacs-test-export-file-never-served-over-http ()
  "API.org 10.13: no exported file is ever served over HTTP.
After a real export, GETs for the file's name, its absolute path, its
path relative to the asset directory, and encoded and traversal variants
of each are all answered 404 by a running server (400 is also accepted
for targets that decode to a NUL, which the parser may refuse before
routing), and no response body carries the file's content.  /favicon.ico answering 204 on the same
client proves the server is reachable, so the 404s are not vacuous."
  (gmacs-test-require-api 'gmacs-export-buffer 'gmacs-server-start)
  (let ((marker (format "GMACS-TEST-EXPORT-MARKER-%s"
                        (md5 (format "%s%s" (float-time) (random))))))
    (gmacs-test-export--with-export-dir (dir)
      (gmacs-test-export--with-org-buffer "gmacs-test-export-served"
          (concat gmacs-test-export--probe-org "\n" marker "\n")
        (gmacs-test-with-server
          (let* ((path (gmacs-test-export--check-reported
                        (gmacs-test-export--export (current-buffer) "html")
                        "html" dir))
                 (true (file-truename path))
                 (base (file-name-nondirectory path))
                 (assets (gmacs-test-server-asset-directory))
                 (relative (file-relative-name true assets))
                 (token (gmacs-test-server-token))
                 (targets
                  (list (concat "/" base)
                        (concat "/" base "?token=" token)
                        (concat "/" (url-hexify-string base))
                        path
                        true
                        (concat path "?token=" token)
                        (concat "/" (url-hexify-string path))
                        (concat "//" (substring path 1))
                        (concat "/" relative)
                        (concat "/" (url-hexify-string relative))
                        (concat "/" (replace-regexp-in-string
                                     "\\.\\." "%2e%2e" relative t t))
                        (concat "/../" base)
                        (concat "/..%2F" base)
                        (concat "/%2e%2e/" base)
                        (concat "/gmacs.css/../" base)
                        (concat "/~/" base)
                        (concat "/." path)))
                 ;; Percent-decoding these yields a NUL, which API.org
                 ;; 6.2's parser may refuse as malformed (400) before
                 ;; routing; either refusal is fine, serving is not.
                 (malformed
                  (list (concat "/" base "%00.css")
                        (concat "/" base "%00")
                        (concat "/%00/.." path))))
            (should (string-search marker (gmacs-test-export--read path)))
            (let ((control (gmacs-test-export--http-get "/favicon.ico")))
              (should (equal 204 (plist-get control :status))))
            (dolist (target targets)
              (let ((response (gmacs-test-export--http-get target)))
                (should (equal (list target 404)
                               (list target (plist-get response :status))))
                (should-not (string-search marker
                                           (or (plist-get response :body)
                                               "")))))
            (dolist (target malformed)
              (let ((response (gmacs-test-export--http-get target)))
                (should (equal (list target :refused t)
                               (list target :refused
                                     (and (memq (plist-get response :status)
                                                '(400 404))
                                          t))))
                (should-not (string-search marker
                                           (or (plist-get response :body)
                                               "")))))))))))

;;;; Reveal

(defun gmacs-test-export--open-program-p (program)
  "Return non-nil when PROGRAM, a string, runs the macOS `open' command."
  (and (stringp program)
       (string-match-p "\\`\\(?:.*/\\)?open\\(?:[ \t]\\|\\'\\)" program)))

(defun gmacs-test-export--runs-open-p (program args)
  "Return non-nil when running PROGRAM with ARGS would run `open'.
That is PROGRAM itself, or a shell PROGRAM handed a command line, after
`shell-command-switch', whose first word or any word after a ; & or |
is `open'."
  (or (gmacs-test-export--open-program-p program)
      (let ((script (cadr (member "-c" (seq-filter #'stringp args)))))
        (and (stringp script)
             (string-match-p
              "\\(?:\\`\\|[;&|]\\)[ \t]*\\(?:[^ \t;&|]*/\\)?open\\(?:[ \t]\\|\\'\\)"
              script)))))

(defun gmacs-test-export--call-guarding-open (fn)
  "Call FN with every way of running a program intercepted.
A program that would run `open' is not run and is recorded instead;
anything else runs normally.  Return the recorded programs, newest
first.  The interception covers `call-process', `call-process-region',
`process-file', `start-process' and `make-process', which between them
underlie `shell-command' and its relatives."
  (let ((opened nil)
        (real-call-process (symbol-function 'call-process))
        (real-call-process-region (symbol-function 'call-process-region))
        (real-start-process (symbol-function 'start-process))
        (real-make-process (symbol-function 'make-process))
        (real-process-file (symbol-function 'process-file)))
    (cl-letf (((symbol-function 'call-process)
               (lambda (program &optional infile destination display &rest args)
                 (if (gmacs-test-export--runs-open-p program args)
                     (progn (push program opened) 0)
                   (apply real-call-process program infile destination display
                          args))))
              ((symbol-function 'call-process-region)
               (lambda (start end program &optional delete destination display
                              &rest args)
                 (if (gmacs-test-export--runs-open-p program args)
                     (progn (push program opened) 0)
                   (apply real-call-process-region start end program delete
                          destination display args))))
              ((symbol-function 'process-file)
               (lambda (program &optional infile buffer display &rest args)
                 (if (gmacs-test-export--runs-open-p program args)
                     (progn (push program opened) 0)
                   (apply real-process-file program infile buffer display
                          args))))
              ((symbol-function 'start-process)
               (lambda (name buffer program &rest args)
                 (if (gmacs-test-export--runs-open-p program args)
                     (progn (push program opened) nil)
                   (apply real-start-process name buffer program args))))
              ((symbol-function 'make-process)
               (lambda (&rest plist)
                 (let ((command (plist-get plist :command)))
                   (if (gmacs-test-export--runs-open-p (car-safe command)
                                                       (cdr-safe command))
                       (progn (push (car command) opened) nil)
                     (apply real-make-process plist))))))
      (funcall fn))
    opened))

(defun gmacs-test-export--kill-new-buffers (before path)
  "Kill every buffer not in BEFORE that is a Dired buffer or visits PATH."
  (dolist (buffer (buffer-list))
    (unless (memq buffer before)
      (when (with-current-buffer buffer
              (or (derived-mode-p 'dired-mode)
                  (and buffer-file-name
                       (equal (file-truename buffer-file-name)
                              (file-truename path)))))
        (gmacs-test--kill-buffer-quietly buffer)))))

(ert-deftest gmacs-test-export-reveal-lands-on-file ()
  "`gmacs-export-reveal' returns t and shows the file in dired.
With the third-party reveal-in-folder command unavailable, API.org 10.13
falls back to `dired-jump', so a dired buffer of the export directory
exists with point on the exported file.  The `open' program is never
run on the way.  Every buffer it opened is killed afterwards."
  (gmacs-test-require-api 'gmacs-export-buffer 'gmacs-export-reveal)
  (require 'dired)
  (gmacs-test-export--with-export-dir (dir)
    (gmacs-test-export--with-org-buffer "gmacs-test-export-reveal"
        gmacs-test-export--probe-org
      (let* ((path (gmacs-test-export--check-reported
                    (gmacs-test-export--export (current-buffer) "html")
                    "html" dir))
             (before (buffer-list))
             (result nil))
        (unwind-protect
            (cl-letf (((symbol-function 'reveal-in-folder) nil)
                      ((symbol-function 'reveal-in-folder-this-buffer) nil))
              (should-not
               (gmacs-test-export--call-guarding-open
                (lambda ()
                  (save-window-excursion
                    (setq result (gmacs-test-call 'gmacs-export-reveal
                                                  path))))))
              (should (eq t result))
              (let ((listing
                     (seq-find
                      (lambda (buffer)
                        (with-current-buffer buffer
                          (and (derived-mode-p 'dired-mode)
                               (stringp dired-directory)
                               (equal (gmacs-test-export--true-dir
                                       dired-directory)
                                      (gmacs-test-export--true-dir dir)))))
                      (buffer-list))))
                (should listing)
                (should (equal (file-truename path)
                               (with-current-buffer listing
                                 (let ((file (dired-get-filename nil t)))
                                   (and file (file-truename file))))))))
          (gmacs-test-export--kill-new-buffers before path))))))

(ert-deftest gmacs-test-export-reveal-goes-through-actions ()
  "With reveal-in-folder available, Reveal runs it via `gmacs-actions-invoke'.
API.org 10.13 routes Reveal through the action layer, the single path
every gesture takes (DESIGN.org D1), so the command filter sees it.  The
two reveal-in-folder commands are replaced by recording stubs; the call
must reach `gmacs-actions-invoke' naming `reveal-in-folder', the stub
must run, `open' must never run, and the result is t."
  (gmacs-test-require-api 'gmacs-export-buffer 'gmacs-export-reveal
                          'gmacs-actions-invoke)
  (gmacs-test-export--with-export-dir (dir)
    (gmacs-test-export--with-org-buffer "gmacs-test-export-reveal-action"
        gmacs-test-export--probe-org
      (let* ((path (gmacs-test-export--check-reported
                    (gmacs-test-export--export (current-buffer) "html")
                    "html" dir))
             (before (buffer-list))
             (real-invoke (symbol-function 'gmacs-actions-invoke))
             (invoked nil)
             (ran nil)
             (result nil))
        (unwind-protect
            (cl-letf (((symbol-function 'reveal-in-folder)
                       (lambda ()
                         (interactive)
                         (push 'reveal-in-folder ran)))
                      ((symbol-function 'reveal-in-folder-this-buffer)
                       (lambda ()
                         (interactive)
                         (push 'reveal-in-folder-this-buffer ran)))
                      ((symbol-function 'gmacs-actions-invoke)
                       (lambda (buffer command args pos)
                         (push command invoked)
                         (funcall real-invoke buffer command args pos))))
              (should-not
               (gmacs-test-export--call-guarding-open
                (lambda ()
                  (save-window-excursion
                    (setq result (gmacs-test-call 'gmacs-export-reveal
                                                  path))))))
              (should (eq t result))
              (should (equal (list :invoked t)
                             (list :invoked
                                   (and (memq 'reveal-in-folder invoked) t))))
              (should ran))
          (gmacs-test-export--kill-new-buffers before path))))))

(provide 'gmacs-test-export)

;;; gmacs-test-export.el ends here
