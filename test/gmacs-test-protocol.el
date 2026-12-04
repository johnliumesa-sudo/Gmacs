;;; gmacs-test-protocol.el --- Tests for the Gmacs view model and protocol  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 7, row feat/protocol: schema round-trip, patch ops
;; by node id, every node carries pos and id.  Beyond the row, this file
;; covers API.org:
;;
;;   3.3      the JSON nil trap through `gmacs-json-encode'/`-decode'
;;   4.1-4.6  constructors, ids as paths, root "r", id stability across an
;;            unrelated edit, `gmacs-dedupe-ids', the single serialiser
;;   7.1-7.3  dispatch of every client-to-server type and the shape of
;;            every server-to-client reply, error codes of 9.4
;;   7.4      patch ops by node id, the mandated application order, and a
;;            property test: apply-ops (old, diff (old, new)) = new over
;;            random edits of temporary buffers.  Every patch is also
;;            applied by this file's own strict reference implementation of
;;            the browser's rule, which refuses an op naming an id that is
;;            gone by the time it applies, so a lenient package
;;            `gmacs-protocol-apply-ops' cannot hide a bad diff
;;   7.5      render triggers coalesce, the render timer is cancelled
;;   6.3      unauthenticated messages are rejected, with a fake client and
;;            over a real WebSocket
;;
;; Command-mapping tests (TESTING.org section 5) run a gesture's command
;; through the protocol and directly on an identical buffer, and compare
;; the resulting text, point and kill ring.
;;
;; How the protocol is exercised.  Most tests drive `gmacs-protocol-handle'
;; with fake client plists.  The transport seam of API.org 6.7 is replaced
;; for the duration of the test only: `gmacs-server-send' records the
;; message after a real `gmacs-json-encode' / `gmacs-json-decode' round
;; trip, so every assertion is about what would actually cross the wire.
;; Buffers are rendered by a test extractor registered through the public
;; registry and forced per buffer with `gmacs-buffer-extractor'; it follows
;; the key recipe of API.org 4.5 (sections keyed by title, lines by
;; position) so the patch tests do not depend on which real extractors
;; have landed.  Two tests use a real server and a real `websocket'
;; client.
;;
;; Nothing here writes outside `temporary-file-directory': the custom
;; file, the export directory and `user-emacs-directory' are bound to
;; temporary directories wherever a handler might write, the kill ring and
;; the system clipboard are shielded, and every buffer, timer and
;; extractor registration is removed in `unwind-protect'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

;;;; Declarations

;; Package variables this file let-binds.  Declaring them special here makes
;; the bindings dynamic even when the package is not loaded at compile time.
(defvar gmacs-buffer-extractor)
(defvar gmacs-command-filter-functions)
(defvar gmacs-patch-max-ops)
(defvar gmacs-id-max-length)
(defvar gmacs-custom-file)
(defvar gmacs-advanced-mode)
(defvar gmacs-export-directory)
(defvar org-startup-folded)
(defvar recentf-exclude)

(declare-function gmacs-json-encode "gmacs-core" (value))
(declare-function gmacs-json-decode "gmacs-core" (string))
(declare-function gmacs-node-document "gmacs-core" (&rest args))
(declare-function gmacs-node-section "gmacs-core" (&rest args))
(declare-function gmacs-node-paragraph "gmacs-core" (&rest args))
(declare-function gmacs-node-line "gmacs-core" (&rest args))
(declare-function gmacs-node-code "gmacs-core" (&rest args))
(declare-function gmacs-node-table "gmacs-core" (&rest args))
(declare-function gmacs-node-chat "gmacs-core" (&rest args))
(declare-function gmacs-node-diff "gmacs-core" (&rest args))
(declare-function gmacs-node-chart "gmacs-core" (&rest args))
(declare-function gmacs-node-button "gmacs-core" (&rest args))
(declare-function gmacs-node-html "gmacs-core" (&rest args))
(declare-function gmacs-span "gmacs-core" (&rest args))
(declare-function gmacs-row "gmacs-core" (&rest args))
(declare-function gmacs-turn "gmacs-core" (&rest args))
(declare-function gmacs-diff-file "gmacs-core" (&rest args))
(declare-function gmacs-diff-hunk "gmacs-core" (&rest args))
(declare-function gmacs-diff-line "gmacs-core" (&rest args))
(declare-function gmacs-action "gmacs-core" (&rest args))
(declare-function gmacs-extraction "gmacs-core" (&rest args))
(declare-function gmacs-make-model "gmacs-core" (&rest args))
(declare-function gmacs-make-id "gmacs-core" (parent-id key))
(declare-function gmacs-pos-key "gmacs-core" (pos))
(declare-function gmacs-id-sanitize "gmacs-core" (s))
(declare-function gmacs-dedupe-ids "gmacs-core" (root))
(declare-function gmacs-model-to-json "gmacs-core" (model))
(declare-function gmacs-model-view "gmacs-core" (model))
(declare-function gmacs-extract "gmacs-core" (buffer &optional region))
(declare-function gmacs-register-extractor "gmacs-core" (name &rest args))
(declare-function gmacs-unregister-extractor "gmacs-core" (name))
(declare-function gmacs-extractor-get "gmacs-core" (name))
(declare-function gmacs-server-stop "gmacs-server" ())
(declare-function gmacs-server-running-p "gmacs-server" ())
(declare-function gmacs-protocol-handle "gmacs-protocol" (client message))
(declare-function gmacs-protocol-register-handler "gmacs-protocol" (type fn))
(declare-function gmacs-protocol-handlers "gmacs-protocol" ())
(declare-function gmacs-protocol-detach "gmacs-protocol" (client))
(declare-function gmacs-protocol-send-error "gmacs-protocol"
                  (client code message &optional detail seq fatal))
(declare-function gmacs-protocol-diff-models "gmacs-protocol" (old new))
(declare-function gmacs-protocol-apply-ops "gmacs-protocol" (model ops))
(declare-function gmacs-protocol-notify-change "gmacs-protocol" (buffer))
(declare-function gmacs-protocol-render-dirty "gmacs-protocol" ())
(declare-function gmacs-protocol-install-hooks "gmacs-protocol" ())
(declare-function gmacs-protocol-remove-hooks "gmacs-protocol" ())
(declare-function websocket-open "websocket" (url &rest args))
(declare-function websocket-send-text "websocket" (websocket text))
(declare-function websocket-openp "websocket" (websocket))
(declare-function websocket-close "websocket" (websocket))
(declare-function websocket-frame-text "websocket" (frame))
(declare-function org-move-subtree-down "org" (&optional arg))

;;;; Contract constants

(defconst gmacs-test-protocol--error-codes
  '("bad-token" "bad-origin" "bad-host" "bad-peer" "schema-mismatch"
    "not-authenticated" "unknown-type" "unknown-setting" "no-such-buffer"
    "no-such-layout" "unbound-key" "unknown-command" "command-denied"
    "command-failed" "advanced-only" "extract-failed" "export-failed"
    "internal")
  "The complete error-code list of API.org 9.4.")

(defconst gmacs-test-protocol--client-types
  '("hello" "attach" "detach" "list-buffers" "invoke" "key" "set-setting"
    "save-layout" "export"
    "list-layouts" "load-layout" "delete-layout" "list-sessions"
    "set-extractor" "eval" "ping")
  "Every client-to-server type of API.org 7.2, reserved ones included.")

(defconst gmacs-test-protocol--container-fields
  '(:children :spans :rows :turns :files :hunks :lines)
  "Fields of API.org 4.2 holding child nodes that carry :id and :pos.
:series is absent on purpose: `gmacs-series' takes no :pos (API.org 4.3).")

(defconst gmacs-test-protocol--token "gmacs-test-protocol-token-0123456789"
  "The session token the fake transport accepts.")

(defconst gmacs-test-protocol--extractor 'gmacs-test-protocol-extractor
  "Name of the test extractor registered for the duration of a test.")

;;;; The test extractor (API.org 4.5 key recipe)

(defvar gmacs-test-protocol--extract-count 0
  "Number of times the test extractor has run.")

(defvar gmacs-test-protocol--items nil
  "Items still to be consumed by `gmacs-test-protocol--build'.")

(defun gmacs-test-protocol--scan (start end)
  "Return the heading and line items of the current buffer in START..END.
A heading is (heading LEVEL TITLE POS); any other line is (line BOL EOL)."
  (save-excursion
    (goto-char start)
    (let ((items nil))
      (while (< (point) end)
        (let ((bol (point))
              (eol (min end (line-end-position))))
          (if (looking-at "\\(\\*+\\) \\(.*\\)$")
              (push (list 'heading (length (match-string-no-properties 1))
                          (match-string-no-properties 2) bol)
                    items)
            (push (list 'line bol eol) items))
          (forward-line 1)
          (when (= (point) bol) (goto-char end))))
      (nreverse items))))

(defun gmacs-test-protocol--line-node (parent-id bol eol)
  "Return a line node under PARENT-ID for the text BOL..EOL."
  (let ((id (gmacs-make-id parent-id (gmacs-pos-key bol))))
    (gmacs-node-line
     :id id :pos bol
     :spans (if (< bol eol)
                (vector (gmacs-span :id (gmacs-make-id id (format "s%d" bol))
                                    :pos bol
                                    :text (buffer-substring-no-properties
                                           bol eol)))
              (vector)))))

(defun gmacs-test-protocol--build (parent-id level)
  "Consume the items belonging under a heading of LEVEL; return a vector.
PARENT-ID is the id of the node the children hang from."
  (let ((out nil))
    (while (and gmacs-test-protocol--items
                (let ((item (car gmacs-test-protocol--items)))
                  (or (eq (car item) 'line) (> (nth 1 item) level))))
      (let ((item (pop gmacs-test-protocol--items)))
        (if (eq (car item) 'line)
            (push (gmacs-test-protocol--line-node parent-id (nth 1 item)
                                                  (nth 2 item))
                  out)
          (let* ((lvl (nth 1 item))
                 (title (nth 2 item))
                 (pos (nth 3 item))
                 (id (gmacs-make-id parent-id
                                    (if (string-empty-p title)
                                        (gmacs-pos-key pos)
                                      title))))
            (push (gmacs-node-section
                   :id id :pos pos :level lvl :title title
                   :children (gmacs-test-protocol--build id lvl))
                  out)))))
    (vconcat (nreverse out))))

(defun gmacs-test-protocol--extract (buffer region)
  "Test extractor: outline of BUFFER over REGION per the API.org 4.5 recipe."
  (with-current-buffer buffer
    (setq gmacs-test-protocol--extract-count
          (1+ gmacs-test-protocol--extract-count))
    (let* ((start (plist-get region :start))
           (end (plist-get region :end))
           (gmacs-test-protocol--items (gmacs-test-protocol--scan start end)))
      (gmacs-extraction
       :view (gmacs-node-document :id "r" :pos start
                                  :children (gmacs-test-protocol--build "r" 0))
       :category "outline"
       :confidence 1.0
       :actions (vector (gmacs-action :id "upcase-word" :label "Upcase word"))))))

;;;; Commands used by the command-mapping tests

(defun gmacs-test-protocol--insert-marker ()
  "Insert the marker text \"<Z>\" at point.  A command for key tests."
  (interactive)
  (insert "<Z>"))

(defun gmacs-test-protocol--failing-command ()
  "Signal an error.  A command for the command-failed test."
  (interactive)
  (error "Deliberate failure from the Gmacs protocol tests"))

(defvar gmacs-test-protocol--eval-canary nil
  "Set by the eval test's form only if the form is wrongly evaluated.")

;;;; Environment: extractor, buffers, timers

(defvar gmacs-test-protocol--buffers nil
  "Buffers created by the current test, killed when it ends.")

(defun gmacs-test-protocol--render-timer-p (timer)
  "Return non-nil when TIMER would run `gmacs-protocol-render-dirty'."
  (let ((function (timer--function timer)))
    (if (symbolp function)
        (eq function 'gmacs-protocol-render-dirty)
      (let ((print-length nil) (print-level 6))
        (string-match-p "gmacs-protocol-render-dirty"
                        (prin1-to-string function))))))

(defun gmacs-test-protocol--render-timers ()
  "Return every pending timer that would run a Gmacs render."
  (seq-filter #'gmacs-test-protocol--render-timer-p
              (append timer-list timer-idle-list)))

(defun gmacs-test-protocol--cancel-render-timers ()
  "Cancel every pending Gmacs render timer."
  (mapc #'cancel-timer (gmacs-test-protocol--render-timers)))

(defun gmacs-test-protocol--register ()
  "Register the test extractor through the public registry."
  (gmacs-register-extractor gmacs-test-protocol--extractor
                            :probe (lambda (_buffer) nil)
                            :extract #'gmacs-test-protocol--extract
                            :priority 121
                            :category "outline"
                            :label "Gmacs protocol test extractor"))

(defun gmacs-test-protocol--call-with-env (fn)
  "Call FN with the test extractor registered and cleanup guaranteed.
Buffers made by `gmacs-test-protocol--make-buffer' are killed, render
timers are cancelled and the extractor is unregistered afterwards.
The warnings `gmacs-log' raises on purpose here (refused clients,
failing extractors) are kept out of a *Warnings* buffer, which would
otherwise outlive the test."
  (gmacs-test-require-api 'gmacs-register-extractor 'gmacs-unregister-extractor
                          'gmacs-extractor-get 'gmacs-extract
                          'gmacs-extraction 'gmacs-node-document
                          'gmacs-node-section 'gmacs-node-line 'gmacs-span
                          'gmacs-action 'gmacs-make-id 'gmacs-pos-key
                          'gmacs-json-encode 'gmacs-json-decode)
  (let ((gmacs-test-protocol--buffers nil)
        (warning-minimum-log-level :emergency)
        (registered nil))
    (cl-letf (((symbol-function 'browse-url) #'ignore))
      (unwind-protect
          (progn
            (unless (gmacs-extractor-get gmacs-test-protocol--extractor)
              (gmacs-test-protocol--register)
              (setq registered t))
            (funcall fn))
        (mapc #'gmacs-test--kill-buffer-quietly gmacs-test-protocol--buffers)
        (gmacs-test-protocol--cancel-render-timers)
        (when registered
          (gmacs-unregister-extractor gmacs-test-protocol--extractor))))))

(defmacro gmacs-test-protocol--with-env (&rest body)
  "Run BODY with the test extractor registered; clean up afterwards."
  (declare (indent 0) (debug t))
  `(gmacs-test-protocol--call-with-env (lambda () ,@body)))

(defun gmacs-test-protocol--make-buffer (text &optional mode unforced name)
  "Return a fresh buffer holding TEXT, killed when the test ends.
MODE, when non-nil, is a major mode run with its hooks delayed (and so
never run).  Unless UNFORCED, the buffer is forced to the test extractor
through `gmacs-buffer-extractor'.  NAME defaults to gmacs-test-protocol.
Point is left at the start."
  (let ((buffer (generate-new-buffer (or name "gmacs-test-protocol"))))
    (push buffer gmacs-test-protocol--buffers)
    (with-current-buffer buffer
      (when mode
        (let ((org-startup-folded nil))
          (delay-mode-hooks (funcall mode))))
      (insert text)
      (goto-char (point-min))
      (unless unforced
        (setq-local gmacs-buffer-extractor gmacs-test-protocol--extractor))
      (set-buffer-modified-p nil))
    buffer))

(defun gmacs-test-protocol--whole (buffer)
  "Return the region plist covering all of BUFFER."
  (with-current-buffer buffer
    (list :start (point-min) :end (point-max) :bufferEnd (point-max))))

(defun gmacs-test-protocol--wire (value)
  "Return VALUE after a round trip through the wire encoding."
  (gmacs-json-decode (gmacs-json-encode value)))

(defun gmacs-test-protocol--sans-session (model)
  "Return MODEL's top-level fields other than :session, as a plist."
  (cl-loop for (key value) on model by #'cddr
           unless (eq key :session) append (list key value)))

(defun gmacs-test-protocol--fresh-view (buffer)
  "Return the wire form of a fresh extraction's view of BUFFER."
  (plist-get (gmacs-test-protocol--wire (gmacs-extract buffer)) :view))

(defun gmacs-test-protocol--text (buffer)
  "Return BUFFER's text without properties."
  (with-current-buffer buffer
    (buffer-substring-no-properties (point-min) (point-max))))

(defun gmacs-test-protocol--point (buffer)
  "Return BUFFER's point."
  (with-current-buffer buffer (point)))

;;;; Walking models independently of the package

(defun gmacs-test-protocol--walk (node fn &optional parent)
  "Call FN with every node at or below NODE, and its PARENT, pre-order.
Children are found through `gmacs-test-protocol--container-fields', not
through the package, so a package traversal bug cannot hide a node."
  (funcall fn node parent)
  (dolist (field gmacs-test-protocol--container-fields)
    (let ((kids (plist-get node field)))
      (when (vectorp kids)
        (mapc (lambda (child) (gmacs-test-protocol--walk child fn node))
              kids)))))

(defun gmacs-test-protocol--all-ids (view)
  "Return the ids of every node in VIEW, in document order."
  (let ((ids nil))
    (gmacs-test-protocol--walk view (lambda (node _p)
                                      (push (plist-get node :id) ids)))
    (nreverse ids)))

(defun gmacs-test-protocol--find (view id)
  "Return the node of VIEW whose id is ID, or nil."
  (catch 'found
    (gmacs-test-protocol--walk view (lambda (node _p)
                                      (when (equal (plist-get node :id) id)
                                        (throw 'found node))))
    nil))

(defun gmacs-test-protocol--section (view title)
  "Return the first section of VIEW titled TITLE, or nil."
  (catch 'found
    (gmacs-test-protocol--walk
     view (lambda (node _p)
            (when (and (equal (plist-get node :type) "section")
                       (equal (plist-get node :title) title))
              (throw 'found node))))
    nil))

(defun gmacs-test-protocol--strip-dedupe (id)
  "Return ID without a trailing ~N dedupe suffix."
  (replace-regexp-in-string "~[0-9]+\\'" "" id))

(defun gmacs-test-protocol--check-nodes (view)
  "Assert every node of VIEW carries :id and :pos, ids unique and pathlike.
The root must be a document with id \"r\".  A child's id must extend its
parent's id with \"/\" (the parent's dedupe suffix aside) unless it is a
length-capped hash id of API.org 4.5."
  (should (equal "document" (plist-get view :type)))
  (should (equal "r" (plist-get view :id)))
  (let ((seen (make-hash-table :test 'equal)))
    (gmacs-test-protocol--walk
     view
     (lambda (node parent)
       (let ((id (plist-get node :id)))
         (ert-info ((format "node %S" (seq-take node 6)))
           (should (and (stringp id) (not (string-empty-p id))))
           (should (integerp (plist-get node :pos)))
           (should (>= (plist-get node :pos) 1))
           (should-not (gethash id seen))
           (puthash id t seen)
           (when parent
             (let ((prefix (concat (gmacs-test-protocol--strip-dedupe
                                    (plist-get parent :id))
                                   "/")))
               (should (or (string-prefix-p prefix id)
                           (string-match-p "\\`h[0-9a-f]\\{16\\}\\(~[0-9]+\\)?\\'"
                                           id)))))))))))

;;;; The fake transport

(defvar gmacs-test-protocol--sent nil
  "Messages the protocol sent, newest first, as plists.
Each is (:to CLIENT-ID :json STRING :msg DECODED).")

(defvar gmacs-test-protocol--closed nil
  "Ids of clients the protocol closed, newest first.")

(defvar gmacs-test-protocol--clients nil
  "The clients `gmacs-server-clients' reports during a fake session.")

(defun gmacs-test-protocol--make-client (id)
  "Return a fresh client plist shaped as in API.org 6.7, named ID."
  (list :ws (make-symbol (concat "gmacs-test-ws-" id))
        :id id :buffer nil :model nil :advanced :false
        :opened (float-time)))

(defun gmacs-test-protocol--fake-send (client plist)
  "Record PLIST as sent to CLIENT, after a real wire round trip.  Return t."
  (let ((json (gmacs-json-encode plist)))
    (push (list :to (plist-get client :id) :json json
                :msg (gmacs-json-decode json))
          gmacs-test-protocol--sent)
    t))

(defun gmacs-test-protocol--fake-close (client &optional _reason)
  "Record that CLIENT was closed and drop it from the live list.  Return t."
  (push (plist-get client :id) gmacs-test-protocol--closed)
  (setq gmacs-test-protocol--clients
        (seq-remove (lambda (c) (equal (plist-get c :id) (plist-get client :id)))
                    gmacs-test-protocol--clients))
  t)

(defun gmacs-test-protocol--check-wire (entry)
  "Assert the sent message ENTRY obeys API.org 3.3, 7.1 and 9.4."
  (let ((json (plist-get entry :json))
        (msg (plist-get entry :msg)))
    (ert-info ((format "wire message %s" (truncate-string-to-width json 300)))
      (should (stringp (plist-get msg :type)))
      ;; An elisp nil in a value position serialises as {} (API.org 3.3).
      (should-not (string-match-p ":{}" json))
      (when (equal (plist-get msg :type) "error")
        (should (member (plist-get msg :code) gmacs-test-protocol--error-codes))
        (should (stringp (plist-get msg :message)))
        (should (memq (plist-get msg :fatal) '(t :false)))))))

(defun gmacs-test-protocol--received (client)
  "Return the decoded messages sent to CLIENT, oldest first, each checked."
  (let ((entries (seq-filter (lambda (e) (equal (plist-get e :to)
                                                (plist-get client :id)))
                             (reverse gmacs-test-protocol--sent))))
    (mapc #'gmacs-test-protocol--check-wire entries)
    (mapcar (lambda (e) (plist-get e :msg)) entries)))

(defun gmacs-test-protocol--types (client)
  "Return the types of the messages sent to CLIENT, oldest first."
  (mapcar (lambda (m) (plist-get m :type)) (gmacs-test-protocol--received client)))

(defun gmacs-test-protocol--clear ()
  "Forget every recorded message."
  (setq gmacs-test-protocol--sent nil))

(defun gmacs-test-protocol--send (client plist)
  "Deliver PLIST from CLIENT as the browser would; return the handler value.
PLIST is encoded and decoded first, so the handler sees exactly what
`gmacs-json-decode' makes of the JSON (vectors, :null, :false)."
  (gmacs-protocol-handle client (gmacs-test-protocol--wire plist)))

(defun gmacs-test-protocol--hello (client &optional seq)
  "Authenticate CLIENT with a valid `hello' carrying SEQ, then clear the log."
  (gmacs-test-protocol--send client (list :type "hello"
                                          :token gmacs-test-protocol--token
                                          :schemaVersion 1 :client "ert"
                                          :seq (or seq 1)))
  (should (equal "ready" (car (gmacs-test-protocol--types client))))
  (gmacs-test-protocol--clear))

(defun gmacs-test-protocol--fake-broadcast (plist)
  "Send PLIST to every fake client.  Return the count."
  (dolist (c gmacs-test-protocol--clients)
    (gmacs-test-protocol--fake-send c plist))
  (length gmacs-test-protocol--clients))

(defun gmacs-test-protocol--call-with-session (count fn)
  "Call FN with COUNT fake clients and the transport seam replaced.
`gmacs-server-send', `gmacs-server-broadcast', `gmacs-server-clients',
`gmacs-server-close-client' and `gmacs-server-token-valid-p' are
replaced for the duration of FN only.  The command filter starts empty.
`user-emacs-directory' is a fresh temporary directory, removed afterwards,
so a handler that reaches the session registry or the layout store
\(API.org 10.11, 10.12) never reads or prunes the real ~/.emacs.d/gmacs.
The warnings `gmacs-log' raises for deliberately refused clients are
kept out of a *Warnings* buffer, which would otherwise outlive the test."
  (gmacs-test-require-api 'gmacs-protocol-handle 'gmacs-protocol-detach
                          'gmacs-server-send 'gmacs-server-clients
                          'gmacs-server-close-client
                          'gmacs-server-token-valid-p)
  (let* ((home (file-name-as-directory
                (make-temp-file "gmacs-test-protocol-home-" t)))
         (user-emacs-directory home)
         (warning-minimum-log-level :emergency)
         (recentf-exclude (list "."))
         (gmacs-test-protocol--sent nil)
         (gmacs-test-protocol--closed nil)
         (gmacs-test-protocol--clients
          (cl-loop for i from 1 to count
                   collect (gmacs-test-protocol--make-client (format "c%d" i))))
         (all gmacs-test-protocol--clients)
         (gmacs-command-filter-functions nil)
         (current-prefix-arg nil))
    (cl-letf (((symbol-function 'gmacs-server-send)
               #'gmacs-test-protocol--fake-send)
              ((symbol-function 'gmacs-server-broadcast)
               #'gmacs-test-protocol--fake-broadcast)
              ((symbol-function 'gmacs-server-clients)
               (lambda () gmacs-test-protocol--clients))
              ((symbol-function 'gmacs-server-close-client)
               #'gmacs-test-protocol--fake-close)
              ((symbol-function 'gmacs-server-token-valid-p)
               (lambda (string) (equal string gmacs-test-protocol--token))))
      (unwind-protect
          (apply fn all)
        (dolist (client all) (ignore-errors (gmacs-protocol-detach client)))
        (gmacs-test-protocol--cancel-render-timers)
        (gmacs-test-protocol--kill-visiting home)
        (delete-directory home t)))))

(defmacro gmacs-test-protocol--with-session (clients &rest body)
  "Run BODY with fake CLIENTS, a list of variable names, bound.
The transport is replaced by a recorder; see
`gmacs-test-protocol--call-with-session'."
  (declare (indent 1) (debug t))
  `(gmacs-test-protocol--call-with-session ,(length clients)
                                           (lambda ,clients ,@body)))

(defmacro gmacs-test-protocol--with-sandbox (dir &rest body)
  "Run BODY with DIR bound to a fresh temporary directory, removed after.
`user-emacs-directory', `gmacs-custom-file', `custom-file' and
`gmacs-export-directory' all point inside DIR, and buffers visiting
files there are killed afterwards.  `recentf-exclude' rejects every
file, so visiting the temporary custom file cannot reach the user's
recentf list (and through it, a file under ~/.emacs.d)."
  (declare (indent 1) (debug t))
  (let ((root (make-symbol "root")))
    `(let* ((,root (file-name-as-directory
                    (make-temp-file "gmacs-test-protocol-" t)))
            (recentf-exclude (list "."))
            (user-emacs-directory ,root)
            (gmacs-custom-file (expand-file-name "gmacs-settings.el" ,root))
            (custom-file gmacs-custom-file)
            (gmacs-export-directory (expand-file-name "exports/" ,root)))
       (unwind-protect
           (let ((,dir ,root))
             ,@body)
         (gmacs-test-protocol--kill-visiting ,root)
         (delete-directory ,root t)))))

(defun gmacs-test-protocol--kill-visiting (dir)
  "Kill every buffer visiting a file under DIR."
  (let ((true-dir (file-truename dir)))
    (dolist (buffer (buffer-list))
      (let ((file (buffer-file-name buffer)))
        (when (and file (string-prefix-p true-dir (file-truename file)))
          (gmacs-test--kill-buffer-quietly buffer))))))

(defun gmacs-test-protocol--only-reply (client seq)
  "Assert CLIENT received exactly one message, echoing SEQ; return it."
  (let ((messages (gmacs-test-protocol--received client)))
    (ert-info ((format "messages: %S" (mapcar (lambda (m) (plist-get m :type))
                                              messages)))
      (should (= 1 (length messages))))
    (should (equal seq (plist-get (car messages) :seq)))
    (car messages)))

(defun gmacs-test-protocol--error-reply (client code seq)
  "Assert CLIENT got exactly one non-fatal error CODE echoing SEQ."
  (let ((msg (gmacs-test-protocol--only-reply client seq)))
    (should (equal "error" (plist-get msg :type)))
    (should (equal code (plist-get msg :code)))
    (should (eq :false (plist-get msg :fatal)))
    msg))

(defun gmacs-test-protocol--refuse-while-running ()
  "Fail rather than disturb a Gmacs server the user is running."
  (when (gmacs-test--server-running-p)
    (error "A Gmacs server is running in this Emacs; refusing to touch its \
hooks or timer")))

;;;; Small model builders for the pure patch tests

(defun gmacs-test-protocol--para (parent pos text)
  "Return a paragraph under PARENT at POS holding one span of TEXT."
  (let ((id (gmacs-make-id parent (gmacs-pos-key pos))))
    (gmacs-node-paragraph
     :id id :pos pos
     :spans (vector (gmacs-span :id (gmacs-make-id id (format "s%d" pos))
                                :pos pos :text text)))))

(defun gmacs-test-protocol--sec (parent pos title &rest children)
  "Return a section under PARENT at POS titled TITLE with CHILDREN.
Each of CHILDREN is a function of the section id returning a node."
  (let ((id (gmacs-make-id parent title)))
    (gmacs-node-section :id id :pos pos :title title
                        :children (vconcat (mapcar (lambda (f) (funcall f id))
                                                   children)))))

(defun gmacs-test-protocol--doc (&rest children)
  "Return a model whose view is a document \"r\" holding CHILDREN."
  (with-temp-buffer
    (gmacs-make-model :buffer (current-buffer)
                      :category "outline" :extractor "test" :confidence 1.0
                      :region (list :start 1 :end 1 :bufferEnd 1)
                      :view (gmacs-node-document :id "r" :pos 1
                                                 :children (vconcat children))
                      :actions (vector))))

(defun gmacs-test-protocol--require-patch-api ()
  "Fail loudly unless the patch functions and model builders exist."
  (gmacs-test-require-api 'gmacs-protocol-diff-models 'gmacs-protocol-apply-ops
                          'gmacs-make-model 'gmacs-model-view
                          'gmacs-node-document 'gmacs-node-section
                          'gmacs-node-paragraph 'gmacs-span 'gmacs-make-id
                          'gmacs-pos-key))

(defun gmacs-test-protocol--locate (root id)
  "Return (PARENT FIELD INDEX) for the node of ROOT whose id is ID.
FIELD is the container field of PARENT holding it.  Return the symbol
`root' when ID is ROOT's own id, nil when no node has that id."
  (if (equal (plist-get root :id) id)
      'root
    (catch 'found
      (gmacs-test-protocol--walk
       root
       (lambda (node _parent)
         (dolist (field gmacs-test-protocol--container-fields)
           (let ((kids (plist-get node field)))
             (when (vectorp kids)
               (dotimes (i (length kids))
                 (when (equal (plist-get (aref kids i) :id) id)
                   (throw 'found (list node field i)))))))))
      nil)))

(defun gmacs-test-protocol--strict-apply (view ops)
  "Apply OPS to a copy of VIEW the way API.org 7.4 says the browser does.
Every remove first, then every insert in ascending index, then every
replace.  Unlike a lenient implementation, signal an error when an op
names an id (or a parent) absent from the tree at the moment it is
applied, or an insert index beyond the parent's child count: the browser
discards such a patch outright, so a diff that produces one is wrong
even when a forgiving `gmacs-protocol-apply-ops' would cope.  This is
the test's own reference implementation, independent of the package."
  (let* ((root (copy-tree view t))
         (ops (append ops nil))
         (kind (lambda (k) (seq-filter (lambda (op) (equal k (plist-get op :op)))
                                       ops))))
    (dolist (op (funcall kind "remove"))
      (let ((at (gmacs-test-protocol--locate root (plist-get op :id))))
        (unless (consp at)
          (error "Remove of %S, which is not in the tree (or is the root)"
                 (plist-get op :id)))
        (pcase-let ((`(,parent ,field ,i) at))
          (let ((kids (append (plist-get parent field) nil)))
            (plist-put parent field
                       (vconcat (seq-take kids i) (seq-drop kids (1+ i))))))))
    (dolist (op (seq-sort-by (lambda (op) (plist-get op :index)) #'<
                             (funcall kind "insert")))
      (let* ((pid (plist-get op :parent))
             (parent (gmacs-test-protocol--find root pid))
             (field (and parent
                         (seq-find (lambda (f) (vectorp (plist-get parent f)))
                                   gmacs-test-protocol--container-fields)))
             (kids (and field (append (plist-get parent field) nil)))
             (index (plist-get op :index)))
        (unless field
          (error "Insert of %S under %S, which is not in the tree"
                 (plist-get op :id) pid))
        (when (gmacs-test-protocol--find root (plist-get op :id))
          (error "Insert of %S, which is already in the tree" (plist-get op :id)))
        (unless (and (integerp index) (<= 0 index (length kids)))
          (error "Insert of %S at index %S of %d children"
                 (plist-get op :id) index (length kids)))
        (plist-put parent field
                   (vconcat (seq-take kids index) (list (plist-get op :node))
                            (seq-drop kids index)))))
    (dolist (op (funcall kind "replace"))
      (let ((at (gmacs-test-protocol--locate root (plist-get op :id))))
        (cond ((eq at 'root) (setq root (plist-get op :node)))
              ((consp at)
               (pcase-let ((`(,parent ,field ,i) at))
                 (aset (plist-get parent field) i (plist-get op :node))))
              (t (error "Replace of %S, which is not in the tree"
                        (plist-get op :id))))))
    root))

(defun gmacs-test-protocol--check-ops (old new ops)
  "Assert OPS is a well-formed patch from model OLD to model NEW.
Only the three op kinds of API.org 7.4 appear; a replace's node carries
the op's id; inserts name a parent present in OLD; removes and replaces
name nodes present in OLD; the browser's strict application (no op
naming an id that is gone by the time it applies) yields NEW's view;
and so does `gmacs-protocol-apply-ops'."
  (should (vectorp ops))
  (let ((old-view (gmacs-model-view old))
        (new-view (gmacs-model-view new)))
    (seq-doseq (op ops)
      (ert-info ((format "op %S" (list (plist-get op :op) (plist-get op :id)
                                       (plist-get op :parent)
                                       (plist-get op :index))))
        (should (member (plist-get op :op) '("replace" "insert" "remove")))
        (should (stringp (plist-get op :id)))
        (pcase (plist-get op :op)
          ("replace"
           (should (equal (plist-get op :id)
                          (plist-get (plist-get op :node) :id)))
           (should (gmacs-test-protocol--find old-view (plist-get op :id))))
          ("insert"
           (should (equal (plist-get op :id)
                          (plist-get (plist-get op :node) :id)))
           (should (integerp (plist-get op :index)))
           (should (gmacs-test-protocol--find old-view (plist-get op :parent)))
           (should (gmacs-test-protocol--find new-view (plist-get op :parent))))
          ("remove"
           (should (gmacs-test-protocol--find old-view (plist-get op :id)))))))
    (should (equal new-view (gmacs-test-protocol--strict-apply old-view ops)))
    (should (equal new-view
                   (gmacs-model-view (gmacs-protocol-apply-ops old ops))))))

;;;; 3.3 JSON: the nil trap

(ert-deftest gmacs-test-protocol-json-encode-nil-trap ()
  "`gmacs-json-encode' renders :null, :false, t and [] as API.org 3.3 says.
Red if the encoder does not bind :null/:false as the null and false
objects, so that a model field meant as null or false goes out as {}."
  (gmacs-test-require-api 'gmacs-json-encode)
  (should (equal "{\"a\":null,\"b\":false,\"c\":true,\"d\":[]}"
                 (gmacs-json-encode (list :a :null :b :false :c t :d (vector)))))
  (should (equal "[null,false,true]"
                 (gmacs-json-encode (vector :null :false t))))
  (should (equal "{\"o\":{\"k\":null}}"
                 (gmacs-json-encode (list :o (list :k :null))))))

(ert-deftest gmacs-test-protocol-json-decode-conventions ()
  "`gmacs-json-decode' yields keyword plists, vectors, :null and :false.
API.org 3.3's own example, plus nested objects and an empty array."
  (gmacs-test-require-api 'gmacs-json-decode)
  (should (equal '(:type "invoke" :args [1 :null :false])
                 (gmacs-json-decode
                  "{\"type\":\"invoke\",\"args\":[1,null,false]}")))
  (should (equal '(:o (:k t :e [] :n :null))
                 (gmacs-json-decode "{\"o\":{\"k\":true,\"e\":[],\"n\":null}}"))))

(ert-deftest gmacs-test-protocol-json-round-trip ()
  "Every API.org 3.3 convention survives encode then decode unchanged."
  (gmacs-test-require-api 'gmacs-json-encode 'gmacs-json-decode)
  (let ((value (list :s "text" :i 42 :f 0.5 :n :null :b :false :tr t
                     :e (vector) :v (vector 1 "two" :null (list :x :false))
                     :o (list :deep (list :deeper (vector (vector)))))))
    (should (equal value (gmacs-test-protocol--wire value)))))

;;;; 4.2-4.3 Constructors

(defconst gmacs-test-protocol--constructor-cases
  '((gmacs-node-document "document" ())
    (gmacs-node-section "section" (:title "Title"))
    (gmacs-node-paragraph "paragraph" ())
    (gmacs-node-line "line" ())
    (gmacs-node-code "code" ())
    (gmacs-node-table "table" ())
    (gmacs-node-chat "chat" ())
    (gmacs-node-diff "diff" ())
    (gmacs-node-chart "chart" ())
    (gmacs-node-button "button" (:label "Save" :command "save-buffer"))
    (gmacs-node-html "html" (:html "<b>x</b>"))
    (gmacs-span "span" (:text "x"))
    (gmacs-row nil (:cells ["a"]))
    (gmacs-turn nil (:role "user"))
    (gmacs-diff-file nil (:path "a.el" :status "modified"))
    (gmacs-diff-hunk nil (:header "@@ -1 +1 @@"))
    (gmacs-diff-line nil (:kind "context" :text "x")))
  "Every API.org 4.3 constructor that takes :id and :pos.
Each entry is (CONSTRUCTOR TYPE-OR-NIL OTHER-REQUIRED-ARGS).")

(ert-deftest gmacs-test-protocol-every-constructor-carries-id-and-pos ()
  "Every node constructor keeps :id and :pos and emits a wire-clean node.
API.org 4.2: every node, spans and sub-structures included, carries
:id and :pos; 4.3: defaults keep the nil trap off the wire."
  (dolist (case gmacs-test-protocol--constructor-cases)
    (let ((ctor (car case))
          (type (nth 1 case)))
      (ert-info ((format "%s" ctor))
        (gmacs-test-require-api ctor 'gmacs-json-encode 'gmacs-json-decode)
        (let* ((node (apply ctor :id "r/x" :pos 7 (nth 2 case)))
               (json (gmacs-json-encode node)))
          (should (equal "r/x" (plist-get node :id)))
          (should (eql 7 (plist-get node :pos)))
          (should (equal type (plist-get node :type)))
          (should-not (string-match-p ":{}" json))
          (should (equal node (gmacs-json-decode json))))))))

(ert-deftest gmacs-test-protocol-constructors-require-id-and-pos ()
  "Omitting :id or :pos from a node constructor signals.
API.org 4.3 and 11.7: a node without :id and :pos must never exist."
  (dolist (case gmacs-test-protocol--constructor-cases)
    (let ((ctor (car case))
          (rest (nth 2 case)))
      (ert-info ((format "%s" ctor))
        (gmacs-test-require-api ctor)
        (should-error (apply ctor :pos 7 rest))
        (should-error (apply ctor :id "r/x" rest))))))

(ert-deftest gmacs-test-protocol-constructor-defaults ()
  "Constructor defaults and coercions are exactly those of API.org 4.3."
  (gmacs-test-require-api 'gmacs-node-section 'gmacs-node-code 'gmacs-span
                          'gmacs-node-chart 'gmacs-node-button
                          'gmacs-node-table 'gmacs-turn 'gmacs-diff-file
                          'gmacs-diff-line 'gmacs-action)
  (let ((sec (gmacs-node-section :id "r/t" :pos 1 :title "T")))
    (should (equal '(:type :id :pos :level :title :collapsed :children)
                   (cl-loop for (k _) on sec by #'cddr collect k)))
    (should (eql 1 (plist-get sec :level)))
    (should (eq :false (plist-get sec :collapsed)))
    (should (equal [] (plist-get sec :children))))
  (should (eq :false (plist-get (gmacs-node-section :id "a" :pos 1 :title "T"
                                                    :collapsed nil)
                                :collapsed)))
  (should (eq t (plist-get (gmacs-node-section :id "a" :pos 1 :title "T"
                                               :collapsed 'yes)
                           :collapsed)))
  (should (eq :false (plist-get (gmacs-node-section :id "a" :pos 1 :title "T"
                                                    :collapsed :false)
                                :collapsed)))
  (should (eq :null (plist-get (gmacs-node-code :id "a" :pos 1 :language nil)
                               :language)))
  (let ((span (gmacs-span :id "a" :pos 1 :text "x")))
    (should (equal '(:type :id :pos :text :face :link)
                   (cl-loop for (k _) on span by #'cddr collect k)))
    (should (eq :null (plist-get span :face)))
    (should (eq :null (plist-get span :link))))
  (let ((chart (gmacs-node-chart :id "a" :pos 1)))
    (should (equal "bar" (plist-get chart :kind)))
    (should (equal [] (plist-get chart :series)))
    (should (eq :null (plist-get chart :sourceTableId))))
  (let ((button (gmacs-node-button :id "a" :pos 1 :label "L" :command "c")))
    (should (equal [] (plist-get button :args)))
    (should (eq :null (plist-get button :binding)))
    (should (eq :null (plist-get button :doc))))
  (let ((table (gmacs-node-table :id "a" :pos 1)))
    (should (eq :false (plist-get table :sortable)))
    (should (equal [] (plist-get table :rows)))
    (should (equal [] (plist-get table :columns))))
  (let ((turn (gmacs-turn :id "a" :pos 1 :role "user")))
    (should (eq :null (plist-get turn :author)))
    (should (eq :null (plist-get turn :time)))
    (should (equal [] (plist-get turn :children))))
  (should (eq :null (plist-get (gmacs-diff-file :id "a" :pos 1 :path "p"
                                                :status "added")
                               :oldPath)))
  (let ((line (gmacs-diff-line :id "a" :pos 1 :kind "added" :text "t")))
    (should (eq :null (plist-get line :oldLine)))
    (should (eq :null (plist-get line :newLine))))
  (let ((action (gmacs-action :id "save-buffer" :label "Save")))
    (should (eq :false (plist-get action :primary)))
    (should (eq :false (plist-get action :destructive)))
    (should (eq :null (plist-get action :binding)))))

(ert-deftest gmacs-test-protocol-constructor-required-fields-and-properties ()
  "Missing required text fields signal `gmacs-error'; properties are stripped.
API.org 4.3: text, title, label, path, header, html and command have no
default; every string argument goes through `substring-no-properties'."
  (gmacs-test-require-api 'gmacs-span 'gmacs-node-section 'gmacs-node-button
                          'gmacs-node-html 'gmacs-diff-file 'gmacs-diff-hunk
                          'gmacs-diff-line 'gmacs-action)
  ;; Every omission is tried before anything is asserted, so a failure
  ;; names all the constructors that accepted a missing field at once.
  (let ((silent
         (seq-remove
          (lambda (form)
            (condition-case nil
                (progn (apply (car form) (cdr form)) nil)
              (gmacs-error t)
              ;; Some other signal is not the gmacs-error 4.3 asks for.
              (error nil)))
          '((gmacs-span :id "a" :pos 1)
            (gmacs-node-section :id "a" :pos 1)
            (gmacs-node-button :id "a" :pos 1 :label "L")
            (gmacs-node-button :id "a" :pos 1 :command "c")
            (gmacs-node-html :id "a" :pos 1)
            (gmacs-diff-file :id "a" :pos 1 :status "added")
            (gmacs-diff-hunk :id "a" :pos 1)
            (gmacs-diff-line :id "a" :pos 1 :kind "added")
            (gmacs-action :id "save-buffer")))))
    (ert-info ((format "did not signal gmacs-error: %S" silent))
      (should-not silent)))
  ;; An action's :id is the command name; a missing one must not become
  ;; the string "nil" (API.org 4.3: :id is required on every constructor).
  (should-error (gmacs-action :label "Save"))
  (let ((span (gmacs-span :id "a" :pos 1 :text (propertize "hi" 'face 'bold)))
        (sec (gmacs-node-section :id "b" :pos 1
                                 :title (propertize "T" 'invisible t))))
    (should (equal "hi" (plist-get span :text)))
    (should-not (object-intervals (plist-get span :text)))
    (should-not (object-intervals (plist-get sec :title)))))

;;;; 4.5 Ids

(ert-deftest gmacs-test-protocol-make-id-is-a-path ()
  "`gmacs-make-id' joins a sanitised key onto the parent id with \"/\"."
  (gmacs-test-require-api 'gmacs-make-id 'gmacs-pos-key 'gmacs-id-sanitize)
  (let ((gmacs-id-max-length 96))
    (should (equal "r" (gmacs-make-id nil "r")))
    (should (equal "r/results" (gmacs-make-id "r" "Results")))
    (should (equal "r/hello_world_" (gmacs-make-id "r" "Hello, World!")))
    (should (equal "r/a/p42" (gmacs-make-id "r/a" (gmacs-pos-key 42))))
    (should (equal "p42" (gmacs-pos-key 42)))
    (should (equal "x" (gmacs-id-sanitize "")))
    (should (equal "_" (gmacs-id-sanitize "!!!")))
    (should (equal "a-b_c" (gmacs-id-sanitize "a-b_c")))
    (should (equal "_t_" (gmacs-id-sanitize "Été")))
    (should (equal (make-string 24 ?a) (gmacs-id-sanitize (make-string 40 ?a))))
    ;; Deterministic: the same inputs always give the same id.
    (should (equal (gmacs-make-id "r" "Method") (gmacs-make-id "r" "Method")))))

(ert-deftest gmacs-test-protocol-make-id-hashes-long-ids ()
  "An id longer than 96 characters becomes a deterministic sha1 id.
Exactly 96 is kept as is (API.org 4.5)."
  (gmacs-test-require-api 'gmacs-make-id)
  (let* ((gmacs-id-max-length 96)
         (parent97 (concat "r" (apply #'concat (make-list 11 "/abcdefg"))))
         (raw (concat parent97 "/results"))
         (parent96 (concat "r" (apply #'concat (make-list 10 "/abcdefg"))))
         (exact (concat parent96 "/abcdefghijklmn")))
    (should (= 97 (length raw)))
    (should (equal (concat "h" (substring (secure-hash 'sha1 raw) 0 16))
                   (gmacs-make-id parent97 "Results")))
    (should (equal (gmacs-make-id parent97 "Results")
                   (gmacs-make-id parent97 "Results")))
    (should (= 96 (length exact)))
    (should (equal exact (gmacs-make-id parent96 "abcdefghijklmn")))))

(ert-deftest gmacs-test-protocol-dedupe-ids-collisions ()
  "`gmacs-dedupe-ids' resolves collisions in document order with ~N.
The first claimant in pre-order keeps the id, later ones get ~2, ~3;
unique ids are untouched; the same tree always dedupes identically and
ROOT itself is returned."
  (gmacs-test-require-api 'gmacs-dedupe-ids 'gmacs-node-document
                          'gmacs-node-section 'gmacs-node-paragraph)
  (let* ((tree
          (gmacs-node-document
           :id "r" :pos 1
           :children
           (vector
            (gmacs-node-section
             :id "r/notes" :pos 1 :title "Notes"
             :children (vector (gmacs-node-paragraph :id "r/notes/p9" :pos 9)
                               ;; Collides with a later top-level node:
                               ;; pre-order says this one keeps the id.
                               (gmacs-node-paragraph :id "r/z" :pos 12)))
            (gmacs-node-section :id "r/notes" :pos 20 :title "Notes")
            (gmacs-node-section
             :id "r/other" :pos 30 :title "Other"
             :children (vector (gmacs-node-section :id "r/other/notes" :pos 40
                                                   :title "Notes")))
            (gmacs-node-paragraph :id "r/z" :pos 50)
            (gmacs-node-section :id "r/notes" :pos 60 :title "Notes"))))
         (copy (copy-tree tree t))
         (result (gmacs-dedupe-ids tree)))
    (should (eq tree result))
    (should (equal '("r" "r/notes" "r/notes/p9" "r/z" "r/notes~2" "r/other"
                     "r/other/notes" "r/z~2" "r/notes~3")
                   (gmacs-test-protocol--all-ids result)))
    (should (equal result (gmacs-dedupe-ids copy)))))

(ert-deftest gmacs-test-protocol-extracted-models-root-and-ids ()
  "Every model `gmacs-extract' returns has root \"r\" and wellformed ids.
Checked over whatever extractor wins for a plain buffer and an org buffer:
every node carries :id and :pos, ids are unique and are paths."
  (gmacs-test-protocol--with-env
    (require 'org)
    (dolist (spec '((fundamental-mode "alpha beta\n\ngamma delta\nepsilon\n")
                    (org-mode "* Introduction\nSome text.\n* Notes\nfirst\n\
* Notes\nsecond\n** Sub\nmore\n")))
      (let ((buffer (gmacs-test-protocol--make-buffer (nth 1 spec) (car spec) t)))
        (ert-info ((format "%s" (car spec)))
          (gmacs-test-protocol--check-nodes
           (plist-get (gmacs-test-protocol--wire (gmacs-extract buffer))
                      :view)))))))

(ert-deftest gmacs-test-protocol-extract-dedupes-colliding-titles ()
  "`gmacs-extract' dedupes the ids an extractor produced (API.org 4.5).
The test extractor keys sections by title, so two \"Notes\" headings
collide; the model must still have unique ids."
  (gmacs-test-protocol--with-env
    (let* ((buffer (gmacs-test-protocol--make-buffer
                    "* Notes\none\n* Notes\ntwo\n* Notes\n"))
           (view (plist-get (gmacs-test-protocol--wire (gmacs-extract buffer))
                            :view)))
      (gmacs-test-protocol--check-nodes view)
      (should (equal '("r/notes" "r/notes~2" "r/notes~3")
                     (seq-filter (lambda (id) (string-match-p "\\`r/notes[~]?[0-9]*\\'" id))
                                 (gmacs-test-protocol--all-ids view)))))))

(ert-deftest gmacs-test-protocol-ids-stable-across-unrelated-edit ()
  "A section's id survives an edit made before it (API.org 4.5).
Extracts an org buffer with the real extractors, inserts a line inside an
earlier section, extracts again: the later section keeps its id, and the
patch between the two never removes it."
  (gmacs-test-protocol--with-env
    ;; The org outline comes from a real extractor (API.org 10.5), so its
    ;; absence must read as a missing API, not as an id bug.
    (gmacs-test-require-api 'gmacs-protocol-diff-models
                            'gmacs-procedural-extract)
    (require 'org)
    (let* ((buffer (gmacs-test-protocol--make-buffer
                    "* Introduction\nSome text.\n* Results\nThe numbers.\n\
* Discussion\nWords.\n"
                    'org-mode t))
           (old (gmacs-extract buffer))
           (results (gmacs-test-protocol--section (gmacs-model-view old) "Results")))
      (ert-info ("an extractor must yield a \"Results\" section for org-mode")
        (should results))
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 2)
        (insert "An unrelated new line before Results.\n"))
      (let* ((new (gmacs-extract buffer))
             (after (gmacs-test-protocol--section (gmacs-model-view new) "Results"))
             (ops (gmacs-protocol-diff-models old new)))
        (should after)
        (should (equal (plist-get results :id) (plist-get after :id)))
        (should (> (plist-get after :pos) (plist-get results :pos)))
        (when ops
          (should-not (seq-find (lambda (op)
                                  (and (equal (plist-get op :op) "remove")
                                       (equal (plist-get op :id)
                                              (plist-get results :id))))
                                ops)))))))

(ert-deftest gmacs-test-protocol-ids-stable-through-extract-pipeline ()
  "The `gmacs-extract' pipeline keeps recipe ids stable across an edit.
API.org 4.5: an extractor following the key recipe yields section ids
keyed by title, so the dedupe pass and envelope assembly of
`gmacs-extract' must leave the later sections' ids untouched when a line
is inserted before them, and the diff between the two models must
neither remove nor re-insert those sections."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-diff-models
                            'gmacs-protocol-apply-ops 'gmacs-model-view)
    (let* ((buffer (gmacs-test-protocol--make-buffer
                    "* Introduction\nSome text.\n* Results\nThe numbers.\n\
* Discussion\nWords.\n"))
           (old (gmacs-extract buffer))
           (old-view (gmacs-model-view old))
           (results (gmacs-test-protocol--section old-view "Results"))
           (discussion (gmacs-test-protocol--section old-view "Discussion")))
      (should (equal "r/results" (plist-get results :id)))
      (should (equal "r/discussion" (plist-get discussion :id)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 2)
        (insert "An unrelated new line before Results.\n"))
      (let* ((new (gmacs-extract buffer))
             (new-view (gmacs-model-view new))
             (ops (append (gmacs-protocol-diff-models old new) nil))
             (touched (lambda (id)
                        (seq-find (lambda (op)
                                    (and (member (plist-get op :op)
                                                 '("remove" "insert"))
                                         (equal id (or (plist-get op :id)
                                                       (plist-get
                                                        (plist-get op :node)
                                                        :id)))))
                                  ops))))
        (should (equal "r/results"
                       (plist-get (gmacs-test-protocol--section new-view "Results")
                                  :id)))
        (should (equal "r/discussion"
                       (plist-get (gmacs-test-protocol--section new-view
                                                                "Discussion")
                                  :id)))
        ;; The edit really changed the model, so the diff is not empty.
        (should ops)
        (should-not (funcall touched "r/results"))
        (should-not (funcall touched "r/discussion"))
        (should (equal (gmacs-test-protocol--wire new-view)
                       (gmacs-test-protocol--wire
                        (gmacs-model-view (gmacs-protocol-apply-ops old ops)))))))))

;;;; 4.6 The single serialisation point

(ert-deftest gmacs-test-protocol-model-schema-round-trip ()
  "A model serialises through `gmacs-model-to-json' and decodes back equal.
Also checks the 4.1 envelope fields survive and nothing went out as {}."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-model-to-json)
    (let* ((buffer (gmacs-test-protocol--make-buffer
                    "* Heading\nbody text\n** Sub\nmore\n"))
           (model (gmacs-extract buffer))
           (json (gmacs-model-to-json model))
           (back (gmacs-json-decode json)))
      (should (equal json (gmacs-json-encode model)))
      (should-not (string-match-p ":{}" json))
      (should (equal model back))
      (should (eql 1 (plist-get back :schemaVersion)))
      (should (stringp (plist-get (plist-get back :session) :daemon)))
      (should (integerp (plist-get (plist-get back :session) :generatedAt)))
      (let ((meta (plist-get back :buffer)))
        (should (equal (buffer-name buffer) (plist-get meta :name)))
        (should (eq :null (plist-get meta :file)))
        (should (equal "fundamental-mode" (plist-get meta :majorMode)))
        (should (memq (plist-get meta :modified) '(t :false)))
        (should (memq (plist-get meta :readOnly) '(t :false)))
        (should (integerp (plist-get meta :point)))
        (should (equal "outline" (plist-get meta :category)))
        (should (equal "gmacs-test-protocol-extractor" (plist-get meta :extractor)))
        (should (floatp (plist-get meta :confidence))))
      (let ((region (plist-get back :region)))
        (should (eql 1 (plist-get region :start)))
        (should (integerp (plist-get region :end)))
        (should (eql (with-current-buffer buffer (point-max))
                     (plist-get region :bufferEnd))))
      (should (vectorp (plist-get back :actions)))
      (gmacs-test-protocol--check-nodes (plist-get back :view)))))

(defconst gmacs-test-protocol--json-call-re
  "\\(?:(\\|#?'\\)\\(json-serialize\\|json-parse-\\(?:string\\|buffer\\)\
\\|json-insert\\|json-encode\\(?:-[a-z-]+\\)?\\|json-read\\(?:-[a-z-]+\\)?\\)\\_>"
  "A call of, or a function reference to, a JSON primitive.
Matches (json-serialize ...), #\\='json-serialize and \\='json-serialize, so
an `apply' or `funcall' through a quoted name is caught too, along with
the json.el encoders and readers.")

(defun gmacs-test-protocol--json-violations (file)
  "Return \"FILE:LINE\" for each direct JSON primitive call in FILE.
In gmacs-core.el the calls inside `gmacs-json-encode' and
`gmacs-json-decode' are the allowed ones.  Comments and strings are
ignored."
  (let ((core (equal "gmacs-core.el" (file-name-nondirectory file)))
        (found nil))
    (with-temp-buffer
      (insert-file-contents file)
      (delay-mode-hooks (emacs-lisp-mode))
      (goto-char (point-min))
      (while (re-search-forward gmacs-test-protocol--json-call-re nil t)
        ;; Capture the position first: `syntax-ppss' and
        ;; `beginning-of-defun' both clobber the match data.
        (let* ((start (match-beginning 0))
               (state (save-excursion (syntax-ppss start))))
          (unless (or (nth 3 state) (nth 4 state)
                      (and core
                           (save-excursion
                             (goto-char start)
                             (beginning-of-defun)
                             (looking-at "(defun gmacs-json-\\(en\\|de\\)code\\_>"))))
            (push (format "%s:%d" (file-name-nondirectory file)
                          (line-number-at-pos start))
                  found)))))
    (nreverse found)))

(ert-deftest gmacs-test-protocol-single-serialisation-point ()
  "No package file calls a JSON primitive except the two core wrappers.
API.org 3.3, 4.6 and 11.4: everything is encoded by `gmacs-json-encode'
and decoded by `gmacs-json-decode'."
  (let ((files (gmacs-test-package-source-files)))
    (unless files
      (ert-fail (list "Gmacs API missing: no gmacs*.el in the package root"
                      :root (abbreviate-file-name gmacs-test-package-root))))
    (should (seq-find (lambda (f) (equal "gmacs-core.el" (file-name-nondirectory f)))
                      files))
    (should-not (mapcan #'gmacs-test-protocol--json-violations files))))

;;;; 7.4 Patch ops

(ert-deftest gmacs-test-protocol-diff-insert-by-id ()
  "A new sibling yields exactly one insert keyed by its id.
The op names the parent and the 0-based index in the final child list."
  (gmacs-test-protocol--require-patch-api)
  (let* ((a (gmacs-test-protocol--para "r" 1 "alpha"))
         (b (gmacs-test-protocol--para "r" 10 "beta"))
         (c (gmacs-test-protocol--para "r" 20 "gamma"))
         (old (gmacs-test-protocol--doc a c))
         (new (gmacs-test-protocol--doc a b c))
         (ops (gmacs-protocol-diff-models old new)))
    (should (= 1 (length ops)))
    (let ((op (aref ops 0)))
      (should (equal "insert" (plist-get op :op)))
      (should (equal "r/p10" (plist-get op :id)))
      (should (equal "r" (plist-get op :parent)))
      (should (eql 1 (plist-get op :index)))
      (should (equal b (plist-get op :node))))
    (gmacs-test-protocol--check-ops old new ops)))

(ert-deftest gmacs-test-protocol-diff-insert-subtree-is-one-op ()
  "Inserting a section with children is one insert, into the right parent.
API.org 7.4: an insert is emitted only for a node whose parent is in both
models, so the new section's own children ride inside its node."
  (gmacs-test-protocol--require-patch-api)
  (let* ((intro (lambda (_p) (gmacs-test-protocol--para "r/intro" 9 "x")))
         (old (gmacs-test-protocol--doc
               (gmacs-test-protocol--sec "r" 1 "Intro" intro)))
         (new (gmacs-test-protocol--doc
               (gmacs-test-protocol--sec
                "r" 1 "Intro" intro
                (lambda (p) (gmacs-test-protocol--sec
                             p 20 "Deeper"
                             (lambda (q) (gmacs-test-protocol--para q 30 "y"))
                             (lambda (q) (gmacs-test-protocol--para q 40 "z")))))))
         (ops (gmacs-protocol-diff-models old new)))
    (should (= 1 (length ops)))
    (should (equal "insert" (plist-get (aref ops 0) :op)))
    (should (equal "r/intro/deeper" (plist-get (aref ops 0) :id)))
    (should (equal "r/intro" (plist-get (aref ops 0) :parent)))
    (should (eql 1 (plist-get (aref ops 0) :index)))
    (gmacs-test-protocol--check-ops old new ops)))

(ert-deftest gmacs-test-protocol-diff-remove-by-id ()
  "A vanished sibling yields exactly one remove carrying only its id."
  (gmacs-test-protocol--require-patch-api)
  (let* ((a (gmacs-test-protocol--para "r" 1 "alpha"))
         (b (gmacs-test-protocol--para "r" 10 "beta"))
         (c (gmacs-test-protocol--para "r" 20 "gamma"))
         (old (gmacs-test-protocol--doc a b c))
         (new (gmacs-test-protocol--doc a c))
         (ops (gmacs-protocol-diff-models old new)))
    (should (= 1 (length ops)))
    (should (equal "remove" (plist-get (aref ops 0) :op)))
    (should (equal "r/p10" (plist-get (aref ops 0) :id)))
    (gmacs-test-protocol--check-ops old new ops)))

(ert-deftest gmacs-test-protocol-diff-remove-subtree-is-one-op ()
  "Removing a section with children is one remove of the section alone.
API.org 7.4: a remove is emitted only for a node whose parent is in both
models.  A remove for each descendant as well would name ids that are
already gone when the browser reaches them, and the browser discards
such a patch."
  (gmacs-test-protocol--require-patch-api)
  (let* ((intro (gmacs-test-protocol--para "r" 1 "intro"))
         (old (gmacs-test-protocol--doc
               intro
               (gmacs-test-protocol--sec
                "r" 10 "Appendix"
                (lambda (p) (gmacs-test-protocol--para p 20 "one"))
                (lambda (p) (gmacs-test-protocol--sec
                             p 30 "Deeper"
                             (lambda (q) (gmacs-test-protocol--para q 40 "two")))))))
         (new (gmacs-test-protocol--doc intro))
         (ops (gmacs-protocol-diff-models old new)))
    (should (equal '(("remove" "r/appendix"))
                   (mapcar (lambda (op) (list (plist-get op :op) (plist-get op :id)))
                           ops)))
    (gmacs-test-protocol--check-ops old new ops)))

(ert-deftest gmacs-test-protocol-diff-replace-deepest-only ()
  "A one-character edit deep in the tree yields one replace of the span.
API.org 7.4: the deepest differing node wins, not a chain of ancestors."
  (gmacs-test-protocol--require-patch-api)
  (let* ((old (gmacs-test-protocol--doc
               (gmacs-test-protocol--para "r" 1 "intro")
               (gmacs-test-protocol--sec
                "r" 10 "Method"
                (lambda (p) (gmacs-test-protocol--para p 18 "hello")))))
         (new (gmacs-test-protocol--doc
               (gmacs-test-protocol--para "r" 1 "intro")
               (gmacs-test-protocol--sec
                "r" 10 "Method"
                (lambda (p) (gmacs-test-protocol--para p 18 "hellp")))))
         (ops (gmacs-protocol-diff-models old new)))
    (should (= 1 (length ops)))
    (let ((op (aref ops 0)))
      (should (equal "replace" (plist-get op :op)))
      (should (equal "r/method/p18/s18" (plist-get op :id)))
      (should (equal "hellp" (plist-get (plist-get op :node) :text))))
    (gmacs-test-protocol--check-ops old new ops)))

(ert-deftest gmacs-test-protocol-diff-replace-own-field ()
  "A change to a node's own field replaces that node, by its id."
  (gmacs-test-protocol--require-patch-api)
  (let* ((child (lambda (p) (gmacs-test-protocol--para p 18 "body")))
         (old (gmacs-test-protocol--doc (gmacs-test-protocol--sec "r" 10 "Method" child)))
         (new (gmacs-test-protocol--doc (gmacs-test-protocol--sec "r" 10 "Method" child))))
    (plist-put (aref (plist-get (gmacs-model-view new) :children) 0) :collapsed t)
    (let ((ops (gmacs-protocol-diff-models old new)))
      (should (= 1 (length ops)))
      (should (equal "replace" (plist-get (aref ops 0) :op)))
      (should (equal "r/method" (plist-get (aref ops 0) :id)))
      (gmacs-test-protocol--check-ops old new ops))))

(ert-deftest gmacs-test-protocol-diff-move-uses-only-specified-ops ()
  "Reordering siblings is expressed with replace/insert/remove only.
API.org 7.4 defines no move op; whatever ops express a move must still
reproduce the new order when applied."
  (gmacs-test-protocol--require-patch-api)
  (let* ((a (gmacs-test-protocol--para "r" 1 "alpha"))
         (b (gmacs-test-protocol--para "r" 10 "beta"))
         (c (gmacs-test-protocol--para "r" 20 "gamma"))
         (old (gmacs-test-protocol--doc a b c))
         (new (gmacs-test-protocol--doc c a b))
         (ops (gmacs-protocol-diff-models old new)))
    (should (> (length ops) 0))
    (gmacs-test-protocol--check-ops old new ops)))

(ert-deftest gmacs-test-protocol-diff-mixed-ops ()
  "Removes, inserts and a deep replace in one patch reproduce the model."
  (gmacs-test-protocol--require-patch-api)
  (let* ((old (gmacs-test-protocol--doc
               (gmacs-test-protocol--para "r" 1 "a")
               (gmacs-test-protocol--para "r" 10 "b")
               (gmacs-test-protocol--para "r" 20 "c")))
         (new (gmacs-test-protocol--doc
               (gmacs-test-protocol--para "r" 1 "a")
               (gmacs-test-protocol--para "r" 15 "d")
               (gmacs-test-protocol--para "r" 20 "C")
               (gmacs-test-protocol--para "r" 30 "e")))
         (ops (gmacs-protocol-diff-models old new))
         (kinds (mapcar (lambda (op) (list (plist-get op :op) (plist-get op :id)))
                        ops)))
    (should (member '("remove" "r/p10") kinds))
    (should (member '("insert" "r/p15") kinds))
    (should (member '("insert" "r/p30") kinds))
    (should (member '("replace" "r/p20/s20") kinds))
    (should (= 4 (length ops)))
    (gmacs-test-protocol--check-ops old new ops)))

(ert-deftest gmacs-test-protocol-diff-identical-is-empty ()
  "Identical models diff to an empty vector, not to nil."
  (gmacs-test-protocol--require-patch-api)
  (let ((old (gmacs-test-protocol--doc (gmacs-test-protocol--para "r" 1 "a")))
        (new (gmacs-test-protocol--doc (gmacs-test-protocol--para "r" 1 "a"))))
    (should (equal [] (gmacs-protocol-diff-models old new)))))

(ert-deftest gmacs-test-protocol-diff-over-max-ops-is-nil ()
  "More ops than `gmacs-patch-max-ops' makes the diff nil (send a model)."
  (gmacs-test-protocol--require-patch-api)
  (let* ((old (gmacs-test-protocol--doc (gmacs-test-protocol--para "r" 1 "a")))
         (new (apply #'gmacs-test-protocol--doc
                     (gmacs-test-protocol--para "r" 1 "a")
                     (mapcar (lambda (i) (gmacs-test-protocol--para "r" (* 10 i) "x"))
                             (number-sequence 1 5)))))
    (let ((gmacs-patch-max-ops 3))
      (should (null (gmacs-protocol-diff-models old new))))
    (let ((gmacs-patch-max-ops 5))
      (should (= 5 (length (gmacs-protocol-diff-models old new)))))))

(ert-deftest gmacs-test-protocol-apply-ops-mandated-order ()
  "`gmacs-protocol-apply-ops' applies removes, then inserts by index, then
replaces, whatever order the ops arrive in (API.org 7.4).
Each wrong order gives a different tree from [y b x2 c]:
  listed order                      -> [y b x c]   (replace finds nothing)
  removes after the inserts         -> [y x2 b c]  (index 2 counted with a)
  inserts in listed, not index order -> [y b c x2]
  replaces before the inserts       -> [y b x c]."
  (gmacs-test-protocol--require-patch-api)
  (let* ((a (gmacs-test-protocol--para "r" 1 "a"))
         (b (gmacs-test-protocol--para "r" 10 "b"))
         (c (gmacs-test-protocol--para "r" 20 "c"))
         (x (gmacs-test-protocol--para "r" 30 "x"))
         (x2 (gmacs-test-protocol--para "r" 30 "x replaced"))
         (y (gmacs-test-protocol--para "r" 40 "y"))
         (old (gmacs-test-protocol--doc a b c))
         (ops (vector (list :op "replace" :id "r/p30" :node x2)
                      (list :op "insert" :id "r/p30" :parent "r" :index 2 :node x)
                      (list :op "insert" :id "r/p40" :parent "r" :index 0 :node y)
                      (list :op "remove" :id "r/p1")))
         (expected (vector y b x2 c))
         (result (gmacs-protocol-apply-ops old ops)))
    ;; The reference application agrees, so the expectation is the rule's.
    (should (equal expected
                   (plist-get (gmacs-test-protocol--strict-apply
                               (gmacs-model-view old) ops)
                              :children)))
    (should (equal expected
                   (plist-get (gmacs-model-view result) :children)))))

(ert-deftest gmacs-test-protocol-apply-ops-does-not-mutate ()
  "`gmacs-protocol-apply-ops' returns a new model and leaves MODEL alone."
  (gmacs-test-protocol--require-patch-api)
  (let* ((old (gmacs-test-protocol--doc
               (gmacs-test-protocol--para "r" 1 "a")
               (gmacs-test-protocol--sec
                "r" 10 "S" (lambda (p) (gmacs-test-protocol--para p 12 "s")))))
         (snapshot (copy-tree old t))
         (new (gmacs-test-protocol--doc
               (gmacs-test-protocol--sec
                "r" 10 "S" (lambda (p) (gmacs-test-protocol--para p 12 "t")))
               (gmacs-test-protocol--para "r" 20 "b")))
         (ops (gmacs-protocol-diff-models old new)))
    (should (equal (gmacs-model-view new)
                   (gmacs-model-view (gmacs-protocol-apply-ops old ops))))
    (should (equal snapshot old))))

(defun gmacs-test-protocol--rng (seed)
  "Return a deterministic generator: a function of N giving [0, N)."
  (let ((state seed))
    (lambda (n)
      (setq state (% (+ (* state 1103515245) 12345) 2147483648))
      (% (/ state 65536) n))))

(defun gmacs-test-protocol--random-edit (rng snippets)
  "Make one random edit in the current buffer using RNG and SNIPPETS.
Returns a description of the edit."
  (let ((size (buffer-size)))
    (if (and (> size 0) (= 0 (funcall rng 3)))
        (let* ((start (1+ (funcall rng size)))
               (end (min (point-max) (+ start 1 (funcall rng 12)))))
          (delete-region start end)
          (format "delete %d..%d" start end))
      (let ((at (1+ (funcall rng (1+ size))))
            (text (nth (funcall rng (length snippets)) snippets)))
        (goto-char at)
        (insert text)
        (format "insert %S at %d" text at)))))

(defun gmacs-test-protocol--check-random-edits (text seed count &optional mode)
  "Assert apply-ops (old, diff (old, new)) = new for COUNT edits of TEXT.
Edits are drawn from a generator seeded with SEED.  With MODE, the
buffer is in that major mode and left to the real extractor selection
instead of being forced to the test extractor."
  (let* ((buffer (gmacs-test-protocol--make-buffer text mode (and mode t)))
         (rng (gmacs-test-protocol--rng seed))
         (snippets '("* Notes\n" "** Detail\n" "plain words " "\n" "x"
                     "* \n" "Results\n" "* Results\n" "*** Deep\nline\n"))
         (gmacs-patch-max-ops 100000)
         (old (gmacs-extract buffer (gmacs-test-protocol--whole buffer))))
    (dotimes (i count)
      (let* ((edit (with-current-buffer buffer
                     (gmacs-test-protocol--random-edit rng snippets)))
             (new (gmacs-extract buffer (gmacs-test-protocol--whole buffer)))
             (ops (gmacs-protocol-diff-models old new)))
        (ert-info ((format "edit %d: %s; buffer now %S" i edit
                           (gmacs-test-protocol--text buffer)))
          (should ops)
          (gmacs-test-protocol--check-ops old new ops)
          ;; The same patch also holds after a wire round trip, which is
          ;; what the browser actually applies.
          (should (equal (gmacs-model-view (gmacs-test-protocol--wire new))
                         (gmacs-model-view
                          (gmacs-protocol-apply-ops
                           (gmacs-test-protocol--wire old)
                           (gmacs-test-protocol--wire ops))))))
        (setq old new)))))

(ert-deftest gmacs-test-protocol-apply-diff-property-org ()
  "apply-ops (old, diff (old, new)) equals new over random outline edits.
Thirty seeded edits of an org-like buffer, with duplicate titles so the
dedupe path is exercised too."
  (gmacs-test-protocol--with-env
    (gmacs-test-protocol--require-patch-api)
    (gmacs-test-protocol--check-random-edits
     "#+title: Demo\n* Introduction\nSome text here.\n** Background\n\
More text.\n* Results\nThe numbers.\n* Notes\nfirst\n* Notes\nsecond\n"
     20261203 30)))

(ert-deftest gmacs-test-protocol-apply-diff-property-real-org ()
  "apply-ops (old, diff (old, new)) equals new for a real org extraction.
The same seeded edits as the outline property test, but in `org-mode'
with whichever real extractor selection picks (API.org 5.5), so the
property holds for the ids real extractors and the dedupe pass produce,
not only for the test extractor's.  Needs a real org outline extractor
\(API.org 10.5), whose absence reads as a missing API."
  (gmacs-test-protocol--with-env
    (gmacs-test-protocol--require-patch-api)
    (gmacs-test-require-api 'gmacs-procedural-extract)
    (require 'org)
    (gmacs-test-protocol--check-random-edits
     "#+title: Demo\n* Introduction\nSome text here.\n** Background\n\
More text.\n* Results\nThe numbers.\n* Notes\nfirst\n* Notes\nsecond\n"
     20261204 25 'org-mode)))

(ert-deftest gmacs-test-protocol-apply-diff-property-text ()
  "apply-ops (old, diff (old, new)) equals new over random plain-text edits."
  (gmacs-test-protocol--with-env
    (gmacs-test-protocol--require-patch-api)
    (gmacs-test-protocol--check-random-edits
     "alpha beta\ngamma delta\n\nepsilon\nzeta eta theta\n" 7 30)))

;;;; 7.1-7.3 Dispatch

(ert-deftest gmacs-test-protocol-handlers-cover-every-client-type ()
  "A handler is registered for every client type of API.org 7.2."
  (gmacs-test-require-api 'gmacs-protocol-handlers)
  (let ((handlers (gmacs-protocol-handlers)))
    (dolist (type gmacs-test-protocol--client-types)
      (ert-info ((format "type %s" type))
        (should (functionp (cdr (assoc type handlers))))))))

(ert-deftest gmacs-test-protocol-register-handler-dispatches ()
  "`gmacs-protocol-register-handler' replaces a handler and dispatch uses it."
  (gmacs-test-require-api 'gmacs-protocol-register-handler
                          'gmacs-protocol-handlers)
  (let ((original (cdr (assoc "ping" (gmacs-protocol-handlers))))
        (seen nil))
    (should original)
    (unwind-protect
        (gmacs-test-protocol--with-session (c1)
          (should (equal "ping" (gmacs-protocol-register-handler
                                 "ping" (lambda (client message)
                                          (push (list (plist-get client :id)
                                                      (plist-get message :seq))
                                                seen)))))
          (gmacs-test-protocol--hello c1)
          (should (null (gmacs-test-protocol--send c1 (list :type "ping" :seq 3))))
          (should (equal '(("c1" 3)) seen)))
      (gmacs-protocol-register-handler "ping" original))
    (should (eq original (cdr (assoc "ping" (gmacs-protocol-handlers)))))))

(ert-deftest gmacs-test-protocol-handler-failure-becomes-error ()
  "A signalling handler becomes one non-fatal error; handle never signals.
API.org 7.1 and 9.3: the code of an arbitrary signal is \"internal\"."
  (gmacs-test-require-api 'gmacs-protocol-register-handler
                          'gmacs-protocol-handlers)
  (let ((original (cdr (assoc "ping" (gmacs-protocol-handlers)))))
    (unwind-protect
        (gmacs-test-protocol--with-session (c1)
          (gmacs-test-protocol--hello c1)
          (gmacs-protocol-register-handler
           "ping" (lambda (_client _message) (error "Deliberate handler failure")))
          (should (null (gmacs-test-protocol--send c1 (list :type "ping" :seq 9))))
          (gmacs-test-protocol--error-reply c1 "internal" 9)
          (should-not gmacs-test-protocol--closed))
      (gmacs-protocol-register-handler "ping" original))))

(ert-deftest gmacs-test-protocol-hello-success ()
  "A valid hello gets ready, settings and buffers, in order, echoing seq.
Checks each reply's shape (API.org 7.3) and that the buffer listing
includes a visible buffer and excludes a space-named one."
  (gmacs-test-protocol--with-env
    (let ((visible (gmacs-test-protocol--make-buffer "text\n"))
          (hidden (gmacs-test-protocol--make-buffer
                   "hidden\n" nil nil " gmacs-test-protocol-hidden")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--send c1 (list :type "hello"
                                            :token gmacs-test-protocol--token
                                            :schemaVersion 1 :client "ert"
                                            :seq 1))
        (let ((messages (gmacs-test-protocol--received c1)))
          (should (equal '("ready" "settings" "buffers")
                         (mapcar (lambda (m) (plist-get m :type)) messages)))
          (dolist (m messages) (should (eql 1 (plist-get m :seq))))
          (let ((ready (nth 0 messages)))
            (should (eql 1 (plist-get ready :schemaVersion)))
            (should (stringp (plist-get ready :daemon)))
            (should (and (stringp (plist-get ready :version))
                         (not (string-empty-p (plist-get ready :version)))))
            (should (memq (plist-get ready :advanced) '(t :false))))
          (let ((settings (plist-get (nth 1 messages) :settings)))
            (should (vectorp settings))
            (should (> (length settings) 0))
            (seq-doseq (s settings)
              (should (stringp (plist-get s :name)))
              (should (stringp (plist-get s :label)))
              (should (stringp (plist-get s :type)))
              (should (plist-member s :value))
              (should (plist-member s :doc))
              (should (or (eq :null (plist-get s :choices))
                          (vectorp (plist-get s :choices))))
              (should (memq (plist-get s :advanced) '(t :false)))))
          (let* ((buffers (plist-get (nth 2 messages) :buffers))
                 (names (mapcar (lambda (b) (plist-get b :name)) buffers))
                 (entry (seq-find (lambda (b) (equal (buffer-name visible)
                                                     (plist-get b :name)))
                                  buffers)))
            (should (vectorp buffers))
            (should entry)
            (should-not (member (buffer-name hidden) names))
            (should-not (seq-find (lambda (n) (string-prefix-p " " n)) names))
            (should (equal "fundamental-mode" (plist-get entry :majorMode)))
            (should (member (plist-get entry :category) gmacs-test-categories))
            (should (eq :null (plist-get entry :file)))
            (should (memq (plist-get entry :modified) '(t :false)))
            (should (memq (plist-get entry :readOnly) '(t :false)))
            (should (eql 5 (plist-get entry :size)))
            (should (memq (plist-get entry :current) '(t :false)))))
        (should-not gmacs-test-protocol--closed)))))

(ert-deftest gmacs-test-protocol-hello-bad-token ()
  "A hello with a wrong token gets one fatal bad-token error and is closed.
Afterwards the client is still unauthenticated: a request gets no reply."
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-protocol--send c1 (list :type "hello" :token "wrong-token"
                                        :schemaVersion 1 :seq 1))
    (let ((msg (gmacs-test-protocol--only-reply c1 1)))
      (should (equal "error" (plist-get msg :type)))
      (should (equal "bad-token" (plist-get msg :code)))
      (should (eq t (plist-get msg :fatal))))
    (should (member "c1" gmacs-test-protocol--closed))
    (gmacs-test-protocol--clear)
    (gmacs-test-protocol--send c1 (list :type "list-buffers" :seq 2))
    (should-not (member "buffers" (gmacs-test-protocol--types c1)))))

(ert-deftest gmacs-test-protocol-hello-missing-token ()
  "A hello with no token at all is refused like a wrong one."
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-protocol--send c1 (list :type "hello" :schemaVersion 1 :seq 1))
    (let ((msg (gmacs-test-protocol--only-reply c1 1)))
      (should (equal "bad-token" (plist-get msg :code)))
      (should (eq t (plist-get msg :fatal))))
    (should (member "c1" gmacs-test-protocol--closed))))

(ert-deftest gmacs-test-protocol-hello-schema-mismatch ()
  "A hello announcing schemaVersion 2 is refused fatally and closed."
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-protocol--send c1 (list :type "hello"
                                        :token gmacs-test-protocol--token
                                        :schemaVersion 2 :seq 1))
    (let ((msg (gmacs-test-protocol--only-reply c1 1)))
      (should (equal "schema-mismatch" (plist-get msg :code)))
      (should (eq t (plist-get msg :fatal))))
    (should (member "c1" gmacs-test-protocol--closed))))

(ert-deftest gmacs-test-protocol-hello-bad-token-wins-over-schema ()
  "A hello wrong in both token and schemaVersion is answered `bad-token'.
API.org 6.3: without the token a peer learns nothing else, the schema
version this daemon speaks included."
  (dolist (hello (list (list :type "hello" :token "wrong-token"
                             :schemaVersion 2 :seq 1)
                       (list :type "hello" :schemaVersion 2 :seq 1)
                       (list :type "hello" :token :null
                             :schemaVersion "x" :seq 1)))
    (gmacs-test-protocol--with-session (c1)
      (gmacs-test-protocol--send c1 hello)
      (let ((msg (gmacs-test-protocol--only-reply c1 1)))
        (should (equal "error" (plist-get msg :type)))
        (should (equal "bad-token" (plist-get msg :code)))
        (should (eq t (plist-get msg :fatal))))
      (should (member "c1" gmacs-test-protocol--closed)))))

(ert-deftest gmacs-test-protocol-unauthenticated-shapeless-message-closed ()
  "Before hello, a message with no usable `type' closes with no reply.
API.org 6.3: anything but `hello' from an unauthenticated client is
closed, and the client is told nothing.  A message with no type, a type
that is not a string, and JSON that is not an object at all are each
\"anything but hello\".  Answering `unknown-type' would tell a peer
without the token that a Gmacs protocol endpoint is listening; 9.4
allows at most one fatal `not-authenticated' error."
  (dolist (message (list (list :seq 1)
                         (list :type 7 :seq 1)
                         (list :type :null :seq 1)
                         (list :type (vector "hello") :seq 1)
                         (list :token gmacs-test-protocol--token
                               :schemaVersion 1 :seq 1)
                         (vector 1 2)
                         (vector)
                         7
                         "[1,2]"
                         "{\"seq\":1}"))
    (ert-info ((format "unauthenticated %S" message))
      (gmacs-test-protocol--with-session (c1)
        (should-not
         (condition-case err
             (progn (gmacs-protocol-handle
                     c1 (if (and (listp message) message)
                            (gmacs-test-protocol--wire message)
                          message))
                    nil)
           (error err)))
        (should (member "c1" gmacs-test-protocol--closed))
        (dolist (msg (gmacs-test-protocol--received c1))
          (should (equal "error" (plist-get msg :type)))
          (should (equal "not-authenticated" (plist-get msg :code)))
          (should (eq t (plist-get msg :fatal))))
        ;; Still unauthenticated: a request gets no answer.
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "list-buffers" :seq 2))
        (should-not (member "buffers" (gmacs-test-protocol--types c1)))))))

(ert-deftest gmacs-test-protocol-non-object-message-from-a-client ()
  "JSON that is not an object never signals and never runs a handler.
Valid JSON need not be an object: an array decodes to a vector and a
scalar to itself.  From an authenticated client each one is answered
with one non-fatal `unknown-type' error carrying a null seq (API.org
7.2), the client stays connected, and its next request is served."
  (dolist (message (list (vector 1 2) (vector) 7 1.5 t
                         "[1,2]" "7" "[{\"type\":\"list-buffers\"}]"))
    (ert-info ((format "message %S" message))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (should-not
         (condition-case err
             (progn (gmacs-protocol-handle c1 message) nil)
           (error err)))
        (let ((messages (gmacs-test-protocol--received c1)))
          (should (= 1 (length messages)))
          (should (equal "error" (plist-get (car messages) :type)))
          (should (equal "unknown-type" (plist-get (car messages) :code)))
          (should (eq :null (plist-get (car messages) :seq)))
          (should-not (eq t (plist-get (car messages) :fatal))))
        (should-not (member "c1" gmacs-test-protocol--closed))
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "list-buffers" :seq 2))
        (should (member "buffers" (gmacs-test-protocol--types c1)))))))

(ert-deftest gmacs-test-protocol-unauthenticated-message-rejected ()
  "Every non-hello type sent before a successful hello does nothing.
API.org 6.3: the client is closed with no reply (9.4 also allows one
fatal \"not-authenticated\" error).  Checked for each client type of 7.2,
reserved ones included, each from a fresh client: no command runs, no
setting changes, no extractor is forced, no form is evaluated (even in
Advanced mode), nothing is written, and nothing but that error is sent,
so the buffer list, layouts and sessions do not leak either."
  (gmacs-test-protocol--with-env
    (gmacs-test-protocol--with-sandbox dir
      (let* ((buffer (gmacs-test-protocol--keyed-buffer "hello world\n"))
             (name (buffer-name buffer))
             (gmacs-advanced-mode t)
             (gmacs-test-protocol--eval-canary nil)
             (messages
              (list (list :type "attach" :buffer name)
                    (list :type "detach")
                    (list :type "list-buffers")
                    (list :type "invoke" :command "upcase-word" :args (vector)
                          :pos 1 :buffer name)
                    (list :type "key" :keys "C-c C-M-z" :buffer name :pos 1)
                    (list :type "set-setting" :name "gmacs-advanced-mode"
                          :value :false)
                    (list :type "save-layout" :name "intruder"
                          :layout (list :panes (vector)))
                    (list :type "export" :buffer name :format "markdown")
                    (list :type "list-layouts")
                    (list :type "load-layout" :name "intruder")
                    (list :type "delete-layout" :name "intruder")
                    (list :type "list-sessions")
                    (list :type "set-extractor" :buffer name :extractor :null)
                    (list :type "eval"
                          :form "(setq gmacs-test-protocol--eval-canary 'ran)")
                    (list :type "ping"))))
        ;; Every client type but hello is exercised.
        (should (equal (remove "hello" gmacs-test-protocol--client-types)
                       (mapcar (lambda (m) (plist-get m :type)) messages)))
        (dolist (message messages)
          (ert-info ((format "unauthenticated %s" (plist-get message :type)))
            (gmacs-test-protocol--with-session (c1)
              (gmacs-test-protocol--send c1 (append message (list :seq 1)))
              (should (member "c1" gmacs-test-protocol--closed))
              (dolist (msg (gmacs-test-protocol--received c1))
                (should (equal "error" (plist-get msg :type)))
                (should (equal "not-authenticated" (plist-get msg :code)))
                (should (eq t (plist-get msg :fatal))))
              ;; The session's own `user-emacs-directory' holds the layout
              ;; and session stores; nothing may have been written there.
              (should-not (directory-files-recursively user-emacs-directory "")))
            (should (equal "hello world\n" (gmacs-test-protocol--text buffer)))
            (should-not (with-current-buffer buffer (buffer-modified-p)))
            (should (eq t gmacs-advanced-mode))
            (should (eq gmacs-test-protocol--extractor
                        (buffer-local-value 'gmacs-buffer-extractor buffer)))
            (should-not gmacs-test-protocol--eval-canary)
            (should-not (directory-files-recursively dir "" nil nil))))))))

(ert-deftest gmacs-test-protocol-unknown-type-is-not-fatal ()
  "An unknown type gets one unknown-type error and the connection lives on."
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-protocol--hello c1)
    (gmacs-test-protocol--send c1 (list :type "frobnicate" :seq 4))
    (gmacs-test-protocol--error-reply c1 "unknown-type" 4)
    (should-not gmacs-test-protocol--closed)
    (gmacs-test-protocol--clear)
    (gmacs-test-protocol--send c1 (list :type "ping" :seq 5))
    (should (equal "pong" (plist-get (gmacs-test-protocol--only-reply c1 5) :type)))))

(ert-deftest gmacs-test-protocol-send-error-defaults ()
  "`gmacs-protocol-send-error' fills detail and seq with null, fatal false."
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-require-api 'gmacs-protocol-send-error)
    (should (eq t (gmacs-protocol-send-error c1 "internal" "Something broke.")))
    (let ((msg (car (gmacs-test-protocol--received c1))))
      (should (equal "error" (plist-get msg :type)))
      (should (equal "internal" (plist-get msg :code)))
      (should (equal "Something broke." (plist-get msg :message)))
      (should (eq :null (plist-get msg :detail)))
      (should (eq :null (plist-get msg :seq)))
      (should (eq :false (plist-get msg :fatal))))
    (gmacs-test-protocol--clear)
    (gmacs-protocol-send-error c1 "bad-token" "No." "why" 12 t)
    (let ((msg (car (gmacs-test-protocol--received c1))))
      (should (equal "why" (plist-get msg :detail)))
      (should (eql 12 (plist-get msg :seq)))
      (should (eq t (plist-get msg :fatal))))))

(ert-deftest gmacs-test-protocol-attach-sends-model ()
  "attach replies with one model of the named buffer, echoing seq.
The model is the complete envelope, embedded as an object, and is
exactly what `gmacs-model-to-json' serialises (API.org 7.3)."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-model-to-json)
    (let ((buffer (gmacs-test-protocol--make-buffer "* Top\nbody\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name buffer) :seq 2))
        (let* ((msg (gmacs-test-protocol--only-reply c1 2))
               (model (plist-get msg :model)))
          (should (equal "model" (plist-get msg :type)))
          (should (eql 1 (plist-get model :schemaVersion)))
          (should (equal (buffer-name buffer)
                         (plist-get (plist-get model :buffer) :name)))
          (should (equal (gmacs-test-protocol--fresh-view buffer)
                         (plist-get model :view)))
          (gmacs-test-protocol--check-nodes (plist-get model :view))
          ;; The embedded model is the whole envelope as serialised by
          ;; `gmacs-model-to-json', not a string and not a projection.
          ;; Only the session timestamp may differ between two extractions.
          (should (equal (gmacs-test-protocol--sans-session
                          (gmacs-json-decode
                           (gmacs-model-to-json (gmacs-extract buffer))))
                         (gmacs-test-protocol--sans-session model))))))))

(ert-deftest gmacs-test-protocol-attach-missing-buffer ()
  "attach to a buffer that does not exist gets no-such-buffer."
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-protocol--hello c1)
    (gmacs-test-protocol--send c1 (list :type "attach"
                                        :buffer "gmacs-test-protocol no such buffer"
                                        :seq 2))
    (gmacs-test-protocol--error-reply c1 "no-such-buffer" 2)))

(defun gmacs-test-protocol--failing-extract (_buffer _region)
  "An extract function that always signals."
  (error "Deliberate extractor failure from the Gmacs protocol tests"))

(ert-deftest gmacs-test-protocol-attach-failing-extractor-sends-fallback ()
  "attach to a buffer whose extractor signals still gets a usable model.
API.org 5.7 and 9.4: extraction failing yields the generic fallback
model (root \"r\", every node with :id and :pos), never a dead or
closed connection; any error sent alongside is a non-fatal
extract-failed."
  (gmacs-test-protocol--with-env
    (let ((name 'gmacs-test-protocol-failing-extractor)
          (buffer (gmacs-test-protocol--make-buffer "some text\n" nil t)))
      (unwind-protect
          (progn
            (gmacs-register-extractor name
                                      :probe (lambda (_buffer) nil)
                                      :extract #'gmacs-test-protocol--failing-extract
                                      :priority 122
                                      :category "outline"
                                      :label "Gmacs protocol failing extractor")
            (with-current-buffer buffer
              (setq-local gmacs-buffer-extractor name))
            (gmacs-test-protocol--with-session (c1)
              (gmacs-test-protocol--hello c1)
              (gmacs-test-protocol--send c1 (list :type "attach"
                                                  :buffer (buffer-name buffer)
                                                  :seq 2))
              (let* ((messages (gmacs-test-protocol--received c1))
                     (models (seq-filter (lambda (m) (equal "model" (plist-get m :type)))
                                         messages))
                     (model (plist-get (car models) :model)))
                (should (= 1 (length models)))
                (should (eql 2 (plist-get (car models) :seq)))
                (should (equal "generic"
                               (plist-get (plist-get model :buffer) :category)))
                (gmacs-test-protocol--check-nodes (plist-get model :view))
                (dolist (msg messages)
                  (unless (equal "model" (plist-get msg :type))
                    (should (equal "error" (plist-get msg :type)))
                    (should (equal "extract-failed" (plist-get msg :code)))
                    (should (eq :false (plist-get msg :fatal))))))
              (should-not gmacs-test-protocol--closed)))
        (gmacs-unregister-extractor name)))))

(ert-deftest gmacs-test-protocol-attach-replaces-attachment ()
  "Attaching to a second buffer detaches from the first, implicitly.
A change to the first buffer is then never rendered to the client."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-notify-change
                            'gmacs-protocol-render-dirty)
    (let ((first (gmacs-test-protocol--make-buffer "first\n"))
          (second (gmacs-test-protocol--make-buffer "second\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name first) :seq 2))
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name second) :seq 3))
        (should (equal (buffer-name second)
                       (plist-get (plist-get (plist-get
                                              (car (last (gmacs-test-protocol--received c1)))
                                              :model)
                                             :buffer)
                                  :name)))
        (gmacs-test-protocol--clear)
        (with-current-buffer first (insert "changed "))
        (gmacs-protocol-notify-change first)
        (gmacs-test-protocol--cancel-render-timers)
        (gmacs-protocol-render-dirty)
        (should-not (gmacs-test-protocol--received c1))
        ;; Control: the render path does work, for the buffer now attached,
        ;; so the silence above is the detachment and not a dead renderer.
        (with-current-buffer second (insert "changed "))
        (gmacs-protocol-notify-change second)
        (gmacs-test-protocol--cancel-render-timers)
        (gmacs-protocol-render-dirty)
        (should (equal '("patch") (gmacs-test-protocol--types c1)))
        (should (equal (buffer-name second)
                       (plist-get (car (gmacs-test-protocol--received c1))
                                  :buffer)))))))

(ert-deftest gmacs-test-protocol-detach-no-reply-idempotent ()
  "detach sends nothing, twice in a row is fine, and stops renders."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-notify-change
                            'gmacs-protocol-render-dirty)
    (let ((buffer (gmacs-test-protocol--make-buffer "text\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name buffer) :seq 2))
        ;; Control: while attached, a change is rendered to the client, so
        ;; the silence after detach below is the detach and not a dead
        ;; renderer.
        (gmacs-test-protocol--clear)
        (with-current-buffer buffer (insert "attached "))
        (gmacs-protocol-notify-change buffer)
        (gmacs-test-protocol--cancel-render-timers)
        (gmacs-protocol-render-dirty)
        (should (equal '("patch") (gmacs-test-protocol--types c1)))
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "detach" :seq 3))
        (gmacs-test-protocol--send c1 (list :type "detach" :seq 4))
        (should-not (gmacs-test-protocol--received c1))
        (should-not gmacs-test-protocol--closed)
        (with-current-buffer buffer (insert "more "))
        (gmacs-protocol-notify-change buffer)
        (gmacs-test-protocol--cancel-render-timers)
        (gmacs-protocol-render-dirty)
        (should-not (gmacs-test-protocol--received c1))))))

(ert-deftest gmacs-test-protocol-list-buffers ()
  "list-buffers replies with one buffers message echoing seq."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "abc\n" 'text-mode)))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "list-buffers" :seq 4))
        (let* ((msg (gmacs-test-protocol--only-reply c1 4))
               (entry (seq-find (lambda (b) (equal (buffer-name buffer)
                                                   (plist-get b :name)))
                                (plist-get msg :buffers))))
          (should (equal "buffers" (plist-get msg :type)))
          (should entry)
          (should (equal "text-mode" (plist-get entry :majorMode)))
          (should (eql 4 (plist-get entry :size))))))))

;;;; Command mapping: invoke and key (TESTING.org 5)

(defun gmacs-test-protocol--compare-invoke (text mode command pos &optional args)
  "Invoke COMMAND at POS through the protocol and directly; compare.
TEXT fills two identical buffers in MODE.  ARGS is the JSON args vector.
Asserts the resulting text, point and kill ring agree, and that the
command really changed the text.  Returns the resulting text."
  (gmacs-test-protocol--with-env
    (let* ((via (gmacs-test-protocol--make-buffer text mode))
           (direct (gmacs-test-protocol--make-buffer text mode))
           (args (or args (vector)))
           via-kill direct-kill)
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (let ((kill-ring nil) (kill-ring-yank-pointer nil)
              (interprogram-cut-function nil) (interprogram-paste-function nil)
              (save-interprogram-paste-before-kill nil)
              (last-command nil) (current-prefix-arg nil))
          (gmacs-test-protocol--send c1 (list :type "invoke"
                                              :command (symbol-name command)
                                              :args args :pos pos
                                              :buffer (buffer-name via) :seq 5))
          (setq via-kill (copy-sequence kill-ring))
          (setq kill-ring nil kill-ring-yank-pointer nil last-command nil)
          (with-current-buffer direct
            (goto-char pos)
            (if (= 0 (length args))
                (call-interactively command)
              (apply command (append args nil))))
          (setq direct-kill (copy-sequence kill-ring)))
        (dolist (msg (gmacs-test-protocol--received c1))
          (should-not (equal "error" (plist-get msg :type)))))
      (should-not (equal text (gmacs-test-protocol--text direct)))
      (should (equal (gmacs-test-protocol--text direct)
                     (gmacs-test-protocol--text via)))
      (should (equal (gmacs-test-protocol--point direct)
                     (gmacs-test-protocol--point via)))
      (should (equal (mapcar #'substring-no-properties direct-kill)
                     (mapcar #'substring-no-properties via-kill)))
      (gmacs-test-protocol--text via))))

(ert-deftest gmacs-test-protocol-invoke-matches-direct-upcase-word ()
  "invoke upcase-word at pos changes the buffer exactly as M-u there would."
  (should (equal "hello WORLD again\n"
                 (gmacs-test-protocol--compare-invoke
                  "hello world again\n" nil 'upcase-word 7))))

(ert-deftest gmacs-test-protocol-invoke-args-are-applied ()
  "invoke with non-empty args applies the command to them (API.org 7.2)."
  (should (equal "hello WORLD AGAIN\n"
                 (gmacs-test-protocol--compare-invoke
                  "hello world again\n" nil 'upcase-word 7 (vector 2)))))

(ert-deftest gmacs-test-protocol-invoke-matches-direct-kill-line ()
  "invoke kill-line matches C-k: same text, point and kill ring."
  (should (equal "first line\nse\nthird\n"
                 (gmacs-test-protocol--compare-invoke
                  "first line\nsecond line\nthird\n" nil 'kill-line 14))))

(ert-deftest gmacs-test-protocol-invoke-matches-direct-org-move-subtree-down ()
  "invoke org-move-subtree-down matches running it in an identical buffer."
  (require 'org)
  (should (equal "* Beta\nbeta body\n* Alpha\nalpha body\n* Gamma\n"
                 (gmacs-test-protocol--compare-invoke
                  "* Alpha\nalpha body\n* Beta\nbeta body\n* Gamma\n"
                  'org-mode 'org-move-subtree-down 1))))

(ert-deftest gmacs-test-protocol-invoke-null-pos-leaves-point ()
  "invoke with pos null runs the command where point already is."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "one two three\n")))
      (with-current-buffer buffer (goto-char 5))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "invoke" :command "upcase-word"
                                            :args (vector) :pos :null
                                            :buffer (buffer-name buffer) :seq 5))
        (should (equal "one TWO three\n" (gmacs-test-protocol--text buffer)))
        (should (eql 8 (gmacs-test-protocol--point buffer)))))))

(ert-deftest gmacs-test-protocol-invoke-reply-patches-the-model ()
  "After invoke, the reply brings the client's model up to date.
The reply echoes seq; a patch applied to the model from attach equals a
fresh extraction, and a model reply is that extraction."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-apply-ops)
    (let ((buffer (gmacs-test-protocol--make-buffer
                   "* One\nalpha beta\n* Two\ngamma\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name buffer) :seq 2))
        (let ((base (plist-get (car (gmacs-test-protocol--received c1)) :model)))
          (gmacs-test-protocol--clear)
          (gmacs-test-protocol--send c1 (list :type "invoke" :command "upcase-word"
                                              :args (vector) :pos 7
                                              :buffer (buffer-name buffer) :seq 5))
          (should (equal "* One\nALPHA beta\n* Two\ngamma\n"
                         (gmacs-test-protocol--text buffer)))
          (let* ((replies (seq-filter (lambda (m) (eql 5 (plist-get m :seq)))
                                      (gmacs-test-protocol--received c1)))
                 (reply (car replies))
                 (fresh (gmacs-test-protocol--fresh-view buffer)))
            (should (= 1 (length replies)))
            ;; API.org 7.2: a model only when the diff exceeds
            ;; `gmacs-patch-max-ops'; one upcased word is far below it.
            (should (equal "patch" (plist-get reply :type)))
            (should (equal (buffer-name buffer) (plist-get reply :buffer)))
            (should (integerp (plist-get reply :generatedAt)))
            (should (< (abs (- (plist-get reply :generatedAt) (float-time))) 60))
            (should (vectorp (plist-get reply :ops)))
            (should (> (length (plist-get reply :ops)) 0))
            (should (equal fresh
                           (gmacs-test-protocol--strict-apply
                            (plist-get base :view) (plist-get reply :ops))))
            (should (equal fresh
                           (plist-get (gmacs-protocol-apply-ops
                                       base (plist-get reply :ops))
                                      :view)))))))))

(ert-deftest gmacs-test-protocol-invoke-denied-changes-nothing ()
  "A command the filter refuses does not run and gets command-denied.
The filter is consulted with the command symbol and the args list."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "hello world\n"))
          (asked nil))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (let ((gmacs-command-filter-functions
               (list (lambda (command args)
                       (push (list command args) asked)
                       (not (eq command 'upcase-word))))))
          (gmacs-test-protocol--send c1 (list :type "invoke" :command "upcase-word"
                                              :args (vector) :pos 7
                                              :buffer (buffer-name buffer) :seq 5)))
        (gmacs-test-protocol--error-reply c1 "command-denied" 5)
        (should (member '(upcase-word nil) asked))
        ;; Point is not asserted: API.org 10.6 lets `gmacs-actions-invoke'
        ;; move point to POS before it consults the filter.
        (should (equal "hello world\n" (gmacs-test-protocol--text buffer)))
        (should-not (with-current-buffer buffer (buffer-modified-p)))
        ;; Control: with the filter permitting it, the same request runs.
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "invoke" :command "upcase-word"
                                            :args (vector) :pos 7
                                            :buffer (buffer-name buffer) :seq 6))
        (should-not (member "error" (gmacs-test-protocol--types c1)))
        (should (equal "hello WORLD\n" (gmacs-test-protocol--text buffer)))))))

(ert-deftest gmacs-test-protocol-invoke-unknown-command ()
  "invoke of a name with no function definition gets unknown-command."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "text\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "invoke"
                                            :command "gmacs-test-protocol-no-such-command"
                                            :args (vector) :pos 1
                                            :buffer (buffer-name buffer) :seq 6))
        (gmacs-test-protocol--error-reply c1 "unknown-command" 6)
        (should (equal "text\n" (gmacs-test-protocol--text buffer)))))))

(ert-deftest gmacs-test-protocol-invoke-missing-buffer ()
  "invoke naming a buffer that does not exist gets no-such-buffer."
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-protocol--hello c1)
    (gmacs-test-protocol--send c1 (list :type "invoke" :command "upcase-word"
                                        :args (vector) :pos 1
                                        :buffer "gmacs-test-protocol no such buffer"
                                        :seq 6))
    (gmacs-test-protocol--error-reply c1 "no-such-buffer" 6)))

(ert-deftest gmacs-test-protocol-invoke-command-failed ()
  "A command that signals gets a non-fatal command-failed error."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "text\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "invoke"
                                            :command "gmacs-test-protocol--failing-command"
                                            :args (vector) :pos 1
                                            :buffer (buffer-name buffer) :seq 7))
        (gmacs-test-protocol--error-reply c1 "command-failed" 7)
        (should-not gmacs-test-protocol--closed)))))

(defun gmacs-test-protocol--keyed-buffer (text)
  "Return a test buffer holding TEXT with C-c C-M-z bound locally."
  (let ((buffer (gmacs-test-protocol--make-buffer text))
        (map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-M-z") #'gmacs-test-protocol--insert-marker)
    (with-current-buffer buffer (use-local-map map))
    buffer))

(ert-deftest gmacs-test-protocol-key-runs-bound-command ()
  "key resolves the sequence in the target buffer and runs its command.
The result matches calling the bound command directly at the same pos."
  (gmacs-test-protocol--with-env
    (let ((via (gmacs-test-protocol--keyed-buffer "abcdef\n"))
          (direct (gmacs-test-protocol--keyed-buffer "abcdef\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "key" :keys "C-c C-M-z"
                                            :buffer (buffer-name via) :pos 4
                                            :seq 6))
        (dolist (msg (gmacs-test-protocol--received c1))
          (should-not (equal "error" (plist-get msg :type)))))
      (with-current-buffer direct
        (goto-char 4)
        (call-interactively (key-binding (kbd "C-c C-M-z"))))
      (should (equal "abc<Z>def\n" (gmacs-test-protocol--text direct)))
      (should (equal (gmacs-test-protocol--text direct)
                     (gmacs-test-protocol--text via)))
      (should (equal (gmacs-test-protocol--point direct)
                     (gmacs-test-protocol--point via))))))

(ert-deftest gmacs-test-protocol-key-unbound ()
  "key with no binding in the target buffer gets unbound-key."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--keyed-buffer "abc\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "key" :keys "<f35>"
                                            :buffer (buffer-name buffer) :pos 1
                                            :seq 6))
        (gmacs-test-protocol--error-reply c1 "unbound-key" 6)
        (should (equal "abc\n" (gmacs-test-protocol--text buffer)))))))

(ert-deftest gmacs-test-protocol-key-goes-through-filter ()
  "key passes the bound command through the same command filter as invoke."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--keyed-buffer "abc\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (let ((gmacs-command-filter-functions
               (list (lambda (command _args)
                       (not (eq command 'gmacs-test-protocol--insert-marker))))))
          (gmacs-test-protocol--send c1 (list :type "key" :keys "C-c C-M-z"
                                              :buffer (buffer-name buffer) :pos 2
                                              :seq 6)))
        (gmacs-test-protocol--error-reply c1 "command-denied" 6)
        (should (equal "abc\n" (gmacs-test-protocol--text buffer)))))))

;;;; Settings, layouts, export, reserved types

(ert-deftest gmacs-test-protocol-set-setting-unknown ()
  "set-setting of a name outside the schema gets unknown-setting."
  (gmacs-test-protocol--with-sandbox _dir
    (gmacs-test-protocol--with-session (c1)
      (gmacs-test-protocol--hello c1)
      (gmacs-test-protocol--send c1 (list :type "set-setting"
                                          :name "gmacs-test-protocol-not-a-setting"
                                          :value t :seq 7))
      (gmacs-test-protocol--error-reply c1 "unknown-setting" 7))))

(ert-deftest gmacs-test-protocol-set-setting-broadcasts ()
  "set-setting replies with settings to every client, not just the sender.
The sender's reply echoes seq; the new value is in both listings.  The
custom file is a temporary one and the variable's customization state is
restored afterwards."
  (gmacs-test-protocol--with-sandbox _dir
    (let ((plist (copy-sequence (symbol-plist 'gmacs-advanced-mode)))
          (user-settings (copy-tree (get 'user 'theme-settings)))
          (gmacs-advanced-mode nil))
      (unwind-protect
          (gmacs-test-protocol--with-session (c1 c2)
            (gmacs-test-protocol--hello c1)
            (gmacs-test-protocol--hello c2)
            (gmacs-test-protocol--send c1 (list :type "set-setting"
                                                :name "gmacs-advanced-mode"
                                                :value t :seq 7))
            (dolist (client (list c1 c2))
              (let* ((msgs (seq-filter (lambda (m) (equal "settings" (plist-get m :type)))
                                       (gmacs-test-protocol--received client)))
                     (entry (and msgs
                                 (seq-find (lambda (s) (equal "gmacs-advanced-mode"
                                                              (plist-get s :name)))
                                           (plist-get (car msgs) :settings)))))
                (ert-info ((format "client %s" (plist-get client :id)))
                  (should (= 1 (length msgs)))
                  (should entry)
                  (should (eq t (plist-get entry :value))))))
            (should (eql 7 (plist-get (car (gmacs-test-protocol--received c1)) :seq)))
            (should (memq (plist-get (car (gmacs-test-protocol--received c2)) :seq)
                          '(nil :null))))
        (setplist 'gmacs-advanced-mode plist)
        (put 'user 'theme-settings user-settings)))))

(ert-deftest gmacs-test-protocol-save-layout-replies-layouts ()
  "save-layout stores the layout and replies with layouts naming it."
  (gmacs-test-protocol--with-sandbox _dir
    (gmacs-test-protocol--with-session (c1)
      (gmacs-test-protocol--hello c1)
      (gmacs-test-protocol--send c1 (list :type "save-layout" :name "default"
                                          :layout (list :panes (vector (list :buffer "x")))
                                          :seq 8))
      (let* ((msg (gmacs-test-protocol--only-reply c1 8))
             (entry (seq-find (lambda (l) (equal "default" (plist-get l :name)))
                              (plist-get msg :layouts))))
        (should (equal "layouts" (plist-get msg :type)))
        (should (vectorp (plist-get msg :layouts)))
        (should entry)
        (should (integerp (plist-get entry :savedAt)))
        (should (< (abs (- (plist-get entry :savedAt) (float-time))) 60))
        (should-not (plist-member msg :restored)))
      ;; The layout was really stored: a later listing still names it, and
      ;; deleting it takes it out of the listing again.
      (gmacs-test-protocol--clear)
      (gmacs-test-protocol--send c1 (list :type "list-layouts" :seq 9))
      (should (equal '("default")
                     (mapcar (lambda (l) (plist-get l :name))
                             (plist-get (gmacs-test-protocol--only-reply c1 9)
                                        :layouts))))
      (gmacs-test-protocol--clear)
      (gmacs-test-protocol--send c1 (list :type "delete-layout" :name "default"
                                          :seq 10))
      (let ((msg (gmacs-test-protocol--only-reply c1 10)))
        (should (equal "layouts" (plist-get msg :type)))
        (should (equal [] (plist-get msg :layouts)))))))

(ert-deftest gmacs-test-protocol-export-replies-exported ()
  "export writes under the export directory and reports path and bytes."
  (require 'org)
  (gmacs-test-protocol--with-env
    (gmacs-test-protocol--with-sandbox dir
      (let ((buffer (gmacs-test-protocol--make-buffer
                     "* Heading\nSome body text.\n" 'org-mode)))
        (gmacs-test-protocol--with-session (c1)
          (gmacs-test-protocol--hello c1)
          (gmacs-test-protocol--send c1 (list :type "export"
                                              :buffer (buffer-name buffer)
                                              :format "markdown" :seq 9))
          (let* ((msg (gmacs-test-protocol--only-reply c1 9))
                 (path (plist-get msg :path)))
            (should (equal "exported" (plist-get msg :type)))
            (should (equal "markdown" (plist-get msg :format)))
            (should (stringp path))
            (should (string-prefix-p (file-truename dir) (file-truename path)))
            (should (file-regular-p path))
            (should (eql (file-attribute-size (file-attributes path))
                         (plist-get msg :bytes)))
            ;; The file holds the buffer's content, not just some bytes.
            (let ((content (with-temp-buffer
                             (insert-file-contents path)
                             (buffer-string))))
              (should (string-match-p "Heading" content))
              (should (string-match-p "Some body text\\." content)))))))))

(ert-deftest gmacs-test-protocol-reserved-layout-types ()
  "list-layouts, load-layout and delete-layout reply as API.org 7.2 says.
Missing layouts get no-such-layout; a listing is always a vector."
  (gmacs-test-protocol--with-sandbox _dir
    (gmacs-test-protocol--with-session (c1)
      (gmacs-test-protocol--hello c1)
      (gmacs-test-protocol--send c1 (list :type "list-layouts" :seq 10))
      (let ((msg (gmacs-test-protocol--only-reply c1 10)))
        (should (equal "layouts" (plist-get msg :type)))
        (should (equal [] (plist-get msg :layouts))))
      (gmacs-test-protocol--clear)
      (gmacs-test-protocol--send c1 (list :type "load-layout" :name "absent" :seq 11))
      (gmacs-test-protocol--error-reply c1 "no-such-layout" 11)
      (gmacs-test-protocol--clear)
      (gmacs-test-protocol--send c1 (list :type "delete-layout" :name "absent" :seq 12))
      (gmacs-test-protocol--error-reply c1 "no-such-layout" 12))))

(ert-deftest gmacs-test-protocol-reserved-ping-and-sessions ()
  "ping gets pong with a current generatedAt; list-sessions gets sessions."
  (gmacs-test-protocol--with-sandbox _dir
    (gmacs-test-protocol--with-session (c1)
      (gmacs-test-protocol--hello c1)
      (gmacs-test-protocol--send c1 (list :type "ping" :seq 13))
      (let ((msg (gmacs-test-protocol--only-reply c1 13)))
        (should (equal "pong" (plist-get msg :type)))
        (should (integerp (plist-get msg :generatedAt)))
        (should (< (abs (- (plist-get msg :generatedAt) (float-time))) 60)))
      (gmacs-test-protocol--clear)
      ;; No session is registered in this sandbox: an empty vector.
      (gmacs-test-protocol--send c1 (list :type "list-sessions" :seq 14))
      (let ((msg (gmacs-test-protocol--only-reply c1 14)))
        (should (equal "sessions" (plist-get msg :type)))
        (should (equal [] (plist-get msg :sessions))))
      ;; A running server registers this daemon (in the helper's own
      ;; temporary `user-emacs-directory'); the listing then carries it,
      ;; with the real ports, live and marked as self (API.org 7.3).
      (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-http-port
                              'gmacs-server-ws-port)
      (gmacs-test-with-server
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "list-sessions" :seq 15))
        (let* ((msg (gmacs-test-protocol--only-reply c1 15))
               (sessions (plist-get msg :sessions))
               (self (seq-filter (lambda (s) (eq t (plist-get s :self)))
                                 sessions)))
          (should (equal "sessions" (plist-get msg :type)))
          (should (vectorp sessions))
          (should (= 1 (length self)))
          (let ((s (car self)))
            (should (stringp (plist-get s :daemon)))
            (should (eql (gmacs-test-server-http-port) (plist-get s :httpPort)))
            (should (eql (gmacs-test-server-ws-port) (plist-get s :wsPort)))
            (should (eql (emacs-pid) (plist-get s :pid)))
            (should (eq t (plist-get s :live)))
            (should (stringp (plist-get s :url)))
            (should (string-match-p
                     (format ":%d/" (gmacs-test-server-http-port))
                     (plist-get s :url)))))))))

(ert-deftest gmacs-test-protocol-reserved-set-extractor ()
  "set-extractor forces the extractor, replies with its model, null clears."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "* Head\nbody\n" nil t)))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "set-extractor"
                                            :buffer (buffer-name buffer)
                                            :extractor "gmacs-test-protocol-extractor"
                                            :seq 15))
        (let ((msg (gmacs-test-protocol--only-reply c1 15)))
          (should (equal "model" (plist-get msg :type)))
          (should (equal "gmacs-test-protocol-extractor"
                         (plist-get (plist-get (plist-get msg :model) :buffer)
                                    :extractor))))
        (should (eq gmacs-test-protocol--extractor
                    (buffer-local-value 'gmacs-buffer-extractor buffer)))
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "set-extractor"
                                            :buffer (buffer-name buffer)
                                            :extractor :null :seq 16))
        (should (equal "model" (plist-get (gmacs-test-protocol--only-reply c1 16)
                                          :type)))
        (should-not (buffer-local-value 'gmacs-buffer-extractor buffer))))))

(ert-deftest gmacs-test-protocol-reserved-eval-beginner-refused ()
  "eval in Beginner mode gets advanced-only and the form never runs."
  (gmacs-test-protocol--with-session (c1)
    (let ((gmacs-advanced-mode nil)
          (gmacs-test-protocol--eval-canary nil))
      (gmacs-test-protocol--hello c1)
      (gmacs-test-protocol--send c1 (list :type "eval"
                                          :form "(setq gmacs-test-protocol--eval-canary 'ran)"
                                          :seq 17))
      (gmacs-test-protocol--error-reply c1 "advanced-only" 17)
      (should-not gmacs-test-protocol--eval-canary))))

;;;; 7.5 Render triggers

(ert-deftest gmacs-test-protocol-render-coalesces-edits ()
  "Several edits schedule one render; one tick extracts once for all clients.
Uses the real trigger, `after-change-functions' via
`gmacs-protocol-install-hooks'.  Each attached client then gets one
patch that brings its model up to date."
  (gmacs-test-protocol--refuse-while-running)
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-install-hooks 'gmacs-protocol-remove-hooks
                            'gmacs-protocol-render-dirty 'gmacs-protocol-apply-ops)
    (let ((buffer (gmacs-test-protocol--make-buffer "* One\nalpha\n* Two\nbeta\n")))
      (gmacs-test-protocol--with-session (c1 c2)
        (unwind-protect
            (let (bases)
              (dolist (client (list c1 c2))
                (gmacs-test-protocol--hello client)
                (gmacs-test-protocol--send client (list :type "attach"
                                                        :buffer (buffer-name buffer)
                                                        :seq 2))
                (push (cons (plist-get client :id)
                            (plist-get (car (last (gmacs-test-protocol--received client)))
                                       :model))
                      bases))
              (gmacs-test-protocol--clear)
              (gmacs-test-protocol--cancel-render-timers)
              (gmacs-protocol-install-hooks)
              (with-current-buffer buffer
                (dotimes (i 5)
                  (goto-char (point-max))
                  (insert (format "edit %d\n" i))))
              (should (= 1 (length (gmacs-test-protocol--render-timers))))
              (gmacs-test-protocol--cancel-render-timers)
              (setq gmacs-test-protocol--extract-count 0)
              (should (eql 2 (gmacs-protocol-render-dirty)))
              (should (= 1 gmacs-test-protocol--extract-count))
              (let ((fresh (gmacs-test-protocol--fresh-view buffer)))
                (dolist (client (list c1 c2))
                  (let ((updates (seq-filter
                                  (lambda (m) (member (plist-get m :type)
                                                      '("patch" "model")))
                                  (gmacs-test-protocol--received client)))
                        (base (cdr (assoc (plist-get client :id) bases))))
                    (ert-info ((format "client %s" (plist-get client :id)))
                      (should (= 1 (length updates)))
                      ;; Five short lines are far below `gmacs-patch-max-ops',
                      ;; so the update must be a patch (API.org 7.4).
                      (should (equal "patch" (plist-get (car updates) :type)))
                      (should (memq (plist-get (car updates) :seq) '(nil :null)))
                      (should (equal fresh
                                     (gmacs-test-protocol--strict-apply
                                      (plist-get base :view)
                                      (plist-get (car updates) :ops))))))))
              ;; The dirty set was cleared: another tick extracts nothing.
              (setq gmacs-test-protocol--extract-count 0)
              (gmacs-protocol-render-dirty)
              (should (= 0 gmacs-test-protocol--extract-count)))
          (gmacs-protocol-remove-hooks))))))

(ert-deftest gmacs-test-protocol-render-timer-cancelled-by-remove-hooks ()
  "`gmacs-protocol-remove-hooks' cancels a pending render timer."
  (gmacs-test-protocol--refuse-while-running)
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-notify-change
                            'gmacs-protocol-remove-hooks)
    (let ((buffer (gmacs-test-protocol--make-buffer "text\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name buffer) :seq 2))
        (gmacs-test-protocol--cancel-render-timers)
        (gmacs-protocol-notify-change buffer)
        (should (gmacs-test-protocol--render-timers))
        (gmacs-protocol-remove-hooks)
        (should-not (gmacs-test-protocol--render-timers))))))

(ert-deftest gmacs-test-protocol-render-timer-cancelled-on-server-stop ()
  "`gmacs-server-stop' cancels a pending render timer (API.org 7.5)."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-notify-change 'gmacs-server-stop)
    (let ((buffer (gmacs-test-protocol--make-buffer "text\n")))
      (gmacs-test-with-server
        (gmacs-test-protocol--with-session (c1)
          (gmacs-test-protocol--hello c1)
          (gmacs-test-protocol--send c1 (list :type "attach"
                                              :buffer (buffer-name buffer) :seq 2))
          (gmacs-test-protocol--cancel-render-timers)
          (gmacs-protocol-notify-change buffer)
          (should (gmacs-test-protocol--render-timers))
          (gmacs-server-stop)
          (should-not (gmacs-test-protocol--render-timers)))))))

;;;; Over a real WebSocket

(defun gmacs-test-protocol--wait (predicate &optional timeout)
  "Service processes until PREDICATE is non-nil or TIMEOUT seconds pass.
Return PREDICATE's last value."
  (let ((deadline (+ (float-time) (or timeout 5.0))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall predicate)))

(defun gmacs-test-protocol--call-with-websocket (fn)
  "Start a real server, open a real client and call FN with three args.
FN receives the websocket, a function returning the decoded frames
received so far (oldest first), and a function returning non-nil once
the socket has closed.  Everything is closed afterwards."
  (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-ws-port
                          'gmacs-server-token 'gmacs-protocol-handle
                          'gmacs-json-encode 'gmacs-json-decode)
  (require 'websocket)
  (gmacs-test-with-server
    (let* ((frames nil)
           (closed nil)
           (ws (websocket-open
                (format "ws://127.0.0.1:%d/" (gmacs-test-server-ws-port))
                :on-message (lambda (_ws frame)
                              (setq frames
                                    (append frames
                                            (list (gmacs-json-decode
                                                   (websocket-frame-text frame))))))
                :on-close (lambda (_ws) (setq closed t)))))
      (unwind-protect
          (progn
            (should (gmacs-test-protocol--wait (lambda () (websocket-openp ws))))
            (funcall fn ws (lambda () frames) (lambda () closed)))
        (ignore-errors (websocket-close ws))
        (gmacs-test-protocol--wait (lambda () closed) 1.0)))))

(ert-deftest gmacs-test-protocol-websocket-unauthenticated-rejected ()
  "Over a real socket, a request before hello is dropped and closes it."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "hello world\n")))
      (gmacs-test-protocol--call-with-websocket
       (lambda (ws frames closed)
         (websocket-send-text
          ws (gmacs-json-encode (list :type "invoke" :command "upcase-word"
                                      :args (vector) :pos 1
                                      :buffer (buffer-name buffer) :seq 1)))
         (should (gmacs-test-protocol--wait closed))
         (should (equal "hello world\n" (gmacs-test-protocol--text buffer)))
         (dolist (frame (funcall frames))
           (should (equal "error" (plist-get frame :type)))
           (should (eq t (plist-get frame :fatal)))))))))

(ert-deftest gmacs-test-protocol-websocket-end-to-end ()
  "Over a real socket: hello, attach, invoke; the buffer really changes.
hello yields ready, settings, buffers; attach yields a model; invoke runs
the command and the reply echoes its seq."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "hello world\n")))
      (gmacs-test-protocol--call-with-websocket
       (lambda (ws frames _closed)
         (let ((send (lambda (plist) (websocket-send-text ws (gmacs-json-encode plist))))
               (with-seq (lambda (seq) (seq-filter (lambda (f) (eql seq (plist-get f :seq)))
                                                   (funcall frames)))))
           (funcall send (list :type "hello" :token (gmacs-test-server-token)
                               :schemaVersion 1 :client "ert" :seq 1))
           (should (gmacs-test-protocol--wait
                    (lambda () (>= (length (funcall with-seq 1)) 3))))
           (should (equal '("ready" "settings" "buffers")
                          (mapcar (lambda (f) (plist-get f :type))
                                  (funcall with-seq 1))))
           (funcall send (list :type "attach" :buffer (buffer-name buffer) :seq 2))
           (should (gmacs-test-protocol--wait (lambda () (funcall with-seq 2))))
           (should (equal "model" (plist-get (car (funcall with-seq 2)) :type)))
           (funcall send (list :type "invoke" :command "upcase-word" :args (vector)
                               :pos 7 :buffer (buffer-name buffer) :seq 3))
           (should (gmacs-test-protocol--wait (lambda () (funcall with-seq 3))))
           (should (equal "hello WORLD\n" (gmacs-test-protocol--text buffer)))
           (should (member (plist-get (car (funcall with-seq 3)) :type)
                           '("patch" "model")))))))))

;;;; Regression tests from the integration review

(defvar gmacs-render-span)
(defvar gmacs-render-margin)
(defvar gmacs-fontify-timeout)
(defvar font-lock-mode)
(defvar org-mode-hook)

(declare-function gmacs-spans-in-region "gmacs-core" (beg end parent-id))
(declare-function gmacs-region-for-buffer "gmacs-core" (buffer &optional window))
(declare-function gmacs-model-text "gmacs-core" (model))
(declare-function gmacs-model-extractor "gmacs-core" (model))
(declare-function gmacs-model-category "gmacs-core" (model))

(defun gmacs-test-protocol--errors (client)
  "Return the error messages sent to CLIENT, oldest first."
  (seq-filter (lambda (m) (equal "error" (plist-get m :type)))
              (gmacs-test-protocol--received client)))

(ert-deftest gmacs-test-protocol-json-encode-replaces-non-unicode ()
  "A raw byte, a unibyte byte or a lone surrogate never fails the encoder.
Each becomes U+FFFD, one character for one character, so every position
a model carries stays true; the value handed in is left as it was."
  (gmacs-test-require-api 'gmacs-json-encode 'gmacs-json-decode)
  (let* ((raw (string-to-multibyte "bad \200\377 byte"))
         (unibyte "caf\351.txt")
         (surrogate (string ?a #xD800 ?b))
         (table (make-hash-table :test 'equal))
         (value (list :text raw
                      :name unibyte
                      :items (vector surrogate "plain" 7 :null :false t)
                      :nested (list :deep (vector (list :text raw)))
                      :table table))
         decoded)
    (puthash "key" raw table)
    (should-not (multibyte-string-p unibyte))
    (setq decoded (gmacs-json-decode (gmacs-json-encode value)))
    (should (equal "bad �� byte" (plist-get decoded :text)))
    (should (= (length raw) (length (plist-get decoded :text))))
    (should (equal "caf�.txt" (plist-get decoded :name)))
    (should (equal (vector "a�b" "plain" 7 :null :false t)
                   (plist-get decoded :items)))
    (should (equal "bad �� byte"
                   (plist-get (aref (plist-get (plist-get decoded :nested) :deep) 0)
                              :text)))
    (should (equal "bad �� byte"
                   (plist-get (plist-get decoded :table) :key)))
    ;; Nothing was modified in place.
    (should (equal (string-to-multibyte "bad \200\377 byte")
                   (plist-get value :text)))
    (should (equal "caf\351.txt" (plist-get value :name)))
    (should (equal raw (gethash "key" table)))
    ;; Ordinary text, astral characters included, is untouched.
    (should (equal (list :text "naïve 日本 \U0001F600")
                   (gmacs-json-decode
                    (gmacs-json-encode (list :text "naïve 日本 \U0001F600")))))))

(ert-deftest gmacs-test-protocol-raw-bytes-reach-the-client ()
  "A buffer holding raw bytes, or named with one, is still sent.
Attaching yields a model whose text has every character of the buffer,
and the `buffers' listing that names the buffer is delivered."
  (gmacs-test-protocol--with-env
    (let* ((name (string-to-multibyte "gmacs-test-protocol-caf\351"))
           (buffer (gmacs-test-protocol--make-buffer "" nil nil name))
           (text (string-to-multibyte "ok line\nbad \200\377 byte\n")))
      (with-current-buffer buffer
        (set-buffer-multibyte t)
        (insert text)
        (goto-char (point-min)))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        ;; The name arrives as the browser has it: off the wire, with the
        ;; raw byte already replaced.
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name buffer)
                                            :seq 2))
        (let* ((reply (gmacs-test-protocol--only-reply c1 2))
               (view (plist-get (plist-get reply :model) :view))
               (lines (seq-filter (lambda (n) (equal "line" (plist-get n :type)))
                                  (append (plist-get view :children) nil))))
          (should (equal "model" (plist-get reply :type)))
          (should (equal '("ok line" "bad �� byte")
                         (mapcar (lambda (line)
                                   (mapconcat (lambda (span) (plist-get span :text))
                                              (plist-get line :spans) ""))
                                 lines))))
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "list-buffers" :seq 3))
        (let ((reply (gmacs-test-protocol--only-reply c1 3)))
          (should (equal "buffers" (plist-get reply :type)))
          (should (seq-find (lambda (entry)
                              (equal "gmacs-test-protocol-caf�"
                                     (plist-get entry :name)))
                            (plist-get reply :buffers))))
        (should-not gmacs-test-protocol--closed)))))

(ert-deftest gmacs-test-protocol-org-links-become-link-spans ()
  "A fontified Org link is a span whose :link is the link's target.
Org marks links with `htmlize-link', not with an `org-link' property.
The spans still hold every character of the line."
  (gmacs-test-require-api 'gmacs-spans-in-region)
  (require 'org)
  (let ((buffer (generate-new-buffer "gmacs-test-protocol-org-link"))
        (line "see [[https://x.invalid/a][desc]] and more\n"))
    (unwind-protect
        (with-current-buffer buffer
          (let ((org-startup-folded nil)
                (org-mode-hook nil))
            (delay-mode-hooks (org-mode)))
          (insert line)
          (font-lock-ensure (point-min) (point-max))
          (let* ((spans (append (gmacs-spans-in-region (point-min) (point-max) "r")
                                nil))
                 (links (seq-filter (lambda (span) (stringp (plist-get span :link)))
                                    spans)))
            (should (equal line (mapconcat (lambda (span) (plist-get span :text))
                                           spans "")))
            (should links)
            (dolist (span links)
              (should (equal "https://x.invalid/a" (plist-get span :link))))
            (should (string-match-p
                     "desc"
                     (mapconcat (lambda (span) (plist-get span :text)) links "")))
            (should (seq-find (lambda (span)
                                (equal "gmacs-face--link" (plist-get span :face)))
                              links))
            ;; Text outside the link is not one.
            (should (seq-find (lambda (span)
                                (and (string-match-p "see" (plist-get span :text))
                                     (eq :null (plist-get span :link))))
                              spans))))
      (gmacs-test--kill-buffer-quietly buffer))))

(ert-deftest gmacs-test-protocol-button-tooltip-is-not-a-link ()
  "A button with no `url' is not a link span; its help-echo is no target.
A button that does carry a `url' links to it."
  (gmacs-test-require-api 'gmacs-spans-in-region)
  (with-temp-buffer
    (insert "press ")
    (insert-text-button "here" 'help-echo "mouse-2, RET: describe this symbol"
                        'action #'ignore)
    (insert " or visit ")
    (insert-text-button "site" 'url "https://y.invalid/b" 'action #'ignore)
    (insert "\n")
    (let* ((spans (append (gmacs-spans-in-region (point-min) (point-max) "r") nil))
           (links (seq-filter (lambda (span) (stringp (plist-get span :link)))
                              spans)))
      (should (equal "press here or visit site\n"
                     (mapconcat (lambda (span) (plist-get span :text)) spans "")))
      (should (equal '(("site" . "https://y.invalid/b"))
                     (mapcar (lambda (span) (cons (plist-get span :text)
                                                  (plist-get span :link)))
                             links)))
      (dolist (span spans)
        (should-not (equal "mouse-2, RET: describe this symbol"
                           (plist-get span :link)))))))

(defun gmacs-test-protocol--long-buffer (chars)
  "Return a fresh undisplayed buffer of at least CHARS characters."
  (let ((buffer (gmacs-test-protocol--make-buffer "")))
    (with-current-buffer buffer
      (while (< (buffer-size) chars)
        (insert (format "line at %d of a long buffer of text\n" (point))))
      (goto-char (point-min)))
    buffer))

(ert-deftest gmacs-test-protocol-region-follows-point-when-undisplayed ()
  "With no window, the region is one span that holds point.
It is the first `gmacs-render-span' characters while point is among
them, and moves with point after that, so the end of a long buffer can
be reached.  It never exceeds one span."
  (gmacs-test-require-api 'gmacs-region-for-buffer)
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--long-buffer 100000))
          (gmacs-render-span 40000)
          (gmacs-render-margin 4000))
      (should-not (get-buffer-window buffer t))
      (with-current-buffer buffer
        (let ((size (point-max)))
          (should (equal (list :start 1 :end 40001 :bufferEnd size)
                         (gmacs-region-for-buffer buffer)))
          (goto-char 20000)
          (should (equal (list :start 1 :end 40001 :bufferEnd size)
                         (gmacs-region-for-buffer buffer)))
          (dolist (point (list 35000 50000 77777 (1- size) size))
            (goto-char point)
            (let* ((region (gmacs-region-for-buffer buffer))
                   (start (plist-get region :start))
                   (end (plist-get region :end)))
              (ert-info ((format "point %d region %S" point region))
                (should (<= start point))
                (should (<= point end))
                (should (< start end))
                (should (<= (- end start) 40000))
                (should (= size (plist-get region :bufferEnd))))))
          ;; New text at the end of the buffer is inside the region, and so
          ;; inside the model.
          (goto-char (point-max))
          (insert "NEWEST LINE AT THE END\n")
          (let ((region (gmacs-region-for-buffer buffer)))
            (should (= (point-max) (plist-get region :end)))
            (should (string-match-p
                     "NEWEST LINE AT THE END"
                     (gmacs-model-text (gmacs-extract buffer))))))))))

(ert-deftest gmacs-test-protocol-end-of-buffer-reaches-the-client ()
  "After end-of-buffer in a long undisplayed buffer the client sees the end."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--long-buffer 100000))
          (gmacs-render-span 40000))
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-max))
          (insert "THE VERY LAST LINE\n")))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name buffer)
                                            :seq 2))
        (gmacs-test-protocol--only-reply c1 2)
        (should-not (string-match-p
                     "THE VERY LAST LINE"
                     (plist-get (car gmacs-test-protocol--sent) :json)))
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "invoke"
                                            :command "end-of-buffer"
                                            :args (vector) :pos 1
                                            :buffer (buffer-name buffer)
                                            :seq 3))
        (let* ((entries (seq-filter (lambda (e) (equal "c1" (plist-get e :to)))
                                    gmacs-test-protocol--sent))
               (json (mapconcat (lambda (e) (plist-get e :json)) entries "\n")))
          (should entries)
          (should (string-match-p "THE VERY LAST LINE" json)))))))

(ert-deftest gmacs-test-protocol-region-ignores-a-window-showing-everything ()
  "A window that reports the whole of a large buffer is not believed.
The daemon's own frame is never redisplayed, so a buffer shown there
reports a window end of point-max.  The region stays bounded by
`gmacs-render-span' plus the margins and still holds point."
  (gmacs-test-require-api 'gmacs-region-for-buffer)
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--long-buffer 300000))
          (gmacs-render-span 40000)
          (gmacs-render-margin 4000))
      (save-window-excursion
        (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 1))
                  ((symbol-function 'window-end)
                   (lambda (&rest _) (with-current-buffer buffer (point-max)))))
          (set-window-buffer (selected-window) buffer)
          (dolist (point (list 1 150000 (with-current-buffer buffer (point-max))))
            (set-window-point (selected-window) point)
            (with-current-buffer buffer (goto-char point))
            (let* ((region (gmacs-region-for-buffer buffer))
                   (start (plist-get region :start))
                   (end (plist-get region :end)))
              (ert-info ((format "point %d region %S" point region))
                (should (<= (- end start) 48000))
                (should (< start end))
                (should (<= start point))
                (should (<= point end))))))))))

(ert-deftest gmacs-test-protocol-region-is-never-inverted-by-narrowing ()
  "A window range outside the narrowing yields the narrowed text, not nothing.
:start never exceeds :end, and the model holds the accessible text."
  (gmacs-test-require-api 'gmacs-region-for-buffer)
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--long-buffer 48000))
          (gmacs-render-span 40000)
          (gmacs-render-margin 4000))
      (save-window-excursion
        (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 30000))
                  ((symbol-function 'window-end) (lambda (&rest _) 31000)))
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (save-restriction
              (narrow-to-region 1 200)
              (goto-char 1)
              (let ((region (gmacs-region-for-buffer buffer)))
                (should (equal (list :start 1 :end 200 :bufferEnd 200) region)))
              (should (equal (buffer-substring-no-properties 1 200)
                             (gmacs-model-text (gmacs-extract buffer)))))
            ;; The mirror case: the window lies before the narrowing.
            (save-restriction
              (narrow-to-region 45000 45200)
              (goto-char 45100)
              (cl-letf (((symbol-function 'window-start) (lambda (&rest _) 1))
                        ((symbol-function 'window-end) (lambda (&rest _) 900)))
                (should (equal (list :start 45000 :end 45200 :bufferEnd 45200)
                               (gmacs-region-for-buffer buffer)))))))))))

(defun gmacs-test-protocol--busy (seconds)
  "Burn SECONDS of wall-clock time without ever waiting.
Timers cannot run during this, which is what fontification is like."
  (let ((until (+ (float-time) seconds)))
    (while (< (float-time) until)
      (dotimes (i 200) (ignore i)))))

(ert-deftest gmacs-test-protocol-fontify-timeout-stops-work-that-never-waits ()
  "`gmacs-fontify-timeout' bounds fontification that never yields to timers.
`font-lock-ensure' burns 0.1s per call without waiting, and the region
is ten chunks long.  At a 0.25s timeout the extraction stops fontifying
after a few chunks, well short of all ten, and still returns the whole
text."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-text)
  (gmacs-test-protocol--with-env
    (let* ((buffer (gmacs-test-protocol--long-buffer 40000))
           (gmacs-fontify-timeout 0.25)
           (calls 0)
           (began nil)
           (model nil)
           (elapsed nil))
      (with-current-buffer buffer
        (setq-local font-lock-mode t)
        (cl-letf (((symbol-function 'font-lock-ensure)
                   (lambda (&optional _beg _end)
                     (setq calls (1+ calls))
                     (gmacs-test-protocol--busy 0.1))))
          (setq began (float-time))
          (setq model (gmacs-extract buffer (gmacs-test-protocol--whole buffer)))
          (setq elapsed (- (float-time) began)))
        (ert-info ((format "%d calls in %.2fs" calls elapsed))
          (should (>= calls 1))
          (should (<= calls 5))
          (should (< elapsed 0.9)))
        (should (equal (string-remove-suffix
                        "\n" (gmacs-test-protocol--text buffer))
                       (gmacs-model-text model)))))))

(ert-deftest gmacs-test-protocol-fontify-backs-off-after-a-slow-step ()
  "One fontification step far over the timeout is not repeated at once.
The first extraction pays for the slow step; the next one, straight
after, does not fontify at all and still returns the text."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-text)
  (gmacs-test-protocol--with-env
    (let* ((buffer (gmacs-test-protocol--make-buffer "one\ntwo\nthree\n"))
           (gmacs-fontify-timeout 0.05)
           (calls 0))
      (with-current-buffer buffer
        (setq-local font-lock-mode t)
        (cl-letf (((symbol-function 'font-lock-ensure)
                   (lambda (&optional _beg _end)
                     (setq calls (1+ calls))
                     (gmacs-test-protocol--busy 0.2))))
          (gmacs-extract buffer)
          (should (= 1 calls))
          (let ((model (gmacs-extract buffer)))
            (should (= 1 calls))
            (should (equal "one\ntwo\nthree" (gmacs-model-text model)))))))))

(ert-deftest gmacs-test-protocol-extract-survives-its-buffer-being-killed ()
  "`gmacs-extract' returns a fallback model when the buffer dies under it.
An extractor that kills its buffer and returns a valid extraction must
not make `gmacs-extract' signal (API.org 5.7: never signals)."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-category)
  (gmacs-test-protocol--with-env
    (let ((name 'gmacs-test-protocol-killing-extractor)
          (buffer (gmacs-test-protocol--make-buffer "doomed\n" nil t)))
      (unwind-protect
          (progn
            (gmacs-register-extractor
             name
             :probe (lambda (_buffer) nil)
             :extract (lambda (buf region)
                        (prog1 (gmacs-test-protocol--extract buf region)
                          (let ((kill-buffer-query-functions nil))
                            (kill-buffer buf))))
             :priority 123
             :category "outline"
             :label "Gmacs protocol killing extractor")
            (with-current-buffer buffer
              (setq-local gmacs-buffer-extractor name))
            (let ((model (with-temp-buffer (gmacs-extract buffer))))
              (should-not (buffer-live-p buffer))
              (should (equal "generic" (gmacs-model-category model)))
              (gmacs-test-protocol--check-nodes
               (plist-get (gmacs-test-protocol--wire model) :view))))
        (gmacs-unregister-extractor name)))))

(ert-deftest gmacs-test-protocol-failing-extractor-raises-extract-failed-once ()
  "A fallback model comes with exactly one extract-failed error.
The error echoes the attach's seq and is not fatal.  While the failure
lasts, later renders of the same buffer do not repeat it."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-notify-change
                            'gmacs-protocol-render-dirty)
    (let ((name 'gmacs-test-protocol-failing-extractor-2)
          (buffer (gmacs-test-protocol--make-buffer "some text\n" nil t)))
      (unwind-protect
          (progn
            (gmacs-register-extractor
             name
             :probe (lambda (_buffer) nil)
             :extract (lambda (_buffer _region) (error "Kaboom"))
             :priority 122
             :category "outline"
             :label "Gmacs protocol failing extractor")
            (with-current-buffer buffer
              (setq-local gmacs-buffer-extractor name))
            (gmacs-test-protocol--with-session (c1)
              (gmacs-test-protocol--hello c1)
              (gmacs-test-protocol--send c1 (list :type "attach"
                                                  :buffer (buffer-name buffer)
                                                  :seq 2))
              (should (equal '("model" "error") (gmacs-test-protocol--types c1)))
              (let ((err (car (gmacs-test-protocol--errors c1))))
                (should (equal "extract-failed" (plist-get err :code)))
                (should (eql 2 (plist-get err :seq)))
                (should (eq :false (plist-get err :fatal)))
                (should (string-match-p (regexp-quote (buffer-name buffer))
                                        (plist-get err :message)))
                (should (string-match-p "Kaboom" (plist-get err :detail))))
              (gmacs-test-protocol--clear)
              (with-current-buffer buffer
                (goto-char (point-max))
                (insert "more text\n"))
              (gmacs-protocol-notify-change buffer)
              (gmacs-protocol-render-dirty)
              (should-not (gmacs-test-protocol--errors c1))
              (should-not gmacs-test-protocol--closed)))
        (gmacs-unregister-extractor name)))))

(ert-deftest gmacs-test-protocol-killed-buffer-is-reported-on-the-render-tick ()
  "A client whose attached buffer is killed is told, then sent `buffers'.
The error is a non-fatal no-such-buffer naming the buffer; it is sent
once, and the client can attach elsewhere afterwards."
  (gmacs-test-protocol--with-env
    (gmacs-test-require-api 'gmacs-protocol-render-dirty)
    (let* ((doomed (gmacs-test-protocol--make-buffer "doomed\n"))
           (other (gmacs-test-protocol--make-buffer "other\n"))
           (name (buffer-name doomed)))
      (gmacs-test-protocol--with-session (c1 c2)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--hello c2)
        (gmacs-test-protocol--send c1 (list :type "attach" :buffer name :seq 2))
        (gmacs-test-protocol--send c2 (list :type "attach"
                                            :buffer (buffer-name other) :seq 2))
        (gmacs-test-protocol--clear)
        (let ((kill-buffer-query-functions nil))
          (kill-buffer doomed))
        (gmacs-protocol-render-dirty)
        (let ((messages (gmacs-test-protocol--received c1)))
          (should (equal '("error" "buffers")
                         (seq-take (mapcar (lambda (m) (plist-get m :type))
                                           messages)
                                   2)))
          (should (equal "no-such-buffer" (plist-get (car messages) :code)))
          (should (eq :false (plist-get (car messages) :fatal)))
          (should (equal name (plist-get (car messages) :detail)))
          (should (string-match-p (regexp-quote name)
                                  (plist-get (car messages) :message))))
        ;; The client looking at a live buffer hears no error.
        (should-not (gmacs-test-protocol--errors c2))
        (gmacs-test-protocol--clear)
        (gmacs-protocol-render-dirty)
        (should-not (gmacs-test-protocol--errors c1))
        (gmacs-test-protocol--send c1 (list :type "attach"
                                            :buffer (buffer-name other) :seq 3))
        (should (member "model" (gmacs-test-protocol--types c1)))
        (should-not gmacs-test-protocol--closed)))))

(ert-deftest gmacs-test-protocol-invoke-that-kills-the-buffer-says-so ()
  "invoke of kill-current-buffer answers no-such-buffer and `buffers'.
Both echo the invoke's seq, so the browser stops showing the dead
buffer's model at once."
  (gmacs-test-protocol--with-env
    (let* ((buffer (gmacs-test-protocol--make-buffer "closing\n"))
           (name (buffer-name buffer)))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "attach" :buffer name :seq 2))
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "invoke"
                                            :command "kill-current-buffer"
                                            :args (vector) :pos 1
                                            :buffer name :seq 3))
        (should-not (buffer-live-p buffer))
        (let ((replies (seq-filter (lambda (m) (eql 3 (plist-get m :seq)))
                                   (gmacs-test-protocol--received c1))))
          (should (equal '("error" "buffers")
                         (mapcar (lambda (m) (plist-get m :type)) replies)))
          (should (equal "no-such-buffer" (plist-get (car replies) :code)))
          (should (equal name (plist-get (car replies) :detail))))
        (should-not gmacs-test-protocol--closed)))))

(ert-deftest gmacs-test-protocol-handler-gmacs-error-uses-a-listed-code ()
  "A handler that signals `gmacs-error' is reported with a 9.4 code.
The internal condition name \"gmacs-error\" never reaches the wire."
  (gmacs-test-require-api 'gmacs-error)
  (gmacs-test-protocol--with-session (c1)
    (gmacs-test-protocol--hello c1)
    (let ((original (cdr (assoc "ping" (gmacs-protocol-handlers)))))
      (unwind-protect
          (progn
            (gmacs-protocol-register-handler
             "ping" (lambda (_client _message)
                      (gmacs-error "Deliberate refusal from the tests")))
            (gmacs-test-protocol--send c1 (list :type "ping" :seq 9))
            (let ((msg (gmacs-test-protocol--only-reply c1 9)))
              (should (equal "error" (plist-get msg :type)))
              (should (equal "internal" (plist-get msg :code)))
              (should (eq :false (plist-get msg :fatal)))))
        (gmacs-protocol-register-handler "ping" original)))))

(ert-deftest gmacs-test-protocol-unknown-command-names-the-command ()
  "The unknown-command error carries the name the browser sent.
A name Emacs has never interned must not come back as \"nil\"."
  (gmacs-test-protocol--with-env
    (let ((buffer (gmacs-test-protocol--make-buffer "text\n"))
          (command "gmacs-test-protocol-never-interned-zz-91"))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (gmacs-test-protocol--send c1 (list :type "invoke" :command command
                                            :args (vector) :pos 1
                                            :buffer (buffer-name buffer)
                                            :seq 6))
        (let ((msg (gmacs-test-protocol--error-reply c1 "unknown-command" 6)))
          (should (equal command (plist-get msg :detail)))
          (should (string-match-p (regexp-quote command)
                                  (plist-get msg :message))))
        (should-not (intern-soft command))))))

(ert-deftest gmacs-test-protocol-set-setting-number-text-is-not-zero ()
  "Text that is not a number is refused for a numeric setting, not read as 0.
Text that is wholly a number is still accepted."
  (gmacs-test-require-api 'gmacs-settings-save)
  (gmacs-test-protocol--with-sandbox _dir
    (let ((gmacs-render-margin 4000))
      (gmacs-test-protocol--with-session (c1)
        (gmacs-test-protocol--hello c1)
        (dolist (value '("many" "" "12 monkeys" "soon" " " "1e" "--3"))
          (gmacs-test-protocol--clear)
          (gmacs-test-protocol--send c1 (list :type "set-setting"
                                              :name "gmacs-render-margin"
                                              :value value :seq 4))
          (ert-info ((format "value %S" value))
            (let ((msg (gmacs-test-protocol--only-reply c1 4)))
              (should (equal "error" (plist-get msg :type))))
            (should (eql 4000 gmacs-render-margin))))
        (gmacs-test-protocol--clear)
        (gmacs-test-protocol--send c1 (list :type "set-setting"
                                            :name "gmacs-render-margin"
                                            :value " 2500 " :seq 5))
        (should (equal "settings"
                       (plist-get (gmacs-test-protocol--only-reply c1 5) :type)))
        (should (eql 2500 gmacs-render-margin))))))

(provide 'gmacs-test-protocol)

;;; gmacs-test-protocol.el ends here
