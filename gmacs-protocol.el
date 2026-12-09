;;; gmacs-protocol.el --- Message dispatch and patch ops for Gmacs  -*- lexical-binding: t; -*-

;;; Commentary:

;; The message layer of Gmacs.  Everything the browser says to the daemon and
;; everything the daemon says back passes through this file.
;;
;; Three things live here:
;;
;; 1. The dispatch table.  `gmacs-protocol-handle' decodes a frame, enforces
;;    the handshake, looks the message type up in `gmacs-protocol-handlers'
;;    and runs the handler inside `gmacs-safely'.  A handler that signals
;;    becomes one `error' message to the browser; it never wedges the daemon
;;    (API.org section 9.1).  Other modules add their own message types with
;;    `gmacs-protocol-register-handler' rather than editing this file.
;;
;; 2. The encoders.  One function per server-to-client message of API.org
;;    section 7.3: `model', `patch', `buffers', `settings', `ready', `error',
;;    `layouts', `sessions', `exported', `eval-result' and `pong'.  All of
;;    them go out through `gmacs-server-send', which is the single point that
;;    touches a socket.
;;
;; 3. The patch computer.  `gmacs-protocol-diff-models' turns a previous model
;;    and a new model into the minimal list of ops keyed by node id, and
;;    `gmacs-protocol-apply-ops' is the elisp mirror of the browser's patch
;;    application.  This is pure data code with no I/O, which is what lets
;;    ERT test the mechanism that preserves the browser's focus and scroll.
;;
;; What is NOT here, deliberately: the listeners.  API.org section 1 gives the
;; HTTP listener, the WebSocket listener, the token, Host/Origin validation
;; and the command filter to `gmacs-server.el'.  This file consumes that
;; module's public API (`gmacs-server-send', `gmacs-server-token-valid-p',
;; `gmacs-server-command-allowed-p', `gmacs-server-clients') and defines no
;; `gmacs-server-' symbol of its own.
;;
;; Security-relevant behaviour that IS here, because API.org section 6.3 puts
;; the token on the first message rather than on the upgrade:
;;
;;   - A connection that sends any type other than `hello' before a successful
;;     `hello' is closed with no reply.
;;   - A `hello' carrying a wrong or missing token gets exactly one `error'
;;     with code "bad-token" and is then closed.
;;   - A `hello' carrying a `schemaVersion' other than 1 gets "schema-mismatch"
;;     and is closed.
;;   - Every `invoke', every `key' and the Advanced-mode evaluator pass through
;;     `gmacs-server-command-allowed-p' before anything is executed.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)

(require 'gmacs-core)
(require 'gmacs-server)
(require 'gmacs-actions)
(require 'gmacs-settings)
(require 'gmacs-layout)
(require 'gmacs-export)

(declare-function websocket-openp "websocket" (websocket))
(declare-function gmacs-session-list "gmacs-session" ())
(declare-function gmacs-version "gmacs" ())

(defconst gmacs-protocol-schema-version 1
  "The schema version this daemon speaks.
A client announcing anything else in its `hello' is refused with
the error code \"schema-mismatch\".")

(defconst gmacs-protocol-fallback-version "0.1.0"
  "Version string reported in `ready' when `gmacs-version' is unavailable.
`gmacs-protocol.el' sits below `gmacs.el' in the dependency graph of
API.org section 1 and therefore cannot require it.")


;;; ------------------------------------------------------------------
;;; Small JSON-shape helpers
;;;
;;; API.org section 3.3: elisp nil serialises to {} and is never correct in a
;;; value position.  Everything leaving this file goes through these.

(defun gmacs--protocol-truthy-p (value)
  "Return non-nil when VALUE is a decoded JSON truth.
`nil', `:false' and `:null' are false; everything else is true."
  (not (memq value '(nil :false :null))))

(defun gmacs--protocol-bool (value)
  "Return t or `:false' for VALUE, for a JSON boolean position."
  (if (gmacs--protocol-truthy-p value) t :false))

(defun gmacs--protocol-nullable (value)
  "Return VALUE, or `:null' when VALUE is nil or already `:null'."
  (if (or (null value) (eq value :null)) :null value))

(defun gmacs--protocol-integer (value)
  "Return VALUE when it is an integer, else nil."
  (and (integerp value) value))

(defun gmacs--protocol-vector (sequence)
  "Return SEQUENCE as a vector, for a JSON array position.
Accepts a list, a vector, or nil, and never returns nil."
  (cond ((vectorp sequence) sequence)
        ((null sequence) (vector))
        ((listp sequence) (vconcat sequence))
        (t (vector sequence))))

(defun gmacs--protocol-plain (value)
  "Convert a decoded JSON VALUE into ordinary elisp data.
`:null' and `:false' become nil; vectors and plists are converted
element-wise.  Used for command arguments and setting values, where
the receiver is arbitrary user code that has never heard of `:null'."
  (cond ((eq value :null) nil)
        ((eq value :false) nil)
        ((eq value t) t)
        ((vectorp value) (apply #'vector (mapcar #'gmacs--protocol-plain
                                                 (append value nil))))
        ((and (consp value) (keywordp (car value)))
         (let ((out nil) (tail value))
           (while (and (consp tail) (consp (cdr tail)))
             (push (car tail) out)
             (push (gmacs--protocol-plain (cadr tail)) out)
             (setq tail (cddr tail)))
           (nreverse out)))
        ((consp value) (mapcar #'gmacs--protocol-plain value))
        (t value)))

(defun gmacs--protocol-now ()
  "Return the current time as whole seconds since the epoch."
  (floor (float-time)))

(defun gmacs--protocol-daemon-name ()
  "Return this daemon's name as a string, defaulting to \"0\"."
  (let ((name (bound-and-true-p server-name)))
    (if (stringp name) name "0")))

(defun gmacs--protocol-version-string ()
  "Return the Gmacs version string for the `ready' message."
  (or (and (fboundp 'gmacs-version)
           (let ((value (ignore-errors (gmacs-version))))
             (and (stringp value) value)))
      gmacs-protocol-fallback-version))


;;; ------------------------------------------------------------------
;;; Per-connection state
;;;
;;; API.org section 6.7 keeps the attached buffer and the last model sent in
;;; the client plist that `gmacs-server.el' owns.  We write there, because
;;; that is the contract, and we mirror into a websocket-keyed table, because
;;; this module must still be correct if `gmacs-server-clients' ever hands
;;; back copies.  Reads prefer the client plist and fall back to the mirror.

(defvar gmacs--protocol-state (make-hash-table :test 'eq)
  "Mirror of per-connection protocol state, keyed by websocket object.
Each value is a plist with `:authenticated', `:buffer', `:model',
`:client' and `:opened'.")

(defvar gmacs--protocol-seq :null
  "The `seq' of the message currently being handled, or `:null'.
Bound by `gmacs-protocol-handle' so that the public senders, whose
signatures in API.org section 10.4 take SEQ as optional, can echo it
without every internal caller threading it by hand.")

(defun gmacs--protocol-client-key (client)
  "Return the hash key identifying CLIENT.
The websocket object when there is one, else CLIENT itself."
  (or (plist-get client :ws) client))

(defun gmacs--protocol-slot (client prop)
  "Return PROP for CLIENT, preferring the client plist over the mirror."
  (let ((direct (plist-member client prop)))
    (if direct
        (cadr direct)
      (plist-get (gethash (gmacs--protocol-client-key client)
                          gmacs--protocol-state)
                 prop))))

(defun gmacs--protocol-set-slot (client prop value)
  "Set PROP of CLIENT to VALUE in both the client plist and the mirror.
Return VALUE."
  (when (consp client)
    ;; `plist-put' on a non-empty plist mutates in place, appending with
    ;; `setcdr' when PROP is absent, so `gmacs-server.el' sees the change.
    (plist-put client prop value))
  (let* ((key (gmacs--protocol-client-key client))
         (state (gethash key gmacs--protocol-state)))
    (puthash key
             (plist-put (or state (list :opened (float-time))) prop value)
             gmacs--protocol-state))
  value)

(defun gmacs--protocol-authenticated-p (client)
  "Return non-nil when CLIENT has completed a successful `hello'."
  (gmacs--protocol-truthy-p (gmacs--protocol-slot client :authenticated)))

(defun gmacs--protocol-attached-buffer (client)
  "Return the live buffer CLIENT is attached to, or nil."
  (let ((buffer (gmacs--protocol-slot client :buffer)))
    (and (bufferp buffer) (buffer-live-p buffer) buffer)))

(defun gmacs--protocol-last-model (client)
  "Return the last model sent to CLIENT, or nil."
  (gmacs--protocol-slot client :model))

(defun gmacs--protocol-forget (client)
  "Drop the mirrored state for CLIENT."
  (remhash (gmacs--protocol-client-key client) gmacs--protocol-state))

(defun gmacs--protocol-prune-state ()
  "Drop mirrored state for connections that are gone.
A websocket that reports itself closed is dropped at once.  An entry
whose websocket is not among `gmacs-server-clients' is dropped once it
is older than twice `gmacs-hello-timeout', which leaves room for a
connection that has opened but not yet said `hello'."
  (let ((live (mapcar #'gmacs--protocol-client-key
                      (ignore-errors (gmacs-server-clients))))
        (now (float-time))
        (grace (max 10.0 (* 2.0 (or (bound-and-true-p gmacs-hello-timeout) 5.0))))
        (doomed nil))
    (maphash
     (lambda (key state)
       (cond
        ((and (fboundp 'websocket-openp)
              (recordp key)
              (not (ignore-errors (websocket-openp key))))
         (push key doomed))
        ((and (not (memq key live))
              (> (- now (or (plist-get state :opened) 0.0)) grace))
         (push key doomed))))
     gmacs--protocol-state)
    (dolist (key doomed) (remhash key gmacs--protocol-state))
    (length doomed)))

(defun gmacs--protocol-reset-state ()
  "Forget every connection's protocol state."
  (clrhash gmacs--protocol-state))

(defun gmacs--protocol-clients-attached-to (buffer)
  "Return the authenticated clients currently attached to BUFFER."
  (seq-filter (lambda (client)
                (eq (gmacs--protocol-attached-buffer client) buffer))
              (ignore-errors (gmacs-server-clients))))


;;; ------------------------------------------------------------------
;;; Senders

(defun gmacs--protocol-send (client message)
  "Send MESSAGE, a plist, to CLIENT.  Return t when it was handed off."
  (and (gmacs-server-send client message) t))

(defun gmacs-protocol-send-error (client code message &optional detail seq fatal)
  "Send an `error' message to CLIENT.
CODE is one of the strings in API.org section 9.4.  MESSAGE is the
human-readable sentence the browser shows in Beginner mode.  DETAIL is
the machine-facing addendum, shown only in Advanced mode, and defaults
to `:null'.  SEQ echoes the originating message and defaults to the
message currently being handled.  FATAL non-nil announces that the
connection is about to close.  Return t."
  (gmacs--protocol-send
   client
   (list :type "error"
         :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
         :code code
         :message (if (stringp message) message (format "%s" message))
         :detail (gmacs--protocol-nullable
                  (and detail (if (stringp detail) detail (format "%s" detail))))
         :fatal (gmacs--protocol-bool fatal)))
  t)

(defun gmacs--protocol-refuse (client code message &optional detail seq)
  "Send a fatal CODE error to CLIENT with MESSAGE and DETAIL, then close it.
SEQ echoes the originating message.  Return nil, so a handler can end
with a call to this function."
  (gmacs-protocol-send-error client code message detail seq t)
  (ignore-errors (gmacs-server-close-client client code))
  (gmacs--protocol-forget client)
  nil)

(defun gmacs-protocol-send-ready (client &optional seq)
  "Send the `ready' handshake acknowledgement to CLIENT.
SEQ echoes the `hello' that produced it.  Return t."
  (gmacs--protocol-send
   client
   (list :type "ready"
         :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
         :schemaVersion gmacs-protocol-schema-version
         :daemon (gmacs--protocol-daemon-name)
         :version (gmacs--protocol-version-string)
         :advanced (gmacs--protocol-bool (gmacs-settings-advanced-p)))))

(defun gmacs-protocol-send-settings (client &optional seq)
  "Send the current `settings' vector to CLIENT.
SEQ echoes the originating message.  Return t."
  (gmacs--protocol-send
   client
   (list :type "settings"
         :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
         :settings (gmacs--protocol-vector (gmacs-settings-to-wire)))))

(defun gmacs-protocol-send-buffers (client &optional seq)
  "Send the `buffers' listing to CLIENT.
SEQ echoes the originating message.  Return t."
  (gmacs--protocol-send
   client
   (list :type "buffers"
         :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
         :buffers (gmacs--protocol-vector (gmacs-protocol-buffer-list)))))

(defvar gmacs--extract-failure)

(defun gmacs--protocol-extract (buffer)
  "Extract BUFFER and return (MODEL . FAILURE).
FAILURE is nil, or the string saying why `gmacs-extract' fell back to a
generic model."
  (let ((model (gmacs-extract buffer)))
    (cons model (and (stringp gmacs--extract-failure) gmacs--extract-failure))))

(defun gmacs--protocol-report-failure (client buffer failure &optional seq)
  "Tell CLIENT that the model it was just sent for BUFFER is a fallback.
FAILURE is the reason string, or nil when extraction worked.  Sends one
\"extract-failed\" error when a failure begins and nothing while it
lasts, so a buffer that fails on every render tick raises one toast and
not one per keystroke.  SEQ echoes the originating message."
  (let ((was (gmacs--protocol-slot client :extractFailed)))
    (cond
     ((and failure (not was))
      (gmacs--protocol-set-slot client :extractFailed t)
      (gmacs-protocol-send-error
       client "extract-failed"
       (format "Emacs could not lay out %s, so it is shown as plain text."
               (if (buffer-live-p buffer) (buffer-name buffer) "that buffer"))
       failure seq))
     ((and was (not failure))
      (gmacs--protocol-set-slot client :extractFailed nil))))
  nil)

(defun gmacs--protocol-release-dead (client &optional seq)
  "Detach CLIENT if the buffer it was attached to has been killed.
Sends a \"no-such-buffer\" error naming the buffer, so the browser
stops showing its last model, and then the `buffers' listing, so it has
somewhere to go.  SEQ echoes the originating message.  Return t when
CLIENT was detached, nil when its buffer is alive or it had none."
  (let ((buffer (gmacs--protocol-slot client :buffer)))
    (when (and (bufferp buffer) (not (buffer-live-p buffer)))
      (let ((name (or (gmacs--protocol-slot client :bufferName)
                      (let ((model (gmacs--protocol-last-model client)))
                        (ignore-errors
                          (plist-get (plist-get model :buffer) :name))))))
        (gmacs--protocol-set-slot client :buffer nil)
        (gmacs--protocol-set-slot client :model nil)
        (gmacs--protocol-set-slot client :bufferName nil)
        (gmacs--protocol-set-slot client :extractFailed nil)
        (gmacs-protocol-send-error
         client "no-such-buffer"
         (if (stringp name)
             (format "%s was closed in Emacs." name)
           "That buffer was closed in Emacs.")
         (and (stringp name) name) seq)
        (gmacs-protocol-send-buffers client seq)
        t))))

(defun gmacs-protocol-send-model (client buffer &optional seq)
  "Extract BUFFER, send it to CLIENT as a `model' message and return the model.
The model becomes CLIENT's new baseline, so the next render of BUFFER
can be diffed into patch ops.  SEQ echoes the originating message.

When extraction fell back to a generic model the client is also sent an
\"extract-failed\" error.  When BUFFER died during extraction, and it is
the buffer CLIENT is attached to, the client is detached and told so,
and nothing is returned."
  (let* ((extracted (gmacs--protocol-extract buffer))
         (model (car extracted)))
    (if (and (bufferp buffer) (not (buffer-live-p buffer))
             (gmacs--protocol-release-dead client seq))
        nil
      (gmacs--protocol-send
       client
       (list :type "model"
             :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
             :model model))
      (gmacs--protocol-set-slot client :model model)
      (gmacs--protocol-report-failure client buffer (cdr extracted) seq)
      model)))

(defun gmacs-protocol-send-patch (client ops &optional seq)
  "Send OPS to CLIENT as a `patch' message.  Return t.
OPS is a vector of the op plists of API.org section 7.4.  SEQ echoes
the originating message."
  (let ((buffer (gmacs--protocol-attached-buffer client)))
    (gmacs--protocol-send
     client
     (list :type "patch"
           :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
           :buffer (gmacs--protocol-nullable (and buffer (buffer-name buffer)))
           :generatedAt (gmacs--protocol-now)
           ;; Point is not part of the view, so no op can carry it; the
           ;; page needs it to draw the caret after every keystroke.
           :point (if (buffer-live-p buffer)
                      (with-current-buffer buffer (point))
                    :null)
           :ops (gmacs--protocol-vector ops)))))

(defun gmacs--protocol-send-layouts (client &optional restored seq)
  "Send the `layouts' listing to CLIENT.
RESTORED, when non-nil, is the result of `gmacs-layout-restore' and is
included only in reply to `load-layout'.  SEQ echoes the originating
message.  Return t."
  (let ((message
         (list :type "layouts"
               :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
               :layouts (gmacs--protocol-vector
                         (mapcar (lambda (entry)
                                   (list :name (plist-get entry :name)
                                         :savedAt (or (plist-get entry :savedAt) 0)))
                                 (gmacs-layout-list))))))
    (when restored
      (setq message (append message (list :restored restored))))
    (gmacs--protocol-send client message)))

(defun gmacs--protocol-update-client (client buffer &optional seq force-model)
  "Bring CLIENT up to date with BUFFER and return the new model.
Sends a `patch' when a minimal diff against CLIENT's stored model is
available and small enough, and a full `model' otherwise.  With
FORCE-MODEL non-nil a full `model' is always sent.  SEQ echoes the
originating message.  MODEL is returned so one extraction can serve
several clients via `gmacs--protocol-update-clients'."
  (let ((old (gmacs--protocol-last-model client)))
    (if (or force-model (null old))
        (gmacs-protocol-send-model client buffer seq)
      (let* ((extracted (gmacs--protocol-extract buffer))
             (new (car extracted))
             (ops (gmacs-protocol-diff-models old new)))
        (if (and (bufferp buffer) (not (buffer-live-p buffer))
                 (gmacs--protocol-release-dead client seq))
            nil
          (if (null ops)
              ;; Over `gmacs-patch-max-ops', or not diffable: resynchronise.
              (progn
                (gmacs--protocol-send
                 client
                 (list :type "model"
                       :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
                       :model new))
                (gmacs--protocol-set-slot client :model new))
            (gmacs-protocol-send-patch client ops seq)
            (gmacs--protocol-set-slot client :model new))
          (gmacs--protocol-report-failure client buffer (cdr extracted) seq)
          new)))))

(defun gmacs--protocol-update-clients (buffer clients &optional seq)
  "Send BUFFER's current state to CLIENTS, extracting exactly once.
SEQ echoes the originating message.  Return the number of clients
updated."
  (if (null clients)
      0
    (let* ((extracted (gmacs--protocol-extract buffer))
           (new (car extracted))
           (dead (and (bufferp buffer) (not (buffer-live-p buffer))))
           (count 0))
      (dolist (client clients)
        (let* ((old (gmacs--protocol-last-model client))
               (ops (and old (not dead) (gmacs-protocol-diff-models old new))))
          (cond
           ;; The buffer died while it was being read.  What came back
           ;; describes some other buffer and is not sent.
           ((and dead (gmacs--protocol-release-dead client seq))
            (setq count (1+ count)))
           ((and old ops (= (length ops) 0))
            ;; Nothing changed for this client; stay off the wire.
            nil)
           ((and old ops)
            (gmacs-protocol-send-patch client ops seq)
            (gmacs--protocol-set-slot client :model new)
            (setq count (1+ count)))
           (t
            (gmacs--protocol-send
             client
             (list :type "model"
                   :seq (gmacs--protocol-nullable (or seq gmacs--protocol-seq))
                   :model new))
            (gmacs--protocol-set-slot client :model new)
            (setq count (1+ count))))
          (unless dead
            (gmacs--protocol-report-failure client buffer (cdr extracted) seq))))
      count)))


;;; ------------------------------------------------------------------
;;; Buffer listing

(defun gmacs--protocol-listable-buffer-p (buffer)
  "Return non-nil when BUFFER belongs in the `buffers' listing.
Excludes dead buffers, buffers whose name begins with a space (which
covers `gmacs-log''s own \" *gmacs-log*\") and anything matching
`gmacs-hidden-buffer-regexps'."
  (and (buffer-live-p buffer)
       (let ((name (buffer-name buffer)))
         (and (stringp name)
              (not (string-prefix-p " " name))
              (not (seq-some (lambda (regexp)
                               (and (stringp regexp)
                                    (string-match-p regexp name)))
                             gmacs-hidden-buffer-regexps))))))

(defun gmacs-protocol-buffer-list ()
  "Return the list of buffer summaries for the `buffers' message.
Each element is a `gmacs-buffer-summary' plist.  Buffers whose name
begins with a space, the Gmacs log buffer and anything matching
`gmacs-hidden-buffer-regexps' are excluded."
  (delq nil
        (mapcar (lambda (buffer)
                  (and (gmacs--protocol-listable-buffer-p buffer)
                       (let ((result (gmacs-safely
                                      (format "summarising %s" (buffer-name buffer))
                                      (gmacs-buffer-summary buffer))))
                         (and (gmacs-result-ok-p result)
                              (gmacs-result-value result)))))
                (buffer-list))))


;;; ------------------------------------------------------------------
;;; Attach and detach

;; Declared here and not required by name elsewhere: the helper is private
;; to gmacs-core.el, which this file already requires.
(declare-function gmacs--json-sanitize-string "gmacs-core" (string))

(defun gmacs--protocol-get-buffer (name)
  "Return the live buffer the browser means by NAME, or nil.
Normally the buffer called NAME.  A buffer name holding a character JSON
cannot carry (a raw byte, a lone surrogate) reaches the browser with
U+FFFD in its place, see `gmacs-json-encode', and comes back that way;
such a name finds the buffer whose name reads the same once so encoded."
  (and (stringp name)
       (or (get-buffer name)
           (and (string-search "\uFFFD" name)
                (seq-find (lambda (buffer)
                            (equal name (gmacs--json-sanitize-string
                                         (buffer-name buffer))))
                          (buffer-list))))))

(defun gmacs-protocol-attach (client buffer-name)
  "Attach CLIENT to the buffer called BUFFER-NAME and send it a `model'.
Return the model that was sent, or nil when no such buffer exists, in
which case a \"no-such-buffer\" error has been sent instead.  A client
is attached to at most one buffer; attaching replaces any previous
attachment without an explicit `detach'."
  (let ((buffer (gmacs--protocol-get-buffer buffer-name)))
    (if (not (buffer-live-p buffer))
        (progn
          (gmacs-protocol-send-error
           client "no-such-buffer"
           (format "There is no buffer called %s."
                   (if (stringp buffer-name) buffer-name "that"))
           (and (stringp buffer-name) buffer-name))
          nil)
      (gmacs--protocol-set-slot client :buffer buffer)
      (gmacs--protocol-set-slot client :bufferName (buffer-name buffer))
      (gmacs--protocol-set-slot client :extractFailed nil)
      ;; A fresh attachment has no baseline, so the first message is a full
      ;; model rather than a patch against someone else's buffer.
      (gmacs--protocol-set-slot client :model nil)
      (gmacs-protocol-send-model client buffer))))

(defun gmacs-protocol-detach (client)
  "Detach CLIENT from whatever buffer it was attached to.  Return t.
Idempotent, and sends no reply."
  (gmacs--protocol-set-slot client :buffer nil)
  (gmacs--protocol-set-slot client :model nil)
  (gmacs--protocol-set-slot client :bufferName nil)
  (gmacs--protocol-set-slot client :extractFailed nil)
  t)


;;; ------------------------------------------------------------------
;;; Command invocation
;;;
;;; Everything the browser can make Emacs do funnels through
;;; `gmacs--protocol-run-command', which consults the command filter before
;;; anything is executed (DESIGN.org section 9 control 7).

(defun gmacs--protocol-target-buffer (client message)
  "Return the buffer MESSAGE addresses for CLIENT, or nil.
The `buffer' field when it names a live buffer, otherwise CLIENT's
attached buffer."
  (let ((named (plist-get message :buffer)))
    (cond
     ((stringp named) (gmacs--protocol-get-buffer named))
     (t (gmacs--protocol-attached-buffer client)))))

(defun gmacs--protocol-run-command (client buffer command args pos seq)
  "Run COMMAND with ARGS in BUFFER on behalf of CLIENT and reply.
COMMAND is a symbol, ARGS a list, POS an integer or nil, SEQ the
originating message's sequence number.  Consults
`gmacs-server-command-allowed-p' first and refuses with
\"command-denied\" when the filter says no.  On success the client is
brought up to date with a `patch' or a `model'; on failure it receives
a \"command-failed\" error.  Return t when the command ran."
  (cond
   ((not (and command (symbolp command) (fboundp command)))
    (gmacs-protocol-send-error
     client "unknown-command"
     (format "There is no command called %s." (or command "that"))
     (format "%s" command) seq)
    nil)
   ((not (gmacs-server-command-allowed-p command args))
    (gmacs-protocol-send-error
     client "command-denied"
     (format "%s is not allowed from the Gmacs interface."
             (gmacs--protocol-command-label command))
     (symbol-name command) seq)
    nil)
   (t
    (let ((result (gmacs-actions-invoke buffer command args pos)))
      (if (gmacs-result-ok-p result)
          (let ((own (gmacs--protocol-attached-buffer client)))
            ;; Reply to the requester now, about the buffer it is actually
            ;; rendering, and let the render tick carry the same change to
            ;; any other client watching the buffer the command touched.
            (if (buffer-live-p own)
                (gmacs--protocol-update-client client own seq)
              ;; The command killed the buffer the client was looking at,
              ;; as the curated Close Buffer action does.
              (gmacs--protocol-release-dead client seq))
            (gmacs-protocol-notify-change buffer)
            t)
        (let ((err (gmacs-result-error result)))
          (gmacs-protocol-send-error
           client "command-failed"
           (or (plist-get err :message)
               (format "%s did not complete." (gmacs--protocol-command-label command)))
           (symbol-name command) seq)
          nil))))))

(defun gmacs--protocol-command-label (command)
  "Return a human-readable label for COMMAND.
Uses the curated label from `gmacs-actions-describe-command' when one
exists, so Beginner mode never sees a raw symbol."
  (or (ignore-errors (plist-get (gmacs-actions-describe-command command) :label))
      (format "%s" command)))


;;; ------------------------------------------------------------------
;;; Patch computation
;;;
;;; API.org section 7.4.  Pure data: no buffer, no socket, no timer.

(defun gmacs--protocol-shell (node)
  "Return NODE with its children emptied, for a childless comparison.
The result is a fresh plist; NODE is not modified.  A node that has no
children is returned as-is, because a leaf type such as a span has no
container field for `gmacs-node-set-children' to write to."
  (let ((copy (copy-sequence node)))
    (when (> (length (gmacs-node-children node)) 0)
      (gmacs-node-set-children copy (vector)))
    copy))

(defun gmacs--protocol-shallow-equal-p (old new)
  "Return non-nil when OLD and NEW differ only inside their children."
  (equal (gmacs--protocol-shell old) (gmacs--protocol-shell new)))

(defun gmacs--protocol-diff-nodes (old new emit)
  "Diff OLD against NEW, two nodes sharing an id, calling EMIT on each op.
EMIT is a function of one argument, the op plist."
  (unless (equal old new)
    (cond
     ;; The node's own fields changed: replace the whole subtree.  The
     ;; browser preserves the parent's child order, so nothing above moves.
     ((not (gmacs--protocol-shallow-equal-p old new))
      (funcall emit (list :op "replace" :id (gmacs-node-id new) :node new)))
     (t
      (let* ((old-kids (append (gmacs-node-children old) nil))
             (new-kids (append (gmacs-node-children new) nil))
             (old-ids (mapcar #'gmacs-node-id old-kids))
             (new-ids (mapcar #'gmacs-node-id new-kids))
             (old-set (let ((h (make-hash-table :test 'equal)))
                        (dolist (id old-ids) (puthash id t h)) h))
             (new-set (let ((h (make-hash-table :test 'equal)))
                        (dolist (id new-ids) (puthash id t h)) h))
             (old-kept (seq-filter (lambda (id) (gethash id new-set)) old-ids))
             (new-kept (seq-filter (lambda (id) (gethash id old-set)) new-ids)))
        (if (not (equal old-kept new-kept))
            ;; The surviving children were reordered.  There is no `move' op,
            ;; and expressing a reorder as remove-plus-insert would destroy
            ;; the subtrees the browser is trying to preserve, so replace the
            ;; parent once and let it re-render.
            (funcall emit (list :op "replace" :id (gmacs-node-id new) :node new))
          ;; Removals first, as the browser applies them.
          (dolist (id old-ids)
            (unless (gethash id new-set)
              (funcall emit (list :op "remove" :id id))))
          ;; Then insertions, by their index in the final child list.  The
          ;; browser applies inserts in ascending index after every remove,
          ;; so a left-to-right scan of NEW-IDS produces exactly NEW-IDS.
          (let ((index 0))
            (dolist (child new-kids)
              (let ((id (gmacs-node-id child)))
                (unless (gethash id old-set)
                  (funcall emit (list :op "insert"
                                      :id id
                                      :parent (gmacs-node-id new)
                                      :index index
                                      :node child))))
              (setq index (1+ index))))
          ;; Then the children present on both sides, recursively, so the
          ;; deepest differing node is the one that gets replaced.
          (let ((by-id (make-hash-table :test 'equal)))
            (dolist (child old-kids) (puthash (gmacs-node-id child) child by-id))
            (dolist (child new-kids)
              (let ((previous (gethash (gmacs-node-id child) by-id)))
                (when previous
                  (gmacs--protocol-diff-nodes previous child emit)))))))))))

(defun gmacs-protocol-diff-models (old new)
  "Return the minimal vector of patch ops turning model OLD into model NEW.
Ops are the plists of API.org section 7.4, keyed by node id: `remove'
for an id that left its parent, `insert' for one that joined it, and
`replace' for a node whose own fields changed.  A node is not replaced
when the only difference lies inside a descendant that is itself being
replaced, so a one-character edit yields one op rather than a chain of
ancestors.

Return nil, and not an empty vector, when either model is missing or
when the op count would exceed `gmacs-patch-max-ops'; the caller then
sends a full `model' instead.  An empty vector means the two models are
identical."
  (let ((old-view (and old (gmacs-model-view old)))
        (new-view (and new (gmacs-model-view new))))
    (cond
     ((or (null old-view) (null new-view)) nil)
     ((not (equal (gmacs-node-id old-view) (gmacs-node-id new-view)))
      ;; Different roots cannot be reconciled by id; resynchronise.
      nil)
     (t
      (catch 'gmacs--protocol-too-many
        (let ((ops nil)
              (count 0)
              (limit (or (bound-and-true-p gmacs-patch-max-ops) 200)))
          (gmacs--protocol-diff-nodes
           old-view new-view
           (lambda (op)
             (setq count (1+ count))
             (when (> count limit)
               (throw 'gmacs--protocol-too-many nil))
             (push op ops)))
          (vconcat (nreverse ops))))))))

(defun gmacs--protocol-replace-child (root id node)
  "Replace the child of ROOT's tree whose id is ID with NODE.
Return the possibly new root."
  (if (equal (gmacs-node-id root) id)
      node
    (let ((parent (gmacs-node-parent root id)))
      (when parent
        (gmacs-node-set-children
         parent
         (vconcat (mapcar (lambda (child)
                            (if (equal (gmacs-node-id child) id) node child))
                          (append (gmacs-node-children parent) nil)))))
      root)))

(defun gmacs--protocol-remove-node (root id)
  "Remove the node whose id is ID from ROOT's tree.  Return ROOT."
  (let ((parent (gmacs-node-parent root id)))
    (when parent
      (gmacs-node-set-children
       parent
       (vconcat (seq-remove (lambda (child) (equal (gmacs-node-id child) id))
                            (append (gmacs-node-children parent) nil)))))
    root))

(defun gmacs--protocol-insert-node (root parent-id index node)
  "Insert NODE among the children of PARENT-ID in ROOT's tree at INDEX.
Return ROOT."
  (let ((parent (if (equal (gmacs-node-id root) parent-id)
                    root
                  (gmacs-node-find root parent-id))))
    (when parent
      (let* ((kids (append (gmacs-node-children parent) nil))
             (at (min (max 0 (or index 0)) (length kids))))
        (gmacs-node-set-children
         parent
         (vconcat (seq-take kids at) (list node) (seq-drop kids at)))))
    root))

(defun gmacs-protocol-apply-ops (model ops)
  "Return a copy of MODEL with OPS applied, in the order the browser uses.
Every `remove' is applied first, then every `insert' in ascending
`index', then every `replace'.  This is the elisp mirror of the
browser's patch application, so the ordering rule of API.org section
7.4 is testable without a browser.  MODEL is not modified."
  (let* ((copy (copy-tree model t))
         (root (gmacs-model-view copy))
         (list-ops (append ops nil))
         (removes (seq-filter (lambda (op) (equal (plist-get op :op) "remove")) list-ops))
         (inserts (sort (seq-filter (lambda (op) (equal (plist-get op :op) "insert")) list-ops)
                        (lambda (a b) (< (or (plist-get a :index) 0)
                                         (or (plist-get b :index) 0)))))
         (replaces (seq-filter (lambda (op) (equal (plist-get op :op) "replace")) list-ops)))
    (dolist (op removes)
      (setq root (gmacs--protocol-remove-node root (plist-get op :id))))
    (dolist (op inserts)
      (setq root (gmacs--protocol-insert-node root
                                              (plist-get op :parent)
                                              (plist-get op :index)
                                              (plist-get op :node))))
    (dolist (op replaces)
      (setq root (gmacs--protocol-replace-child root
                                                (plist-get op :id)
                                                (plist-get op :node))))
    (plist-put copy :view root)
    copy))


;;; ------------------------------------------------------------------
;;; The dispatch table

(defvar gmacs--protocol-handlers nil
  "Alist of (TYPE . FUNCTION) for every message type this daemon accepts.")

(defun gmacs-protocol-register-handler (type fn)
  "Register FN as the handler for client message TYPE.  Return TYPE.
TYPE is a string, FN a function of two arguments, CLIENT and MESSAGE.
Any existing handler for TYPE is replaced, which is how
`gmacs-layout.el', `gmacs-export.el' and `gmacs-session.el' add their
message types without this file having to know about them."
  (unless (stringp type) (gmacs-error "Message type must be a string: %S" type))
  (unless (functionp fn) (gmacs-error "Handler for %s must be a function" type))
  (let ((cell (assoc type gmacs--protocol-handlers)))
    (if cell
        (setcdr cell fn)
      (push (cons type fn) gmacs--protocol-handlers)))
  type)

(defun gmacs-protocol-handlers ()
  "Return the alist of (TYPE . FUNCTION) message handlers."
  (copy-sequence gmacs--protocol-handlers))

(defconst gmacs--protocol-error-codes
  '("bad-token" "bad-origin" "bad-host" "bad-peer" "schema-mismatch"
    "not-authenticated" "unknown-type" "unknown-setting" "no-such-buffer"
    "no-such-layout" "unbound-key" "unknown-command" "command-denied"
    "command-failed" "advanced-only" "extract-failed" "export-failed"
    "internal")
  "The complete error-code list of API.org section 9.4.")

(defun gmacs--protocol-wire-code (code)
  "Return CODE when API.org section 9.4 lists it, else \"internal\".
`gmacs-safely' reports a `gmacs-error' with the code \"gmacs-error\",
which is for callers inside Emacs; on the wire the list is closed and
\"internal\" is its entry for anything else."
  (if (member code gmacs--protocol-error-codes) code "internal"))

(defun gmacs--protocol-message-seq (message)
  "Return MESSAGE's `seq' as an integer, or `:null'."
  (let ((seq (plist-get message :seq)))
    (if (integerp seq) seq :null)))

(defun gmacs-protocol-handle (client message)
  "Dispatch MESSAGE from CLIENT.  Return nil.
MESSAGE is a decoded plist; a raw JSON string is accepted and decoded.
All effects are sends.  This function never signals: the handler runs
inside `gmacs-safely' and a failure becomes one `error' message to the
browser plus a log line, so a Gmacs bug can never wedge the daemon."
  (condition-case outer
      (let* ((message (if (stringp message)
                          (let ((parsed (gmacs-safely "decoding a client message"
                                                      (gmacs-json-decode message))))
                            (and (gmacs-result-ok-p parsed)
                                 (gmacs-result-value parsed)))
                        message))
             ;; Valid JSON need not be an object: an array decodes to a
             ;; vector and a scalar to itself.  Neither has a type or a seq,
             ;; and `plist-get' on one would signal.
             (object (listp message))
             (type (and object (plist-get message :type)))
             (gmacs--protocol-seq (if object
                                      (gmacs--protocol-message-seq message)
                                    :null)))
        (cond
         ((null message)
          (gmacs-log 'warn "Discarding an unparseable client message")
          nil)
         ;; API.org section 6.3: before a successful `hello' the only
         ;; acceptable message is `hello'.  Anything else, a message with no
         ;; type included, is closed with no reply, so an unauthenticated
         ;; peer learns nothing.
         ((and (not (gmacs--protocol-authenticated-p client))
               (not (equal type "hello")))
          (gmacs-log 'warn "not-authenticated: closing a client that sent %s first"
                     (if (stringp type) type "a message with no type"))
          (ignore-errors (gmacs-server-close-client client "not-authenticated"))
          (gmacs--protocol-forget client)
          nil)
         ((not (stringp type))
          (gmacs-protocol-send-error
           client "unknown-type" "That message had no type." nil)
          nil)
         (t
          (let ((handler (cdr (assoc type gmacs--protocol-handlers))))
            (if (null handler)
                (progn
                  (gmacs-protocol-send-error
                   client "unknown-type"
                   "This version of Gmacs does not understand that request."
                   type)
                  nil)
              (let ((result (gmacs-safely (format "handling %s" type)
                                          (funcall handler client message))))
                (unless (gmacs-result-ok-p result)
                  (let ((err (gmacs-result-error result)))
                    (gmacs-protocol-send-error
                     client
                     (gmacs--protocol-wire-code (plist-get err :code))
                     (or (plist-get err :message) "Something went wrong.")
                     (or (plist-get err :detail) type))))
                nil))))))
    (error
     ;; Last line of defence.  Reaching here means a sender itself failed.
     (ignore-errors
       (gmacs-log 'error "gmacs-protocol-handle failed: %s"
                  (error-message-string outer)))
     nil)))


;;; ------------------------------------------------------------------
;;; Handlers: the handshake

(defun gmacs--protocol-handle-hello (client message)
  "Handle a `hello' from CLIENT.
Validates the session token and the schema version, then answers with
`ready', `settings' and `buffers', in that order."
  (let ((token (plist-get message :token))
        (schema (plist-get message :schemaVersion))
        (seq (gmacs--protocol-message-seq message)))
    (cond
     ;; Token first.  A wrong token gets exactly one error and then the
     ;; connection goes away (API.org section 6.3).
     ((not (and (stringp token) (gmacs-server-token-valid-p token)))
      (gmacs-log 'warn "Rejecting a websocket: bad or missing session token")
      (gmacs--protocol-refuse
       client "bad-token"
       "This page is not authorised to talk to Emacs.  Run M-x gmacs-open to get a fresh link."
       nil seq))
     ((and schema (not (eq schema :null))
           (not (equal schema gmacs-protocol-schema-version)))
      (gmacs--protocol-refuse
       client "schema-mismatch"
       "This page was built for a different version of Gmacs.  Reload it."
       (format "client schemaVersion %s, daemon %s"
               schema gmacs-protocol-schema-version)
       seq))
     (t
      (gmacs--protocol-set-slot client :authenticated t)
      (gmacs--protocol-set-slot
       client :client
       (let ((name (plist-get message :client)))
         (if (stringp name) name "unknown")))
      (gmacs-log 'info "Websocket authenticated (client %s)"
                 (gmacs--protocol-slot client :client))
      (gmacs-protocol-send-ready client seq)
      (gmacs-protocol-send-settings client seq)
      (gmacs-protocol-send-buffers client seq)
      t))))


;;; ------------------------------------------------------------------
;;; Handlers: buffers and views

(defun gmacs--protocol-handle-attach (client message)
  "Handle an `attach' from CLIENT by attaching it to MESSAGE's buffer."
  (gmacs-protocol-attach client (plist-get message :buffer)))

(defun gmacs--protocol-handle-detach (client _message)
  "Handle a `detach' from CLIENT.  No reply."
  (gmacs-protocol-detach client))

(defun gmacs--protocol-handle-list-buffers (client message)
  "Handle a `list-buffers' from CLIENT by sending the `buffers' listing.
MESSAGE supplies the sequence number to echo."
  (gmacs-protocol-send-buffers client (gmacs--protocol-message-seq message)))

(defun gmacs--protocol-handle-set-extractor (client message)
  "Handle a `set-extractor' from CLIENT.
Sets the buffer-local `gmacs-buffer-extractor' override and re-extracts.
An `extractor' of null clears the override."
  (let* ((seq (gmacs--protocol-message-seq message))
         (name (plist-get message :buffer))
         (buffer (gmacs--protocol-get-buffer name))
         (raw (plist-get message :extractor))
         (symbol (and (stringp raw) (intern raw))))
    (if (not (buffer-live-p buffer))
        (gmacs-protocol-send-error
         client "no-such-buffer"
         (format "There is no buffer called %s." (if (stringp name) name "that"))
         (and (stringp name) name) seq)
      (when (and symbol (null (gmacs-extractor-get symbol)))
        ;; API.org section 5.5: an unregistered name is a warning, not an
        ;; error, because the user may have uninstalled the package.
        (gmacs-log 'warn "set-extractor names an unregistered extractor: %s" symbol))
      (with-current-buffer buffer
        (setq-local gmacs-buffer-extractor symbol))
      (gmacs--protocol-set-slot client :buffer buffer)
      (gmacs--protocol-set-slot client :bufferName (buffer-name buffer))
      (gmacs--protocol-set-slot client :extractFailed nil)
      (gmacs--protocol-set-slot client :model nil)
      (gmacs-protocol-send-model client buffer seq)
      t)))


;;; ------------------------------------------------------------------
;;; Handlers: commands

(defun gmacs--protocol-handle-invoke (client message)
  "Handle an `invoke' from CLIENT by running MESSAGE's command."
  (let* ((seq (gmacs--protocol-message-seq message))
         (name (plist-get message :command))
         (buffer (gmacs--protocol-target-buffer client message))
         (args (append (gmacs--protocol-plain
                        (gmacs--protocol-vector (plist-get message :args)))
                       nil))
         (pos (gmacs--protocol-integer (plist-get message :pos)))
         (symbol (and (stringp name) (intern-soft name))))
    (cond
     ((not (stringp name))
      (gmacs-protocol-send-error
       client "unknown-command" "That action named no command." nil seq))
     ((not (buffer-live-p buffer))
      (gmacs-protocol-send-error
       client "no-such-buffer"
       (format "There is no buffer called %s."
               (let ((named (plist-get message :buffer)))
                 (if (stringp named) named "that")))
       (let ((named (plist-get message :buffer)))
         (and (stringp named) named))
       seq))
     ((not (and symbol (fboundp symbol)))
      ;; Said here, with the name the browser sent: `intern-soft' gives nil
      ;; for a name Emacs has never seen, and nil names nothing.
      (gmacs-protocol-send-error
       client "unknown-command"
       (format "There is no command called %s." name) name seq))
     (t
      (gmacs--protocol-run-command client buffer symbol args pos seq)))))

(defun gmacs--protocol-handle-key (client message)
  "Handle a `key' from CLIENT.
Resolves MESSAGE's key sequence with `key-binding' in the target buffer
at the target position, then runs it down the same path as `invoke'."
  (let* ((seq (gmacs--protocol-message-seq message))
         (keys (plist-get message :keys))
         (buffer (gmacs--protocol-target-buffer client message))
         (pos (gmacs--protocol-integer (plist-get message :pos))))
    (cond
     ((not (stringp keys))
      (gmacs-protocol-send-error
       client "unbound-key" "That keystroke was empty." nil seq))
     ((not (buffer-live-p buffer))
      (gmacs-protocol-send-error
       client "no-such-buffer"
       "That keystroke was sent to a buffer that no longer exists."
       (let ((named (plist-get message :buffer)))
         (and (stringp named) named))
       seq))
     (t
      (let* ((sequence (condition-case nil (kbd keys) (error nil)))
             (binding (and sequence
                           (with-current-buffer buffer
                             (save-excursion
                               (when (integerp pos)
                                 (goto-char (max (point-min)
                                                 (min (point-max) pos))))
                               (key-binding sequence t))))))
        (cond
         ((null sequence)
          (gmacs-protocol-send-error
           client "unbound-key"
           (format "%s is not a keystroke Emacs understands." keys) keys seq))
         ((or (null binding) (keymapp binding))
          (gmacs-protocol-send-error
           client "unbound-key"
           (format "%s does nothing in %s." keys (buffer-name buffer))
           keys seq))
         ((and (symbolp binding) (commandp binding))
          ;; `self-insert-command' and its relatives insert
          ;; `last-command-event', so the command must see the key that
          ;; was pressed, as it would from the keyboard.
          (let ((last-command-event (aref sequence (1- (length sequence)))))
            (gmacs--protocol-run-command client buffer binding nil pos seq)))
         ((commandp binding)
          ;; An anonymous command (a lambda or a closure in a keymap) cannot
          ;; be named to the filter, so it cannot be allowed through it.
          (gmacs-protocol-send-error
           client "command-denied"
           (format "%s is bound to an anonymous command, which Gmacs will not run."
                   keys)
           keys seq))
         (t
          (gmacs-protocol-send-error
           client "unbound-key"
           (format "%s is not bound to a command in %s." keys (buffer-name buffer))
           keys seq))))))))

(defun gmacs--protocol-handle-eval (client message)
  "Handle an `eval' from CLIENT, the Advanced-mode elisp evaluator.
Refused outright in Beginner mode, where the form is never even read,
and otherwise passed through `gmacs-server-command-allowed-p' with the
symbol `eval' and the form string as its single argument.

The mode check decides which surfaces the page offers; it is not a
restriction on what an authenticated client can do.  `invoke' runs any
command in either mode, `load-file' and `shell-command' included, and
the same client can switch modes with `set-setting'.  This is the user's
editor, not a sandbox (DESIGN.org section 9 control 7).  A user who
wants to deny evaluation must write a `gmacs-command-filter-functions'
entry that covers those commands as well as `eval'."
  (let ((seq (gmacs--protocol-message-seq message))
        (form-string (plist-get message :form)))
    (cond
     ((not (gmacs-settings-advanced-p))
      (gmacs-protocol-send-error
       client "advanced-only"
       "The elisp scratchpad is only available in Advanced mode."
       nil seq))
     ((not (stringp form-string))
      (gmacs-protocol-send-error
       client "advanced-only" "There was nothing to evaluate." nil seq))
     ((not (gmacs-server-command-allowed-p 'eval (list form-string)))
      (gmacs-protocol-send-error
       client "command-denied"
       "Evaluating elisp is not allowed from the Gmacs interface." nil seq))
     (t
      (let ((output-buffer (generate-new-buffer " *gmacs-eval-output*")))
        (unwind-protect
            (condition-case err
                (let* ((form (car (read-from-string form-string)))
                       (value (let ((standard-output output-buffer))
                                (eval form t))))
                  (gmacs--protocol-send
                   client
                   (list :type "eval-result"
                         :seq (gmacs--protocol-nullable seq)
                         :value (prin1-to-string value)
                         :output (with-current-buffer output-buffer
                                   (buffer-string)))))
              (error
               (gmacs-protocol-send-error
                client "command-failed"
                (error-message-string err) form-string seq)))
          (kill-buffer output-buffer)))
      t))))


;;; ------------------------------------------------------------------
;;; Handlers: settings

(defun gmacs--protocol-setting-entry (name)
  "Return the `gmacs-settings-schema' entry for NAME, a symbol, or nil."
  (seq-find (lambda (entry) (eq (plist-get entry :name) name))
            (gmacs-settings-schema)))

(defun gmacs--protocol-numeric-string-p (string)
  "Return non-nil when the whole of STRING is one decimal number.
An optional sign, digits with an optional fraction, an optional
exponent, and nothing else but surrounding blanks."
  (string-match-p
   (concat "\\`[ \t]*[-+]?"
           "\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)"
           "\\(?:[eE][-+]?[0-9]+\\)?[ \t]*\\'")
   string))

(defun gmacs--protocol-coerce-setting (entry value)
  "Coerce the decoded JSON VALUE into the elisp type ENTRY declares.
ENTRY is a `gmacs-settings-schema' plist."
  (let ((type (format "%s" (plist-get entry :type)))
        (plain (gmacs--protocol-plain value)))
    (cond
     ((member type '("boolean" "toggle"))
      (and (gmacs--protocol-truthy-p value) t))
     ((member type '("choice" "symbol" "radio"))
      (cond ((symbolp plain) plain)
            ((stringp plain) (intern plain))
            (t plain)))
     ((member type '("number" "integer" "float"))
      ;; Only text that is a number, whole, becomes one.  `string-to-number'
      ;; reads "many" and "" as 0 and "12 monkeys" as 12; those are passed
      ;; on as the strings they are, and `gmacs-settings-save' refuses them.
      (if (and (stringp plain) (gmacs--protocol-numeric-string-p plain))
          (string-to-number plain)
        plain))
     ((member type '("list" "set" "repeat" "alist"))
      (if (vectorp plain) (append plain nil) plain))
     (t plain))))

(defun gmacs--protocol-handle-set-setting (client message)
  "Handle a `set-setting' from CLIENT.
The name must be in `gmacs-settings-schema'; anything else is refused
with \"unknown-setting\".  The new value is persisted through
`gmacs-settings-save', which let-binds `custom-file', and the resulting
`settings' message goes to every client, because two browsers looking at
the same daemon must agree."
  (let* ((seq (gmacs--protocol-message-seq message))
         (name (plist-get message :name))
         (symbol (and (stringp name) (intern-soft name)))
         (entry (and symbol (gmacs--protocol-setting-entry symbol))))
    (if (null entry)
        (gmacs-protocol-send-error
         client "unknown-setting"
         (format "%s is not a setting Gmacs can change."
                 (if (stringp name) name "That"))
         (and (stringp name) name) seq)
      (gmacs-settings-save
       symbol (gmacs--protocol-coerce-setting entry (plist-get message :value)))
      (dolist (peer (gmacs-server-clients))
        (gmacs-protocol-send-settings
         peer
         (if (eq (gmacs--protocol-client-key peer)
                 (gmacs--protocol-client-key client))
             seq
           :null)))
      t)))


;;; ------------------------------------------------------------------
;;; Handlers: layouts, export and sessions

(defun gmacs--protocol-handle-save-layout (client message)
  "Handle a `save-layout' from CLIENT.
The `layout' field is opaque here and is handed to `gmacs-layout-save'
unchanged.  Replies with the `layouts' listing."
  (let ((seq (gmacs--protocol-message-seq message))
        (name (plist-get message :name))
        (layout (plist-get message :layout)))
    (unless (stringp name) (gmacs-error "save-layout needs a name"))
    (gmacs-layout-save name layout)
    (gmacs--protocol-send-layouts client nil seq)))

(defun gmacs--protocol-handle-list-layouts (client message)
  "Handle a `list-layouts' from CLIENT.  MESSAGE supplies the seq to echo."
  (gmacs--protocol-send-layouts client nil (gmacs--protocol-message-seq message)))

(defun gmacs--protocol-handle-load-layout (client message)
  "Handle a `load-layout' from CLIENT.
Replies with `layouts' carrying a `restored' report in which an entry
that could not be restored is marked missing rather than omitted."
  (let* ((seq (gmacs--protocol-message-seq message))
         (name (plist-get message :name))
         (layout (and (stringp name) (gmacs-layout-load name))))
    (if (null layout)
        (gmacs-protocol-send-error
         client "no-such-layout"
         (format "There is no saved layout called %s."
                 (if (stringp name) name "that"))
         (and (stringp name) name) seq)
      (gmacs--protocol-send-layouts client (gmacs-layout-restore layout) seq))))

(defun gmacs--protocol-handle-delete-layout (client message)
  "Handle a `delete-layout' from CLIENT.  Replies with `layouts'."
  (let* ((seq (gmacs--protocol-message-seq message))
         (name (plist-get message :name)))
    (if (not (and (stringp name) (gmacs-layout-delete name)))
        (gmacs-protocol-send-error
         client "no-such-layout"
         (format "There is no saved layout called %s."
                 (if (stringp name) name "that"))
         (and (stringp name) name) seq)
      (gmacs--protocol-send-layouts client nil seq))))

(defun gmacs--protocol-handle-export (client message)
  "Handle an `export' from CLIENT.
Replies with `exported' carrying the path Gmacs wrote; the file itself
is never served over HTTP."
  (let* ((seq (gmacs--protocol-message-seq message))
         (name (plist-get message :buffer))
         (buffer (if (stringp name) (gmacs--protocol-get-buffer name)
                   (gmacs--protocol-attached-buffer client)))
         (format-id (plist-get message :format)))
    (cond
     ((not (buffer-live-p buffer))
      (gmacs-protocol-send-error
       client "no-such-buffer"
       (format "There is no buffer called %s." (if (stringp name) name "that"))
       (and (stringp name) name) seq))
     ((not (stringp format-id))
      (gmacs-protocol-send-error
       client "export-failed" "No export format was chosen." nil seq))
     (t
      (let ((result (gmacs-export-buffer buffer format-id)))
        (if (gmacs-result-ok-p result)
            (let ((value (gmacs-result-value result)))
              (gmacs--protocol-send
               client
               (list :type "exported"
                     :seq (gmacs--protocol-nullable seq)
                     :path (plist-get value :path)
                     :format (plist-get value :format)
                     :bytes (or (plist-get value :bytes) 0))))
          (gmacs-protocol-send-error
           client "export-failed"
           (or (plist-get (gmacs-result-error result) :message)
               "That buffer could not be exported.")
           format-id seq)))))))

(defun gmacs--protocol-handle-list-sessions (client message)
  "Handle a `list-sessions' from CLIENT.
Answers with an empty list when `gmacs-session.el' is not loaded, since
that module sits outside this one's dependencies and may legitimately
re-register this handler with a richer one."
  (let ((seq (gmacs--protocol-message-seq message))
        (entries (and (fboundp 'gmacs-session-list) (gmacs-session-list))))
    (gmacs--protocol-send
     client
     (list :type "sessions"
           :seq (gmacs--protocol-nullable seq)
           :sessions
           (gmacs--protocol-vector
            (mapcar (lambda (entry)
                      (list :daemon (or (plist-get entry :daemon) "0")
                            :httpPort (or (plist-get entry :httpPort) 0)
                            :wsPort (or (plist-get entry :wsPort) 0)
                            :pid (or (plist-get entry :pid) 0)
                            :url (gmacs--protocol-nullable (plist-get entry :url))
                            :live (gmacs--protocol-bool (plist-get entry :live))
                            :self (gmacs--protocol-bool (plist-get entry :self))))
                    entries))))))

(defun gmacs--protocol-handle-ping (client message)
  "Handle a `ping' from CLIENT by replying with `pong'."
  (gmacs--protocol-send
   client
   (list :type "pong"
         :seq (gmacs--protocol-nullable (gmacs--protocol-message-seq message))
         :generatedAt (gmacs--protocol-now))))


;;; ------------------------------------------------------------------
;;; Render triggers

(defvar gmacs--protocol-dirty-buffers nil
  "List of buffers changed since the last render tick.")

(defvar gmacs--protocol-buffers-dirty nil
  "Non-nil when the buffer listing needs to be pushed again.")

(defvar gmacs--protocol-render-timer nil
  "The idle timer that coalesces renders, or nil.")

(defvar gmacs--protocol-hooks-installed nil
  "Non-nil when `gmacs-protocol-install-hooks' has run.")

(defvar gmacs--protocol-rendering nil
  "Non-nil while a render tick is running, to break re-entry.")

(defun gmacs-protocol-notify-change (buffer)
  "Mark BUFFER dirty and schedule one coalesced render.  Return nil.
Cheap enough for `after-change-functions': it does nothing at all
unless some authenticated client is attached to BUFFER."
  (when (and (not gmacs--protocol-rendering)
             (buffer-live-p buffer)
             (gmacs--protocol-clients-attached-to buffer))
    (unless (memq buffer gmacs--protocol-dirty-buffers)
      (push buffer gmacs--protocol-dirty-buffers))
    (gmacs--protocol-schedule))
  nil)

(defun gmacs--protocol-schedule ()
  "Ensure a render tick is pending."
  (unless (and gmacs--protocol-render-timer
               (memq gmacs--protocol-render-timer timer-idle-list))
    (setq gmacs--protocol-render-timer
          (run-with-idle-timer (or (bound-and-true-p gmacs-render-idle) 0.08)
                               nil #'gmacs-protocol-render-dirty))))

(defun gmacs-protocol-render-dirty ()
  "Render every dirty buffer once and push the result to its clients.
Returns the number of clients updated.  One extraction per dirty buffer
per tick, however many clients are attached.  Never signals: this runs
from an idle timer."
  (setq gmacs--protocol-render-timer nil)
  (let ((count 0))
    (condition-case err
        (let ((gmacs--protocol-rendering t)
              (buffers (prog1 gmacs--protocol-dirty-buffers
                         (setq gmacs--protocol-dirty-buffers nil)))
              (listing-dirty (prog1 gmacs--protocol-buffers-dirty
                               (setq gmacs--protocol-buffers-dirty nil))))
          (gmacs--protocol-prune-state)
          ;; A killed buffer is never in the dirty list for long and has no
          ;; clients by `gmacs--protocol-clients-attached-to', so the clients
          ;; still holding one are found from their own side.
          (dolist (client (copy-sequence (ignore-errors (gmacs-server-clients))))
            (when (ignore-errors (gmacs--protocol-release-dead client :null))
              (setq count (1+ count))))
          (dolist (buffer buffers)
            (when (buffer-live-p buffer)
              (let ((clients (gmacs--protocol-clients-attached-to buffer)))
                (when clients
                  (let ((result (gmacs-safely
                                 (format "rendering %s" (buffer-name buffer))
                                 (gmacs--protocol-update-clients buffer clients :null))))
                    (if (gmacs-result-ok-p result)
                        (setq count (+ count (or (gmacs-result-value result) 0)))
                      (dolist (client clients)
                        (gmacs-protocol-send-error
                         client "extract-failed"
                         (or (plist-get (gmacs-result-error result) :message)
                             "Emacs could not render that buffer.")
                         (buffer-name buffer) :null))))))))
          (when listing-dirty
            (dolist (client (gmacs-server-clients))
              (ignore-errors (gmacs-protocol-send-buffers client :null)))))
      (error
       (ignore-errors
         (gmacs-log 'error "gmacs-protocol-render-dirty failed: %s"
                    (error-message-string err)))))
    count))

(defun gmacs--protocol-cancel-render ()
  "Cancel the pending render tick and forget what was dirty.  Return nil.
Run by `gmacs-server-stop' through `gmacs--server-stop-functions': a render
timer that outlived the server would fire into a transport with no clients,
and is exactly the leak API.org section 7.5 forbids.  The change hooks are
left alone; with no client attached they schedule nothing."
  (ignore-errors
    (when (timerp gmacs--protocol-render-timer)
      (cancel-timer gmacs--protocol-render-timer)))
  ;; Belt and braces: a timer the variable lost track of is still ours.
  (ignore-errors
    (dolist (timer (append timer-idle-list timer-list))
      (when (eq (timer--function timer) #'gmacs-protocol-render-dirty)
        (cancel-timer timer))))
  (setq gmacs--protocol-render-timer nil)
  (setq gmacs--protocol-dirty-buffers nil)
  (setq gmacs--protocol-buffers-dirty nil)
  nil)

(defvar gmacs--server-stop-functions)
(add-hook 'gmacs--server-stop-functions #'gmacs--protocol-cancel-render)

(defun gmacs--protocol-after-change (_beg _end _len)
  "Mark the current buffer dirty.  For `after-change-functions'."
  (ignore-errors (gmacs-protocol-notify-change (current-buffer)))
  nil)

(defun gmacs--protocol-post-command ()
  "Mark the current buffer dirty.  For `post-command-hook'.
Point motion changes nothing in the text but does change the model's
`:point' and the extracted region, so a render is still due."
  (ignore-errors (gmacs-protocol-notify-change (current-buffer)))
  nil)

(defun gmacs--protocol-buffer-list-update ()
  "Mark the buffer listing dirty.  For `buffer-list-update-hook'."
  (ignore-errors
    (when (gmacs-server-clients)
      (setq gmacs--protocol-buffers-dirty t)
      (gmacs--protocol-schedule)))
  nil)

(defun gmacs-protocol-install-hooks ()
  "Install the change hooks that drive rendering.  Return t.
Idempotent.  `gmacs-protocol-remove-hooks' undoes it exactly."
  (unless gmacs--protocol-hooks-installed
    (add-hook 'after-change-functions #'gmacs--protocol-after-change)
    (add-hook 'post-command-hook #'gmacs--protocol-post-command)
    (add-hook 'buffer-list-update-hook #'gmacs--protocol-buffer-list-update)
    (setq gmacs--protocol-hooks-installed t))
  t)

(defun gmacs-protocol-remove-hooks ()
  "Remove the change hooks, cancel the render timer and forget all state.
Return t.  Every step is individually guarded, so a broken state still
tears down completely: a surviving hook or timer is the one failure the
user cannot recover from without restarting the daemon."
  (ignore-errors (remove-hook 'after-change-functions #'gmacs--protocol-after-change))
  (ignore-errors (remove-hook 'post-command-hook #'gmacs--protocol-post-command))
  (ignore-errors (remove-hook 'buffer-list-update-hook #'gmacs--protocol-buffer-list-update))
  (ignore-errors
    (when (timerp gmacs--protocol-render-timer)
      (cancel-timer gmacs--protocol-render-timer)))
  (setq gmacs--protocol-render-timer nil)
  (setq gmacs--protocol-dirty-buffers nil)
  (setq gmacs--protocol-buffers-dirty nil)
  (setq gmacs--protocol-hooks-installed nil)
  (ignore-errors (gmacs--protocol-reset-state))
  t)


;;; ------------------------------------------------------------------
;;; The default dispatch table

(gmacs-protocol-register-handler "hello"         #'gmacs--protocol-handle-hello)
(gmacs-protocol-register-handler "attach"        #'gmacs--protocol-handle-attach)
(gmacs-protocol-register-handler "detach"        #'gmacs--protocol-handle-detach)
(gmacs-protocol-register-handler "list-buffers"  #'gmacs--protocol-handle-list-buffers)
(gmacs-protocol-register-handler "invoke"        #'gmacs--protocol-handle-invoke)
(gmacs-protocol-register-handler "key"           #'gmacs--protocol-handle-key)
(gmacs-protocol-register-handler "set-setting"   #'gmacs--protocol-handle-set-setting)
(gmacs-protocol-register-handler "save-layout"   #'gmacs--protocol-handle-save-layout)
(gmacs-protocol-register-handler "export"        #'gmacs--protocol-handle-export)
(gmacs-protocol-register-handler "list-layouts"  #'gmacs--protocol-handle-list-layouts)
(gmacs-protocol-register-handler "load-layout"   #'gmacs--protocol-handle-load-layout)
(gmacs-protocol-register-handler "delete-layout" #'gmacs--protocol-handle-delete-layout)
(gmacs-protocol-register-handler "list-sessions" #'gmacs--protocol-handle-list-sessions)
(gmacs-protocol-register-handler "set-extractor" #'gmacs--protocol-handle-set-extractor)
(gmacs-protocol-register-handler "eval"          #'gmacs--protocol-handle-eval)
(gmacs-protocol-register-handler "ping"          #'gmacs--protocol-handle-ping)

(provide 'gmacs-protocol)

;;; gmacs-protocol.el ends here
