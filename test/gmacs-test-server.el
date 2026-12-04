;;; gmacs-test-server.el --- Tests for gmacs-server.el, the transport  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 7 row `feat/server': token accept and reject, Host
;; and Origin rejection, no leaked listeners.  I1 and I3 themselves live in
;; gmacs-test-invariants.el; this file adds the server-side halves they
;; rely on: both listeners report 127.0.0.1, and /gmacs.css and /gmacs.js
;; reach the browser byte for byte as they sit on disk, which is what makes
;; a green static I3 scan mean anything.
;;
;; Coverage is API.org section 6 in full:
;;
;;   6.1  ports, `gmacs-server-local-address', and both listening
;;        sockets read directly with `process-contact' (I1)
;;   6.2  `gmacs-server-loopback-peer-p', and a foreign peer refused by
;;        both listeners at accept time,
;;        `gmacs-server-parse-request', `gmacs-server-serve-asset' path
;;        safety and MIME types, the closed route table, every mandated
;;        response header, the exact CSP with the real WebSocket port,
;;        404/204/405/431 and `gmacs-http-max-header-bytes'
;;   6.3  `gmacs-server-valid-host-p' and `gmacs-server-valid-origin-p'
;;        truth tables; a real WebSocket client end to end: good hello,
;;        bad token, non-hello first, hello deadline, foreign Origin
;;   6.4  bootstrap substitution exactly once and only for "/", escaped
;;        on the served page as well as in `gmacs--html-escape-script'
;;   6.5  `gmacs-server-url'
;;   6.6  token shape, regeneration, `gmacs-server-token-valid-p', and the
;;        token never reaching *Messages* or the Gmacs log
;;   6.7  client registration and deregistration, send, broadcast,
;;        broadcast-attached, close-client
;;   6.8  `gmacs-server-command-allowed-p'
;;   7.5  `gmacs-server-stop' leaves no listener, client or render timer
;;
;; The HTTP tests speak raw HTTP/1.1 over a real socket to 127.0.0.1; the
;; WebSocket tests use the installed `websocket' package as a client.  Both
;; run inside this Emacs, so every wait is `accept-process-output' with a
;; deadline.  Every client process is deleted in `unwind-protect', and the
;; server is always started through `gmacs-test-with-server', which stops it
;; and confines the session registry to a temporary directory.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'warnings)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))
(require 'websocket nil t)

(declare-function websocket-open "websocket")
(declare-function websocket-send-text "websocket" (websocket text))
(declare-function websocket-close "websocket" (websocket))
(declare-function websocket-openp "websocket" (websocket))
(declare-function websocket-conn "websocket" (cl-x))
(declare-function websocket-frame-text "websocket" (frame))

;; Declared special in this file only, so a `let' here binds the package's
;; variables dynamically.  Nothing here gives either one a global value.
(defvar gmacs-hello-timeout)
(defvar gmacs-command-filter-functions)
(defvar gmacs-http-max-header-bytes)
(defvar gmacs-advanced-mode)
(defvar gmacs-theme)
(defvar server-name)

;;;; Constants

(defconst gmacs-test-server--placeholder "__GMACS_BOOTSTRAP__"
  "The bootstrap placeholder of API.org 6.4.")

(defconst gmacs-test-server--secret "GMACS-TEST-SECRET-7f3a9c"
  "Marker text placed outside the asset directory; must never be served.")

(defconst gmacs-test-server--wait 5.0
  "Seconds any single network wait may take before the test gives up.")

;;;; Waiting

(defun gmacs-test-server--wait-until (predicate &optional timeout)
  "Pump process output until PREDICATE returns non-nil or TIMEOUT passes.
TIMEOUT defaults to `gmacs-test-server--wait'.  Return PREDICATE's last
value."
  (let ((deadline (+ (float-time) (or timeout gmacs-test-server--wait)))
        (value nil))
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    value))

(defun gmacs-test-server--pump (seconds)
  "Pump process output for SECONDS, so late messages have a chance to land."
  (let ((deadline (+ (float-time) seconds)))
    (while (< (float-time) deadline)
      (accept-process-output nil 0.02))))

;;;; Bytes and files

(defun gmacs-test-server--bytes (string)
  "Return STRING as a unibyte string of its UTF-8 bytes."
  (if (multibyte-string-p string)
      (encode-coding-string string 'utf-8)
    string))

(defun gmacs-test-server--file-bytes (file)
  "Return the exact bytes of FILE as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun gmacs-test-server--write (file content)
  "Write CONTENT to FILE as UTF-8, or byte for byte when it is unibyte."
  (let ((coding-system-for-write (if (multibyte-string-p content)
                                     'utf-8-unix
                                   'no-conversion)))
    (with-temp-file file
      (unless (multibyte-string-p content)
        (set-buffer-multibyte nil))
      (insert content))))

(defun gmacs-test-server--hex64-p (string)
  "Return non-nil when STRING is exactly 64 lowercase hex characters."
  (and (stringp string)
       (let ((case-fold-search nil))
         (string-match-p "\\`[0-9a-f]\\{64\\}\\'" string))))

(defun gmacs-test-server--json (string)
  "Parse the JSON STRING with the API.org 3.3 conventions."
  (json-parse-string string :object-type 'plist :array-type 'array
                     :null-object :null :false-object :false))

;;;; Raw HTTP over a real socket

(defun gmacs-test-server--http-port ()
  "Return the running server's HTTP port, failing when there is none."
  (let ((port (gmacs-test-server-http-port)))
    (should (integerp port))
    port))

(defun gmacs-test-server--ws-port ()
  "Return the running server's WebSocket port, failing when there is none."
  (let ((port (gmacs-test-server-ws-port)))
    (should (integerp port))
    port))

(defun gmacs-test-server--parse-response (raw)
  "Parse the raw HTTP response bytes RAW into a plist, or return nil.
The plist is (:status-line S :status N :headers ALIST :body BYTES), with
header names downcased."
  (when (and (stringp raw) (string-match "\r\n\r\n" raw))
    (let* ((end (match-beginning 0))
           (lines (split-string (substring raw 0 end) "\r\n"))
           (status-line (car lines))
           (headers nil))
      (dolist (line (cdr lines))
        (when (string-match "\\`\\([^:]+\\):[ \t]*\\(.*?\\)[ \t]*\\'" line)
          (push (cons (downcase (match-string 1 line)) (match-string 2 line))
                headers)))
      (list :status-line status-line
            :status (and (string-match "\\`HTTP/1\\.[01] \\([0-9]\\{3\\}\\)"
                                       status-line)
                         (string-to-number (match-string 1 status-line)))
            :headers (nreverse headers)
            :body (substring raw (+ end 4))))))

(defun gmacs-test-server--response-complete-p (raw)
  "Return non-nil when RAW holds a whole response per its Content-Length."
  (let ((response (gmacs-test-server--parse-response raw)))
    (and response
         (let ((length (cdr (assoc "content-length"
                                   (plist-get response :headers)))))
           (or (memq (plist-get response :status) '(204 304))
               (and length
                    (>= (length (plist-get response :body))
                        (string-to-number length))))))))

(defun gmacs-test-server--http-raw (request &optional port)
  "Send the raw bytes REQUEST to 127.0.0.1:PORT and return the response.
PORT defaults to the running server's HTTP port.  The value is a plist
from `gmacs-test-server--parse-response', or nil when nothing parseable
arrived.  The client process is always deleted."
  (let* ((port (or port (gmacs-test-server--http-port)))
         (chunks nil)
         (process (make-network-process
                   :name "gmacs-test-http-client" :host "127.0.0.1"
                   :service port :family 'ipv4 :coding 'binary :noquery t
                   :buffer nil
                   :filter (lambda (_process string) (push string chunks))
                   :sentinel #'ignore)))
    (unwind-protect
        (progn
          (process-send-string process request)
          (gmacs-test-server--wait-until
           (lambda ()
             (or (not (process-live-p process))
                 (gmacs-test-server--response-complete-p
                  (apply #'concat (reverse chunks)))))))
      (delete-process process))
    (gmacs-test-server--parse-response (apply #'concat (reverse chunks)))))

(defun gmacs-test-server--request (method target headers)
  "Return a raw HTTP/1.1 request for METHOD TARGET with HEADERS.
HEADERS is a list of complete \"Name: value\" strings."
  (concat method " " target " HTTP/1.1\r\n"
          (mapconcat (lambda (h) (concat h "\r\n")) headers "")
          "\r\n"))

(defun gmacs-test-server--host-header (&optional host)
  "Return a Host header line for HOST, default 127.0.0.1:<http-port>."
  (concat "Host: " (or host (format "127.0.0.1:%d"
                                    (gmacs-test-server--http-port)))))

(defun gmacs-test-server--get (target &rest extra-headers)
  "GET TARGET with a correct Host header plus EXTRA-HEADERS; return response."
  (gmacs-test-server--http-raw
   (gmacs-test-server--request
    "GET" target (cons (gmacs-test-server--host-header) extra-headers))))

(defun gmacs-test-server--root-target ()
  "Return \"/?token=<current token>\"."
  (concat "/?token=" (gmacs-test-server-token)))

(defun gmacs-test-server--header (response name)
  "Return the value of header NAME (lowercase) in RESPONSE, or nil."
  (cdr (assoc name (plist-get response :headers))))

(defun gmacs-test-server--status (response)
  "Return RESPONSE's integer status, failing when there is no response."
  (should response)
  (plist-get response :status))

(defun gmacs-test-server--should-refuse (response)
  "Assert RESPONSE is a 4xx refusal that leaks neither page nor token."
  (let ((status (gmacs-test-server--status response))
        (body (plist-get response :body))
        (token (gmacs-test-server-token)))
    (should (and (integerp status) (>= status 400) (< status 500)))
    (should-not (string-search gmacs-test-server--placeholder body))
    (should-not (string-search "gmacs-bootstrap" body))
    (should-not (and token (string-search token body)))))

(defun gmacs-test-server--expected-csp (ws-port)
  "Return the exact Content-Security-Policy of API.org 6.2 for WS-PORT."
  (concat "default-src 'none'; script-src 'self'; style-src 'self'; "
          "img-src 'self' data:; "
          (format "connect-src ws://127.0.0.1:%d; " ws-port)
          "font-src 'self'; base-uri 'none'; form-action 'none'; "
          "frame-ancestors 'none'"))

(defun gmacs-test-server--should-have-mandated-headers (response)
  "Assert RESPONSE carries every header API.org 6.2 says is always sent.
Content-Type and Content-Length are required on every response that has
a body, that is everything but a 204; Content-Length must equal the
number of body bytes actually received."
  (let ((status (gmacs-test-server--status response)))
    (ert-info ((format "mandated headers on a %s" status))
      (should (equal "no-store"
                     (gmacs-test-server--header response "cache-control")))
      (should (equal "nosniff"
                     (gmacs-test-server--header
                      response "x-content-type-options")))
      (should (equal "no-referrer"
                     (gmacs-test-server--header response "referrer-policy")))
      (should (equal (gmacs-test-server--expected-csp
                      (gmacs-test-server--ws-port))
                     (gmacs-test-server--header
                      response "content-security-policy")))
      (should (equal "close"
                     (gmacs-test-server--header response "connection")))
      (unless (eql status 204)
        (should (gmacs-test-server--header response "content-type"))
        (let ((length (gmacs-test-server--header response "content-length")))
          (should length)
          (should (= (string-to-number length)
                     (length (plist-get response :body)))))))))

;;;; Temporary asset directory

(defconst gmacs-test-server--temp-index
  (concat "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n"
          "<meta charset=\"utf-8\">\n<title>Gmacs \u2014 test</title>\n"
          "<link rel=\"stylesheet\" href=\"/gmacs.css\">\n"
          "<script id=\"gmacs-bootstrap\" type=\"application/json\">"
          "__GMACS_BOOTSTRAP__</script>\n</head>\n"
          "<body><p>caf\u00e9 \u2713</p><script src=\"/gmacs.js\"></script>"
          "</body>\n</html>\n")
  "The index.html of the temporary asset directory, non-ASCII on purpose.")

(defconst gmacs-test-server--temp-css
  "/* caf\u00e9 \u2713 __GMACS_BOOTSTRAP__ */\nbody { color: black; }\n"
  "The gmacs.css of the temporary asset directory.
It carries the placeholder, so a server that substituted outside \"/\"
would visibly change it.")

(defconst gmacs-test-server--temp-js
  "// __GMACS_BOOTSTRAP__ \u2713\n\"use strict\";\n"
  "The gmacs.js of the temporary asset directory, placeholder included.")

(defun gmacs-test-server--call-with-temp-assets (fn)
  "Call FN with ROOT and ASSETS while the asset directory is a temp copy.
ROOT is a fresh temporary directory holding secret.txt, which must never
be served, and ASSETS is ROOT/assets/ with index.html, gmacs.css,
gmacs.js, icon.svg, data.bin, notes.txt, noext, a subdirectory sub/, and
two symlinks escaping to secret.txt.  `gmacs-server-asset-directory' is
redirected to ASSETS for the dynamic extent of FN.  Everything is deleted
afterwards."
  (gmacs-test-require-api 'gmacs-server-asset-directory)
  (let* ((root (file-name-as-directory
                (make-temp-file "gmacs-test-assets-" t)))
         (assets (file-name-as-directory (expand-file-name "assets" root))))
    (unwind-protect
        (progn
          (make-directory assets)
          (make-directory (expand-file-name "sub" assets))
          (gmacs-test-server--write (expand-file-name "secret.txt" root)
                                    gmacs-test-server--secret)
          (gmacs-test-server--write (expand-file-name "index.html" assets)
                                    gmacs-test-server--temp-index)
          (gmacs-test-server--write (expand-file-name "gmacs.css" assets)
                                    gmacs-test-server--temp-css)
          (gmacs-test-server--write (expand-file-name "gmacs.js" assets)
                                    gmacs-test-server--temp-js)
          (gmacs-test-server--write (expand-file-name "icon.svg" assets)
                                    "<svg xmlns=\"\"></svg>\n")
          (gmacs-test-server--write (expand-file-name "data.bin" assets)
                                    (unibyte-string 0 1 2 255 254))
          (gmacs-test-server--write (expand-file-name "notes.txt" assets)
                                    "notes\n")
          (gmacs-test-server--write (expand-file-name "noext" assets)
                                    "noext\n")
          (gmacs-test-server--write (expand-file-name "sub/inner.css" assets)
                                    "inner\n")
          (make-symbolic-link (expand-file-name "secret.txt" root)
                              (expand-file-name "escape.css" assets))
          (make-symbolic-link "../secret.txt"
                              (expand-file-name "relative.css" assets))
          (cl-letf (((symbol-function 'gmacs-server-asset-directory)
                     (lambda () assets)))
            (funcall fn root assets)))
      (delete-directory root t))))

(defmacro gmacs-test-server--with-temp-assets (vars &rest body)
  "Bind VARS, a list (ROOT ASSETS), and run BODY with temporary assets.
See `gmacs-test-server--call-with-temp-assets'."
  (declare (indent 1) (debug ((symbolp symbolp) body)))
  `(gmacs-test-server--call-with-temp-assets
    (lambda (,(car vars) ,(cadr vars))
      ,@body)))

;;;; Quiet servers

(defmacro gmacs-test-server--with-quiet-server (&rest body)
  "Run BODY under `gmacs-test-with-server' with warning pop-ups suppressed.
Refused requests are logged at warn level by design; this keeps a test
run from filling *Warnings*.  The Gmacs log buffer still records them."
  (declare (indent 0) (debug t))
  `(let ((warning-minimum-log-level :emergency)
         (warning-minimum-level :emergency))
     (gmacs-test-with-server ,@body)))

(defmacro gmacs-test-server--with-patient-server (&rest body)
  "Run BODY like `gmacs-test-server--with-quiet-server', hello deadline 60s.
A rejection test asserts that the server closes the socket; with the
deadline pushed far past every wait, a close it observes can only come
from the rejection itself and never from the hello timeout."
  (declare (indent 0) (debug t))
  `(let ((gmacs-hello-timeout 60.0))
     (gmacs-test-server--with-quiet-server ,@body)))

;;;; A real WebSocket client

(defun gmacs-test-server--require-websocket ()
  "Fail loudly unless the `websocket' package can be loaded."
  (unless (require 'websocket nil t)
    (error "The websocket package (API.org 2) is not installed")))

(defun gmacs-test-server--ws-connect (&optional headers)
  "Open a websocket client to the running server with extra HEADERS.
HEADERS is an alist for `websocket-open's :custom-header-alist.  Return
a state plist (:ws WS :opened BOOL :closed BOOL :messages LIST :errors
LIST), updated in place by the client callbacks.  :messages holds every
received frame parsed as JSON, oldest first."
  (gmacs-test-server--require-websocket)
  (let* ((state (list :ws nil :opened nil :closed nil :messages nil
                      :errors nil))
         (ws (websocket-open
              (format "ws://127.0.0.1:%d/" (gmacs-test-server--ws-port))
              :custom-header-alist headers
              :on-open (lambda (_ws) (plist-put state :opened t))
              :on-message
              (lambda (_ws frame)
                (let ((text (websocket-frame-text frame)))
                  (plist-put state :messages
                             (append (plist-get state :messages)
                                     (list (condition-case nil
                                               (gmacs-test-server--json text)
                                             (error
                                              (list :unparseable text))))))))
              :on-close (lambda (_ws) (plist-put state :closed t))
              :on-error (lambda (_ws type err)
                          (plist-put state :errors
                                     (cons (list type err)
                                           (plist-get state :errors)))))))
    (plist-put state :ws ws)
    state))

(defun gmacs-test-server--ws-closed-p (state)
  "Return non-nil when the client in STATE has been closed."
  (or (plist-get state :closed)
      (not (process-live-p (websocket-conn (plist-get state :ws))))))

(defun gmacs-test-server--ws-dispose (state)
  "Close the client in STATE and delete its process, ignoring errors."
  (let ((ws (plist-get state :ws)))
    (when ws
      (ignore-errors (when (websocket-openp ws) (websocket-close ws)))
      (ignore-errors (delete-process (websocket-conn ws))))))

(defmacro gmacs-test-server--with-ws (spec &rest body)
  "Run BODY with a websocket client.  SPEC is (VAR [HEADERS]).
VAR is bound to the client state of `gmacs-test-server--ws-connect',
which is always disposed of afterwards."
  (declare (indent 1) (debug ((symbolp &optional form) body)))
  `(let ((,(car spec) (gmacs-test-server--ws-connect ,(cadr spec))))
     (unwind-protect
         (progn ,@body)
       (gmacs-test-server--ws-dispose ,(car spec)))))

(defun gmacs-test-server--ws-wait-open (state)
  "Wait for the client in STATE to open or close; return non-nil if open."
  (gmacs-test-server--wait-until
   (lambda () (or (plist-get state :opened)
                  (gmacs-test-server--ws-closed-p state))))
  (and (plist-get state :opened)
       (not (gmacs-test-server--ws-closed-p state))))

(defun gmacs-test-server--ws-send (state plist)
  "Send PLIST as one JSON text frame on the client in STATE."
  (websocket-send-text (plist-get state :ws) (json-serialize plist)))

(defun gmacs-test-server--hello (state token &optional schema-version)
  "Send a `hello' with TOKEN and SCHEMA-VERSION (default 1) from STATE."
  (gmacs-test-server--ws-send state (list :type "hello"
                                          :token token
                                          :schemaVersion (or schema-version 1)
                                          :client "ert"
                                          :seq 1)))

(defun gmacs-test-server--ws-types (state)
  "Return the :type of every message the client in STATE received."
  (mapcar (lambda (m) (plist-get m :type)) (plist-get state :messages)))

(defun gmacs-test-server--ws-find (state type)
  "Return the first message of TYPE the client in STATE received, or nil."
  (seq-find (lambda (m) (equal (plist-get m :type) type))
            (plist-get state :messages)))

(defun gmacs-test-server--ws-wait-type (state type)
  "Wait until STATE has a message of TYPE or is closed; return the message."
  (gmacs-test-server--wait-until
   (lambda () (or (gmacs-test-server--ws-find state type)
                  (gmacs-test-server--ws-closed-p state))))
  (gmacs-test-server--ws-find state type))

(defun gmacs-test-server--authenticated-client (state)
  "Open STATE's client, say hello with the right token, wait for `ready'."
  (should (gmacs-test-server--ws-wait-open state))
  (gmacs-test-server--hello state (gmacs-test-server-token))
  (should (gmacs-test-server--ws-wait-type state "ready")))

;;;; Timers

(defun gmacs-test-server--package-function-p (function)
  "Return non-nil when FUNCTION is package code: a gmacs symbol or closure.
The test suite's own gmacs-test- functions do not count."
  (cond
   ((symbolp function)
    (and function
         (string-prefix-p "gmacs" (symbol-name function))
         (not (string-prefix-p "gmacs-test" (symbol-name function)))))
   ((functionp function)
    (let ((print-length nil) (print-level 6))
      (string-match-p "\\_<gmacs-\\(?:[^t]\\|t[^e]\\)"
                      (prin1-to-string function))))
   (t nil)))

(defun gmacs-test-server--gmacs-timers ()
  "Return every pending timer, ordinary or idle, that runs package code."
  (seq-filter (lambda (timer)
                (gmacs-test-server--package-function-p
                 (timer--function timer)))
              (append timer-list timer-idle-list)))

(defun gmacs-test-server--describe-timers (timers)
  "Return the function of each of TIMERS, for a failure message."
  (mapcar (lambda (timer)
            (let ((function (timer--function timer)))
              (if (symbolp function) function 'anonymous-gmacs-closure)))
          timers))

(defun gmacs-test-server--server-processes ()
  "Return the live Gmacs listener and connection processes, not the tests'."
  (seq-remove (lambda (p) (string-prefix-p "gmacs-test-" (process-name p)))
              (gmacs-test--listener-processes)))

;;;; 6.2 Request parsing

(ert-deftest gmacs-test-server-parse-request-well-formed ()
  "A complete GET parses into method, decoded path, query and headers."
  (let ((request (gmacs-test-call
                  'gmacs-server-parse-request
                  (concat "GET /?token=ab12&x=1 HTTP/1.1\r\n"
                          "Host: 127.0.0.1:57330\r\n"
                          "User-Agent: ert\r\n\r\n"))))
    (should request)
    (should (equal "GET" (plist-get request :method)))
    (should (equal "/" (plist-get request :path)))
    (should (equal "ab12" (cdr (assoc "token" (plist-get request :query)))))
    (should (equal "1" (cdr (assoc "x" (plist-get request :query)))))
    (should (equal "127.0.0.1:57330"
                   (cdr (assoc "host" (plist-get request :headers)))))
    (should (equal "ert"
                   (cdr (assoc "user-agent" (plist-get request :headers))))))
  (ert-info ("a target with no query")
    (let ((request (gmacs-test-call
                    'gmacs-server-parse-request
                    "GET /gmacs.css HTTP/1.1\r\nHost: localhost:1\r\n\r\n")))
      (should (equal "/gmacs.css" (plist-get request :path)))
      (should-not (plist-get request :query)))))

(ert-deftest gmacs-test-server-parse-request-incomplete-or-malformed ()
  "Anything that is not a complete, well-formed request parses to nil."
  (dolist (input (list nil
                       ""
                       "GET / HTTP/1.1"
                       "GET / HTTP/1.1\r\nHost: 127.0.0.1:1\r\n"
                       "GET / HTTP/1.1\r\nHost: 127.0.0.1:1"
                       "garbage\r\n\r\n"
                       "GET\r\n\r\n"
                       "GET /\r\nHost: 127.0.0.1:1\r\n\r\n"
                       "\r\n\r\n"))
    (ert-info ((format "input %S" input))
      (should-not (gmacs-test-call 'gmacs-server-parse-request input)))))

(ert-deftest gmacs-test-server-parse-request-percent-decodes-path ()
  "The path is percent-decoded and the query string removed from it."
  (dolist (case '(("/a%20b" . "/a b")
                  ("/gmacs%2ecss" . "/gmacs.css")
                  ("/gmacs%2Ecss?v=1" . "/gmacs.css")
                  ("/%2e%2e/secret" . "/../secret")
                  ("/a%2Fb" . "/a/b")
                  ("/caf%C3%A9" . "/caf\u00e9")))
    (ert-info ((format "target %s" (car case)))
      (let ((request (gmacs-test-call
                      'gmacs-server-parse-request
                      (format "GET %s HTTP/1.1\r\nHost: localhost:1\r\n\r\n"
                              (car case)))))
        (should request)
        (should (equal (cdr case) (plist-get request :path)))))))

(ert-deftest gmacs-test-server-parse-request-downcases-header-names ()
  "Header names are downcased strings; values keep their case."
  (let* ((request (gmacs-test-call
                   'gmacs-server-parse-request
                   (concat "GET / HTTP/1.1\r\n"
                           "HoSt: 127.0.0.1:9\r\n"
                           "X-MiXeD-CaSe: KeepMe\r\n"
                           "ORIGIN: http://Example.invalid\r\n\r\n")))
         (headers (plist-get request :headers)))
    (should request)
    (should (equal "127.0.0.1:9" (cdr (assoc "host" headers))))
    (should (equal "KeepMe" (cdr (assoc "x-mixed-case" headers))))
    (should (equal "http://Example.invalid" (cdr (assoc "origin" headers))))
    (should-not (assoc "HoSt" headers))
    (dolist (header headers)
      (should (stringp (car header)))
      (should (stringp (cdr header)))
      (should (equal (car header) (downcase (car header)))))))

(ert-deftest gmacs-test-server-parse-request-duplicate-headers ()
  "Repeated headers neither crash the parser nor invent values.
A repeated ordinary header still parses, and whatever value it reports
is one the client actually sent, or the RFC 9110 comma-joined
combination of both.  A repeated Host is either rejected
outright or parsed; either way the live server must refuse it, which
`gmacs-test-server-http-rejects-duplicate-host' checks end to end."
  (let* ((request (gmacs-test-call
                   'gmacs-server-parse-request
                   (concat "GET / HTTP/1.1\r\nHost: 127.0.0.1:9\r\n"
                           "Accept: text/a\r\nAccept: text/b\r\n\r\n")))
         (headers (plist-get request :headers)))
    (should request)
    (should (assoc "accept" headers))
    (dolist (header headers)
      (when (equal (car header) "accept")
        (should (member (cdr header) '("text/a" "text/b" "text/a, text/b"
                                       "text/a,text/b"))))))
  (let ((request (gmacs-test-call
                  'gmacs-server-parse-request
                  (concat "GET / HTTP/1.1\r\nHost: 127.0.0.1:9\r\n"
                          "Host: evil.example\r\n\r\n"))))
    (when request
      (should (member (cdr (assoc "host" (plist-get request :headers)))
                      '("127.0.0.1:9" "evil.example"))))))

;;;; 6.2 Assets: path safety and MIME types

(ert-deftest gmacs-test-server-asset-directory-shape ()
  "The asset directory is the assets/ beside the gmacs library, API.org 6.2.
It is absolute, ends in a slash, exists, and is exactly
\(expand-file-name \"assets/\" (file-name-directory (locate-library \"gmacs\"))),
which in this harness is the assets/ of the package root under test."
  (let ((dir (gmacs-test-server-asset-directory))
        (library (locate-library "gmacs")))
    (should (stringp dir))
    (should (file-name-absolute-p dir))
    (should (string-suffix-p "/assets/" dir))
    (should (file-directory-p dir))
    (should (file-readable-p (expand-file-name "index.html" dir)))
    (should library)
    (should (equal (file-truename
                    (expand-file-name "assets/" (file-name-directory library)))
                   (file-truename dir)))
    (should (equal (file-truename (gmacs-test-package-file "assets/"))
                   (file-truename dir)))))

(ert-deftest gmacs-test-server-serve-asset-mime-types ()
  "Each served file carries the MIME type of API.org 6.2 and its exact bytes."
  (gmacs-test-require-api 'gmacs-server-serve-asset)
  (gmacs-test-server--with-temp-assets (_root assets)
    (dolist (case '(("/index.html" . "text/html; charset=utf-8")
                    ("/gmacs.css" . "text/css; charset=utf-8")
                    ("/gmacs.js" . "text/javascript; charset=utf-8")
                    ("/icon.svg" . "image/svg+xml")
                    ("/data.bin" . "application/octet-stream")
                    ("/notes.txt" . "application/octet-stream")
                    ("/noext" . "application/octet-stream")))
      (ert-info ((format "path %s" (car case)))
        (let ((response (gmacs-test-call 'gmacs-server-serve-asset
                                         (car case))))
          (should (eql 200 (plist-get response :status)))
          (should (equal (cdr case) (plist-get response :type)))
          (should (equal (gmacs-test-server--file-bytes
                          (expand-file-name (substring (car case) 1) assets))
                         (gmacs-test-server--bytes
                          (plist-get response :body)))))))))

(ert-deftest gmacs-test-server-serve-asset-never-leaves-the-directory ()
  "Traversal, tilde, extra slashes, backslashes and symlinks all yield 404.
None of them may return the secret that sits beside the asset directory."
  (gmacs-test-require-api 'gmacs-server-serve-asset)
  (gmacs-test-server--with-temp-assets (root _assets)
    ;; Positive control: the same function does serve a real asset.
    (should (eql 200 (plist-get (gmacs-test-call 'gmacs-server-serve-asset
                                                 "/gmacs.css")
                                :status)))
    (dolist (path (list "/../secret.txt"
                        "/."
                        "/.."
                        "/../"
                        "/%2e%2e/secret.txt"
                        "/%2e%2e%2fsecret.txt"
                        "/..%2Fsecret.txt"
                        "/~"
                        "/~/secret.txt"
                        "/~root"
                        "//secret.txt"
                        (concat "/" (expand-file-name "secret.txt" root))
                        "//gmacs.css"
                        "/sub/inner.css"
                        "/sub"
                        "/..\\secret.txt"
                        "/sub\\inner.css"
                        "/escape.css"
                        "/relative.css"
                        "/nonexistent.css"
                        "/"
                        ""
                        "gmacs.css"
                        "/gmacs.css/"
                        "/gmacs.css\0"))
      (ert-info ((format "path %S" path))
        (let ((response (gmacs-test-call 'gmacs-server-serve-asset path)))
          (should (eql 404 (plist-get response :status)))
          (should-not (string-search gmacs-test-server--secret
                                     (or (plist-get response :body) ""))))))))

;;;; 6.4 Bootstrap

(ert-deftest gmacs-test-server-html-escape-script ()
  "`gmacs--html-escape-script' leaves no angle bracket and stays valid JSON."
  (let ((escaped (gmacs-test-call 'gmacs--html-escape-script
                                  "a</script><b>c")))
    (should (equal "a\\u003C/script\\u003E\\u003Cb\\u003Ec" escaped))
    (should-not (string-match-p "[<>]" escaped)))
  (ert-info ("round trip through a JSON parser")
    (let* ((value ["</script><script>alert(1)</script>" "x>y"])
           (escaped (gmacs-test-call 'gmacs--html-escape-script
                                     (json-serialize value))))
      (should-not (string-search "</script" escaped))
      (should-not (string-match-p "[<>]" escaped))
      (should (equal value (json-parse-string escaped)))))
  (ert-info ("text without brackets is untouched")
    (should (equal "{\"a\":1}"
                   (gmacs-test-call 'gmacs--html-escape-script
                                    "{\"a\":1}")))))

(ert-deftest gmacs-test-server-bootstrap-json-is-escaped ()
  "`gmacs-server-bootstrap-json' escapes a hostile value in the plist.
The plist is replaced for the duration, so the check is on the
composition encode-then-escape that API.org 6.4 mandates."
  (gmacs-test-require-api 'gmacs-server-bootstrap-json
                          'gmacs-server-bootstrap-plist)
  (let ((hostile "</script><script>alert(1)</script>"))
    (cl-letf (((symbol-function 'gmacs-server-bootstrap-plist)
               (lambda () (list :schemaVersion 1 :theme hostile
                                :advanced :false))))
      (let ((json (gmacs-test-call 'gmacs-server-bootstrap-json)))
        (should (stringp json))
        (should-not (string-match-p "[<>]" json))
        (let ((parsed (gmacs-test-server--json json)))
          (should (equal hostile (plist-get parsed :theme)))
          (should (eq :false (plist-get parsed :advanced))))))))

(ert-deftest gmacs-test-server-bootstrap-plist-describes-this-server ()
  "The bootstrap carries this daemon's real ports, token and settings."
  (gmacs-test-server--with-quiet-server
    (let ((plist (gmacs-test-call 'gmacs-server-bootstrap-plist))
          (json (gmacs-test-call 'gmacs-server-bootstrap-json)))
      (should (eql 1 (plist-get plist :schemaVersion)))
      (should (stringp (plist-get plist :daemon)))
      (should (equal (if (and (boundp 'server-name) (stringp server-name))
                         server-name
                       "0")
                     (plist-get plist :daemon)))
      (should (eql (gmacs-test-server--http-port) (plist-get plist :httpPort)))
      (should (eql (gmacs-test-server--ws-port) (plist-get plist :wsPort)))
      (should (equal (gmacs-test-server-token) (plist-get plist :token)))
      (should (memq (plist-get plist :advanced) '(t :false)))
      (should (stringp (plist-get plist :theme)))
      (ert-info (":advanced and :theme follow the two settings, read live")
        (dolist (case '((nil light :false "light")
                        (t dark t "dark")
                        (nil auto :false "auto")))
          (let ((gmacs-advanced-mode (nth 0 case))
                (gmacs-theme (nth 1 case)))
            (let ((live (gmacs-test-call 'gmacs-server-bootstrap-plist)))
              (should (eq (nth 2 case) (plist-get live :advanced)))
              (should (equal (nth 3 case) (plist-get live :theme)))))))
      (ert-info ("the JSON says the same thing")
        (let ((parsed (gmacs-test-server--json json)))
          (should (eql (gmacs-test-server--ws-port)
                       (plist-get parsed :wsPort)))
          (should (eql (gmacs-test-server--http-port)
                       (plist-get parsed :httpPort)))
          (should (equal (gmacs-test-server-token)
                         (plist-get parsed :token))))))))

(ert-deftest gmacs-test-server-start-refuses-index-without-placeholder ()
  "An index.html with no placeholder makes start signal and bind nothing."
  (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-stop
                          'gmacs-server-running-p)
  (gmacs-test-server--with-temp-assets (_root assets)
    (gmacs-test-server--write (expand-file-name "index.html" assets)
                              "<!DOCTYPE html><html><head></head></html>\n")
    (let ((warning-minimum-log-level :emergency)
          (warning-minimum-level :emergency))
      (should-error (gmacs-test-with-server (ignore)) :type 'gmacs-error))
    (should-not (gmacs-test-call 'gmacs-server-running-p))
    (should-not (gmacs-test-server--server-processes))))

;;;; 6.1, 6.5 Start, ports, URL

(ert-deftest gmacs-test-server-start-reports-loopback-listeners ()
  "Start returns both ports and the token; both listeners are on 127.0.0.1."
  (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-running-p
                          'gmacs-server-local-address 'gmacs-server-url)
  (should-not (gmacs-test-call 'gmacs-server-running-p))
  (should-not (gmacs-test-call 'gmacs-server-url))
  (gmacs-test-server--with-quiet-server
    (let ((http (gmacs-test-server--http-port))
          (ws (gmacs-test-server--ws-port))
          (token (gmacs-test-server-token)))
      (ert-info ("a second start while running changes nothing")
        (let ((again (gmacs-test-call 'gmacs-server-start)))
          (should (eql http (plist-get again :http)))
          (should (eql ws (plist-get again :ws)))
          (should (equal token (plist-get again :token)))))
      (should (eq t (gmacs-test-call 'gmacs-server-running-p)))
      (should (> http 0))
      (should (> ws 0))
      (should (/= http ws))
      (should (equal (vector 127 0 0 1 http)
                     (gmacs-test-call 'gmacs-server-local-address)))
      (should (equal (vector 127 0 0 1 http)
                     (gmacs-test-call 'gmacs-server-local-address 'http)))
      (should (equal (vector 127 0 0 1 ws)
                     (gmacs-test-call 'gmacs-server-local-address 'ws)))
      (should (equal (format "http://127.0.0.1:%d/?token=%s" http token)
                     (gmacs-test-call 'gmacs-server-url)))
      (ert-info ("I1, read off the real sockets rather than the package")
        (let ((listeners (seq-filter
                          (lambda (process)
                            (ignore-errors (process-contact process :server)))
                          (gmacs-test-server--server-processes))))
          (should (= 2 (length listeners)))
          (dolist (listener listeners)
            (let ((local (process-contact listener :local)))
              (should (vectorp local))
              (should (= 5 (length local)))
              (should (equal [127 0 0 1] (seq-take local 4)))))
          (should (equal (sort (list http ws) #'<)
                         (sort (mapcar (lambda (listener)
                                         (aref (process-contact listener :local)
                                               4))
                                       listeners)
                               #'<)))))))
  (should-not (gmacs-test-call 'gmacs-server-running-p))
  (should-not (gmacs-test-call 'gmacs-server-local-address 'http))
  (should-not (gmacs-test-call 'gmacs-server-local-address 'ws))
  (should-not (gmacs-test-call 'gmacs-server-url)))

;;;; 6.2 The loopback peer check

(defun gmacs-test-server--call-with-pipe (fn)
  "Call FN with a throwaway pipe process, always deleted afterwards."
  (let ((pipe (make-pipe-process :name "gmacs-test-server-pipe" :noquery t
                                 :buffer nil :filter #'ignore
                                 :sentinel #'ignore)))
    (unwind-protect (funcall fn pipe)
      (delete-process pipe))))

(ert-deftest gmacs-test-server-loopback-peer-p ()
  "Only a peer at exactly 127.0.0.1 or ::1 is loopback; everything else fails.
Checked on a real accepted socket, on the listener (which has no peer),
on non-processes, and on remote addresses injected through
`process-contact', including one that signals."
  (gmacs-test-require-api 'gmacs-server-loopback-peer-p)
  (gmacs-test-server--with-quiet-server
    (let ((client (make-network-process
                   :name "gmacs-test-peer-client" :host "127.0.0.1"
                   :service (gmacs-test-server--http-port) :family 'ipv4
                   :coding 'binary :noquery t :buffer nil :filter #'ignore
                   :sentinel #'ignore)))
      (unwind-protect
          (progn
            (ert-info ("a real connection to 127.0.0.1")
              (should (eq t (gmacs-test-server-loopback-peer-p client))))
            (ert-info ("a listening socket has no peer")
              (let ((listener (seq-find (lambda (process)
                                          (equal "gmacs-http"
                                                 (process-name process)))
                                        (process-list))))
                (should listener)
                (should-not (gmacs-test-server-loopback-peer-p listener)))))
        (delete-process client))))
  (dolist (value (list nil "127.0.0.1" [127 0 0 1 80] 'process))
    (ert-info ((format "non-process %S" value))
      (should-not (gmacs-test-server-loopback-peer-p value))))
  (gmacs-test-server--call-with-pipe
   (lambda (pipe)
     (ert-info ("a pipe process has no peer")
       (should-not (gmacs-test-server-loopback-peer-p pipe)))
     (dolist (case `(([127 0 0 1 5000] . t)
                     ([0 0 0 0 0 0 0 1 5000] . t)
                     ([127 0 0 2 5000] . nil)
                     ([10 0 0 5 5000] . nil)
                     ([192 168 1 7 5000] . nil)
                     ([0 0 0 0 0 0 0 0 5000] . nil)
                     ([0 0 0 0 0 0 0 2 5000] . nil)
                     ([0 0 0 0 0 65535 32512 1 5000] . nil)
                     ([127 0 0] . nil)
                     ("127.0.0.1" . nil)
                     (nil . nil)
                     (signal . nil)))
       (ert-info ((format "remote %S" (car case)))
         (cl-letf (((symbol-function 'process-contact)
                    (lambda (_process &optional key &rest _)
                      (when (eq (car case) 'signal)
                        (error "Contact unreadable"))
                      (and (eq key :remote) (car case)))))
           (if (cdr case)
               (should (eq t (gmacs-test-server-loopback-peer-p pipe)))
             (should-not (gmacs-test-server-loopback-peer-p pipe)))))))))

;;;; 6.6 The token

(ert-deftest gmacs-test-server-generate-token-shape ()
  "A token is 64 lowercase hex characters, and two are never equal.
That holds for both sources of API.org 6.6, /dev/urandom and the
`secure-hash' fallback used when it cannot be read."
  (let ((tokens (cl-loop repeat 8
                         collect (gmacs-test-call
                                  'gmacs-server-generate-token))))
    (dolist (token tokens)
      (should (gmacs-test-server--hex64-p token)))
    (should (= 8 (length (seq-uniq tokens)))))
  (ert-info ("with /dev/urandom unreadable the secure-hash fallback is used")
    ;; API.org 6.6: the fallback is a sha256, so it is 64 hex characters
    ;; too.  A fallback that returned nil, an md5, or a constant goes red.
    (let ((readable (symbol-function 'file-readable-p))
          (insert (symbol-function 'insert-file-contents-literally)))
      (cl-letf (((symbol-function 'file-readable-p)
                 (lambda (file &rest rest)
                   (and (not (equal (expand-file-name file) "/dev/urandom"))
                        (apply readable file rest))))
                ((symbol-function 'insert-file-contents-literally)
                 (lambda (file &rest rest)
                   (if (equal (expand-file-name file) "/dev/urandom")
                       (signal 'file-error (list "Opening input file"
                                                 "Permission denied" file))
                     (apply insert file rest)))))
        (let ((tokens (cl-loop repeat 4
                               collect (gmacs-test-call
                                        'gmacs-server-generate-token))))
          (dolist (token tokens)
            (should (gmacs-test-server--hex64-p token)))
          (should (= 4 (length (seq-uniq tokens)))))))))

(ert-deftest gmacs-test-server-token-regenerated-each-start ()
  "Each start makes a fresh token, and stopping forgets it."
  (let (first second)
    (gmacs-test-server--with-quiet-server
      (setq first (gmacs-test-server-token)))
    (should-not (gmacs-test-server-token))
    (gmacs-test-server--with-quiet-server
      (setq second (gmacs-test-server-token)))
    (should (gmacs-test-server--hex64-p first))
    (should (gmacs-test-server--hex64-p second))
    (should-not (equal first second))))

(ert-deftest gmacs-test-server-token-valid-p ()
  "Only the exact current token is valid; nothing near it is."
  (gmacs-test-require-api 'gmacs-server-token-valid-p)
  (let (old)
    (gmacs-test-server--with-quiet-server
      (let* ((token (gmacs-test-server-token))
             (last (aref token 63))
             (flipped (concat (substring token 0 63)
                              (if (eq last ?0) "1" "0"))))
        (setq old token)
        (should (eq t (gmacs-test-call 'gmacs-server-token-valid-p token)))
        (should (eq t (gmacs-test-call 'gmacs-server-token-valid-p
                                       (copy-sequence token))))
        (dolist (bad (list nil "" (substring token 0 1)
                           (substring token 0 32) (substring token 0 63)
                           (concat token "0") (concat "0" token)
                           flipped (upcase token)
                           (concat " " (substring token 1))
                           (make-string 64 ?0)
                           'token 42))
          (ert-info ((format "candidate %S"
                             (if (equal bad token) 'the-token
                               (if (stringp bad) (length bad) bad))))
            (should-not (gmacs-test-call 'gmacs-server-token-valid-p bad))))))
    (ert-info ("after stop, the old token is no longer valid")
      (should-not (gmacs-test-call 'gmacs-server-token-valid-p old))
      (should-not (gmacs-test-call 'gmacs-server-token-valid-p nil)))))

(defun gmacs-test-server--log-buffers ()
  "Return the buffers a token must never be written to."
  (delq nil (list (get-buffer "*Messages*")
                  (get-buffer (if (boundp 'gmacs-log-buffer-name)
                                  (symbol-value 'gmacs-log-buffer-name)
                                " *gmacs-log*"))
                  (get-buffer "*Warnings*"))))

(ert-deftest gmacs-test-server-token-never-logged ()
  "After a start/hello cycle the token is in no log buffer.
The cycle includes a good page load, a refused page load, a good hello
and a bad hello, each of which the server logs something about."
  (gmacs-test-server--require-websocket)
  (let ((token nil)
        (had-warnings (get-buffer "*Warnings*")))
    (unwind-protect
        (progn
          (gmacs-test-with-server
            (setq token (gmacs-test-server-token))
            (should (gmacs-test-server--hex64-p token))
            (should (eql 200 (gmacs-test-server--status
                              (gmacs-test-server--get
                               (gmacs-test-server--root-target)))))
            (gmacs-test-server--should-refuse
             (gmacs-test-server--http-raw
              (gmacs-test-server--request
               "GET" (gmacs-test-server--root-target)
               '("Host: evil.example"))))
            (gmacs-test-server--with-ws (good)
              (gmacs-test-server--authenticated-client good))
            (gmacs-test-server--with-ws (bad)
              (should (gmacs-test-server--ws-wait-open bad))
              (gmacs-test-server--hello bad (make-string 64 ?a))
              (gmacs-test-server--wait-until
               (lambda () (gmacs-test-server--ws-closed-p bad)))))
          (should (get-buffer (if (boundp 'gmacs-log-buffer-name)
                                  (symbol-value 'gmacs-log-buffer-name)
                                " *gmacs-log*")))
          (dolist (buffer (gmacs-test-server--log-buffers))
            (ert-info ((format "buffer %s" (buffer-name buffer)))
              (with-current-buffer buffer
                (should-not (save-excursion
                              (goto-char (point-min))
                              (search-forward token nil t)))))))
      (let ((warnings (get-buffer "*Warnings*")))
        (when (and warnings (not had-warnings))
          (kill-buffer warnings))))))

;;;; 6.3 Host and Origin truth tables

(ert-deftest gmacs-test-server-valid-host-p-truth-table ()
  "Exactly 127.0.0.1:PORT and localhost:PORT are valid Host values."
  (gmacs-test-require-api 'gmacs-server-valid-host-p)
  (let (port)
    (gmacs-test-server--with-quiet-server
      (setq port (gmacs-test-server--http-port))
      (let ((other (if (= port 65535) (1- port) (1+ port)))
            (ws (gmacs-test-server--ws-port)))
        (dolist (host (list (format "127.0.0.1:%d" port)
                            (format "localhost:%d" port)))
          (ert-info ((format "valid %S" host))
            (should (eq t (gmacs-test-call 'gmacs-server-valid-host-p
                                           host)))))
        (dolist (host (list nil "" "127.0.0.1" "localhost"
                            (format "127.0.0.1:%d" other)
                            (format "localhost:%d" other)
                            (format "127.0.0.1:%d" ws)
                            (format "[::1]:%d" port)
                            (format "::1:%d" port)
                            "[::1]"
                            (format "evil.example:%d" port)
                            (format "127.0.0.1.evil.example:%d" port)
                            (format "localhost.evil.example:%d" port)
                            (format " 127.0.0.1:%d" port)
                            (format "127.0.0.1:%d " port)
                            (format "127.0.0.1:%d0" port)
                            (format "127.0.0.2:%d" port)
                            (format "0.0.0.0:%d" port)
                            (format "http://127.0.0.1:%d" port)
                            'localhost))
          (ert-info ((format "invalid %S" host))
            (should-not (gmacs-test-call 'gmacs-server-valid-host-p
                                         host))))))
    (ert-info ("with the server stopped even the old host fails closed")
      (should-not (gmacs-test-call 'gmacs-server-valid-host-p
                                   (format "127.0.0.1:%d" port))))))

(ert-deftest gmacs-test-server-valid-origin-p-truth-table ()
  "Exactly the two http origins, or none from a loopback peer, are valid."
  (gmacs-test-require-api 'gmacs-server-valid-origin-p)
  (let (port)
    (gmacs-test-server--with-quiet-server
      (setq port (gmacs-test-server--http-port))
      (let ((other (if (= port 65535) (1- port) (1+ port)))
            (ws (gmacs-test-server--ws-port)))
        (dolist (origin (list (format "http://127.0.0.1:%d" port)
                              (format "http://localhost:%d" port)
                              nil
                              "null"))
          (ert-info ((format "valid %S" origin))
            (should (eq t (gmacs-test-call 'gmacs-server-valid-origin-p
                                           origin)))))
        (dolist (origin (list (format "https://127.0.0.1:%d" port)
                              (format "https://localhost:%d" port)
                              "http://evil.example"
                              (format "http://evil.example:%d" port)
                              (format "http://127.0.0.1:%d" other)
                              (format "http://127.0.0.1:%d" ws)
                              (format "http://localhost:%d" other)
                              "http://127.0.0.1"
                              "http://localhost"
                              (format "http://[::1]:%d" port)
                              (format "http://127.0.0.1:%d/" port)
                              (format "http://127.0.0.1.evil.example:%d" port)
                              (format "ws://127.0.0.1:%d" port)
                              (format "127.0.0.1:%d" port)
                              "NULL"
                              ""))
          (ert-info ((format "invalid %S" origin))
            (should-not (gmacs-test-call 'gmacs-server-valid-origin-p
                                         origin))))))
    (ert-info ("with the server stopped the old origin fails closed")
      (should-not (gmacs-test-call 'gmacs-server-valid-origin-p
                                   (format "http://127.0.0.1:%d" port))))))

;;;; 6.2 Real HTTP over a real socket

(ert-deftest gmacs-test-server-http-good-token-serves-page ()
  "GET / with the token and a correct Host is served, with every header."
  (gmacs-test-server--with-quiet-server
    (dolist (host (list (format "127.0.0.1:%d" (gmacs-test-server--http-port))
                        (format "localhost:%d" (gmacs-test-server--http-port))))
      (ert-info ((format "Host %s" host))
        (let ((response (gmacs-test-server--http-raw
                         (gmacs-test-server--request
                          "GET" (gmacs-test-server--root-target)
                          (list (concat "Host: " host))))))
          (should (equal "HTTP/1.1 200 OK" (plist-get response :status-line)))
          (should (equal "text/html; charset=utf-8"
                         (gmacs-test-server--header response "content-type")))
          (gmacs-test-server--should-have-mandated-headers response))))))

(ert-deftest gmacs-test-server-http-token-required ()
  "The page load is refused without the right token."
  (gmacs-test-server--with-quiet-server
    (let* ((token (gmacs-test-server-token))
           (flipped (concat (substring token 0 63)
                            (if (eq (aref token 63) ?0) "1" "0"))))
      (dolist (target (list "/" "/?token=" "/?token"
                            (concat "/?token=" flipped)
                            (concat "/?token=" (substring token 0 63))
                            (concat "/?token=" token "0")
                            (concat "/?token=" (upcase token))
                            (concat "/?tok=" token)))
        (ert-info ((format "target with %d chars" (length target)))
          (let ((response (gmacs-test-server--get target)))
            (gmacs-test-server--should-refuse response)
            (gmacs-test-server--should-have-mandated-headers response)))))))

(ert-deftest gmacs-test-server-http-host-required ()
  "A wrong or missing Host is refused even with the right token."
  (gmacs-test-server--with-quiet-server
    (let* ((port (gmacs-test-server--http-port))
           (other (if (= port 65535) (1- port) (1+ port))))
      (dolist (headers (list nil
                             '("Host: evil.example")
                             (list (format "Host: evil.example:%d" port))
                             (list (format "Host: 127.0.0.1:%d" other))
                             '("Host: 127.0.0.1")
                             '("Host: localhost")
                             (list (format "Host: [::1]:%d" port))
                             '("Host: ")))
        (ert-info ((format "headers %S" headers))
          (let ((response (gmacs-test-server--http-raw
                           (gmacs-test-server--request
                            "GET" (gmacs-test-server--root-target)
                            headers))))
            (gmacs-test-server--should-refuse response)))))))

(ert-deftest gmacs-test-server-http-rejects-duplicate-host ()
  "Two Host headers, one good and one foreign, are never served."
  (gmacs-test-server--with-quiet-server
    (let ((good (format "Host: 127.0.0.1:%d" (gmacs-test-server--http-port))))
      (dolist (headers (list (list good "Host: evil.example")
                             (list "Host: evil.example" good)))
        (ert-info ((format "headers %S" headers))
          (gmacs-test-server--should-refuse
           (gmacs-test-server--http-raw
            (gmacs-test-server--request
             "GET" (gmacs-test-server--root-target) headers))))))))

(ert-deftest gmacs-test-server-http-rejects-foreign-origin ()
  "An HTTP request with a foreign Origin is refused; a local one is served."
  (gmacs-test-server--with-quiet-server
    (let ((port (gmacs-test-server--http-port)))
      (should (eql 200 (gmacs-test-server--status
                        (gmacs-test-server--get
                         (gmacs-test-server--root-target)
                         (format "Origin: http://127.0.0.1:%d" port)))))
      (dolist (origin (list "http://evil.example"
                            (format "https://127.0.0.1:%d" port)
                            (format "http://127.0.0.1:%d"
                                    (gmacs-test-server--ws-port))))
        (ert-info ((format "Origin %s" origin))
          (gmacs-test-server--should-refuse
           (gmacs-test-server--get (gmacs-test-server--root-target)
                                   (concat "Origin: " origin))))))))

(defun gmacs-test-server--served-bootstrap (response)
  "Return the bootstrap plist the page in RESPONSE carries, parsed from JSON.
Asserts that RESPONSE is a 200 whose body is the on-disk index.html with
its single placeholder replaced and every other byte untouched, and that
the inserted text contains no angle bracket."
  (let* ((disk (gmacs-test-server--file-bytes
                (expand-file-name "index.html"
                                  (gmacs-test-server-asset-directory))))
         (at (string-search gmacs-test-server--placeholder disk))
         (prefix (and at (substring disk 0 at)))
         (suffix (and at (substring disk (+ at (length
                                                gmacs-test-server--placeholder)))))
         (body (plist-get response :body)))
    (should at)
    (ert-info ("the placeholder occurs exactly once on disk")
      (should-not (string-search gmacs-test-server--placeholder disk
                                 (1+ at))))
    (should (eql 200 (gmacs-test-server--status response)))
    (should (string-prefix-p prefix body))
    (should (string-suffix-p suffix body))
    (should (>= (length body) (+ (length prefix) (length suffix))))
    (let ((middle (substring body (length prefix)
                             (- (length body) (length suffix)))))
      (should-not (string-match-p "[<>]" middle))
      (gmacs-test-server--json (decode-coding-string middle 'utf-8)))))

(ert-deftest gmacs-test-server-http-bootstrap-substituted-once ()
  "/ is index.html with only the placeholder replaced, by the live values."
  (gmacs-test-server--with-quiet-server
    (let* ((response (gmacs-test-server--get (gmacs-test-server--root-target)))
           (parsed (gmacs-test-server--served-bootstrap response)))
      (should-not (string-search gmacs-test-server--placeholder
                                 (plist-get response :body)))
      (should (equal (gmacs-test-server-token) (plist-get parsed :token)))
      (should (eql (gmacs-test-server--http-port)
                   (plist-get parsed :httpPort)))
      (should (eql (gmacs-test-server--ws-port)
                   (plist-get parsed :wsPort)))
      (should (eql 1 (plist-get parsed :schemaVersion))))))

(ert-deftest gmacs-test-server-http-bootstrap-escaped-and-not-rescanned ()
  "The served page carries the escaped bootstrap, substituted in one pass.
`server-name' is free text chosen by whoever started the daemon, and it
reaches the page as :daemon (API.org 6.4).  With a name holding
\"</script>\" and the placeholder itself, the page must still be the
disk file plus one bracket-free JSON value that parses back to the exact
name: a server that inserted unescaped JSON, or that substituted again
inside the inserted text, goes red.  `server-name' is bound only around
the request, never around start or stop, so the session registry is not
named after it."
  (gmacs-test-server--with-quiet-server
    (let* ((hostile (concat "</script><script>alert(1)</script>"
                            gmacs-test-server--placeholder "✓"))
           (target (gmacs-test-server--root-target))
           (response (let ((server-name hostile))
                       (gmacs-test-server--get target)))
           (parsed (gmacs-test-server--served-bootstrap response)))
      (should (equal hostile (plist-get parsed :daemon)))
      (should (equal (gmacs-test-server-token) (plist-get parsed :token)))
      (ert-info ("the placeholder survives only inside the JSON string")
        (should (= 1 (with-temp-buffer
                       (insert (plist-get response :body))
                       (count-matches (regexp-quote
                                       gmacs-test-server--placeholder)
                                      (point-min) (point-max)))))))))

(ert-deftest gmacs-test-server-http-assets-byte-identical ()
  "/gmacs.css and /gmacs.js arrive exactly as on disk, with their headers.
This is what lets the static I3 scan speak for what the browser gets."
  (gmacs-test-server--with-quiet-server
    (let ((dir (gmacs-test-server-asset-directory)))
      (dolist (case '(("/gmacs.css" "gmacs.css" "text/css; charset=utf-8")
                      ("/gmacs.js" "gmacs.js"
                       "text/javascript; charset=utf-8")))
        (ert-info ((car case))
          (let ((file (expand-file-name (nth 1 case) dir)))
            (should (file-readable-p file))
            (let ((response (gmacs-test-server--get (car case))))
              (should (equal "HTTP/1.1 200 OK"
                             (plist-get response :status-line)))
              (should (equal (nth 2 case)
                             (gmacs-test-server--header response
                                                        "content-type")))
              (should (equal (gmacs-test-server--file-bytes file)
                             (plist-get response :body)))
              (gmacs-test-server--should-have-mandated-headers response))))))))

(ert-deftest gmacs-test-server-http-substitutes-only-root ()
  "Only / is substituted: a placeholder in CSS or JS is served untouched.
Runs against a temporary asset directory whose gmacs.css and gmacs.js
contain the placeholder and non-ASCII text, so a substitution or a
character-counted Content-Length would show."
  (gmacs-test-require-api 'gmacs-server-start)
  (gmacs-test-server--with-temp-assets (_root assets)
    (gmacs-test-server--with-quiet-server
      (let ((token (gmacs-test-server-token)))
        (dolist (name '("gmacs.css" "gmacs.js"))
          (ert-info (name)
            (let ((response (gmacs-test-server--get (concat "/" name))))
              (should (eql 200 (gmacs-test-server--status response)))
              (should (equal (gmacs-test-server--file-bytes
                              (expand-file-name name assets))
                             (plist-get response :body)))
              (should (string-search gmacs-test-server--placeholder
                                     (plist-get response :body)))
              (should-not (string-search token (plist-get response :body)))
              (gmacs-test-server--should-have-mandated-headers response))))
        (ert-info ("/ in the same directory is substituted")
          (let ((response (gmacs-test-server--get
                           (gmacs-test-server--root-target))))
            (should (eql 200 (gmacs-test-server--status response)))
            (should-not (string-search gmacs-test-server--placeholder
                                       (plist-get response :body)))
            (should (string-search token (plist-get response :body)))
            (should (string-search (encode-coding-string "caf\u00e9 \u2713"
                                                         'utf-8)
                                   (plist-get response :body)))
            (gmacs-test-server--should-have-mandated-headers response)))))))

(ert-deftest gmacs-test-server-http-index-html-not-routed ()
  "/index.html is not a second door to the bootstrapped page.
API.org 6.2's route table is closed: only / serves index.html, and only /
is substituted (6.4), so /index.html falls under \"anything else\", 404,
even with the right token."
  (gmacs-test-server--with-quiet-server
    (let* ((response (gmacs-test-server--get
                      (concat "/index.html?token=" (gmacs-test-server-token))))
           (body (plist-get response :body)))
      (should (equal "HTTP/1.1 404 Not Found"
                     (plist-get response :status-line)))
      (should-not (string-search (gmacs-test-server-token) body))
      (gmacs-test-server--should-have-mandated-headers response))))

(ert-deftest gmacs-test-server-http-routes-are-closed ()
  "Only the routes of API.org 6.2 answer; everything else is 404.
/favicon.ico is the 204 route; traversal toward the package sources, a
directory prefix, a trailing slash and a doubled slash all miss."
  (gmacs-test-server--with-quiet-server
    (ert-info ("/favicon.ico is 204 with no body")
      (let ((response (gmacs-test-server--get "/favicon.ico")))
        (should (equal "HTTP/1.1 204 No Content"
                       (plist-get response :status-line)))
        (should (equal "" (plist-get response :body)))
        (gmacs-test-server--should-have-mandated-headers response)))
    (dolist (target (list "/nonexistent.css"
                          "/assets/gmacs.css"
                          "/gmacs.css/"
                          "//gmacs.css"
                          "/%2e%2e/gmacs-server.el"
                          "/..%2fgmacs-server.el"
                          "/%2E%2E%2Fgmacs-server.el"
                          "/../gmacs-server.el"
                          "/~/.emacs"))
      (ert-info ((format "target %s" target))
        (let* ((response (gmacs-test-server--get target))
               (body (plist-get response :body)))
          (should (equal "HTTP/1.1 404 Not Found"
                         (plist-get response :status-line)))
          (should-not (string-search (gmacs-test-server-token) body))
          (should-not (string-search "gmacs-server.el ---" body))
          (gmacs-test-server--should-have-mandated-headers response))))))

(ert-deftest gmacs-test-server-http-traversal-over-socket ()
  "Encoded traversal over a real socket never reaches a file beside assets/."
  (gmacs-test-require-api 'gmacs-server-start)
  (gmacs-test-server--with-temp-assets (_root _assets)
    (gmacs-test-server--with-quiet-server
      (should (eql 200 (gmacs-test-server--status
                        (gmacs-test-server--get "/gmacs.css"))))
      (dolist (target '("/%2e%2e/secret.txt" "/..%2fsecret.txt"
                        "/%2E%2E%2Fsecret.txt" "/../secret.txt"
                        "/escape.css" "/relative.css" "/..%5csecret.txt"
                        "/sub/..%2f..%2fsecret.txt"))
        (ert-info ((format "target %s" target))
          (let ((response (gmacs-test-server--get target)))
            (should (eql 404 (gmacs-test-server--status response)))
            (should-not (string-search gmacs-test-server--secret
                                       (plist-get response :body)))))))))

(ert-deftest gmacs-test-server-http-only-listed-assets-are-routed ()
  "Over HTTP only the routes of API.org 6.2 answer, whatever assets/ holds.
The route table is closed: /, /gmacs.css, /gmacs.js, /favicon.ico, and
\"anything else -> 404\".  A file that merely sits in assets/ is not a
route; `gmacs-server-serve-asset' may be able to read it, but the
listener must not serve it.  Run against a temporary asset directory
holding icon.svg, data.bin, notes.txt and noext beside the shipped three."
  (gmacs-test-require-api 'gmacs-server-start)
  (gmacs-test-server--with-temp-assets (_root _assets)
    (gmacs-test-server--with-quiet-server
      (ert-info ("positive control: the listed assets are served")
        (dolist (target '("/gmacs.css" "/gmacs.js"))
          (should (eql 200 (gmacs-test-server--status
                            (gmacs-test-server--get target))))))
      (dolist (target '("/icon.svg" "/data.bin" "/notes.txt" "/noext"))
        (ert-info ((format "target %s" target))
          (let ((response (gmacs-test-server--get target)))
            (should (equal "HTTP/1.1 404 Not Found"
                           (plist-get response :status-line)))
            (gmacs-test-server--should-have-mandated-headers response)))))))

(defun gmacs-test-server--call-as-foreign-peer (fn)
  "Call FN while every connection's peer appears to be 10.0.0.5.
`process-contact' is wrapped so that only the :remote key changes; ports,
local addresses and everything else read through.  This is how a test on
a machine with no network reaches the accept-time loopback check that
API.org 6.2 and 6.3 require independently of the bind."
  (let ((contact (symbol-function 'process-contact)))
    (cl-letf (((symbol-function 'process-contact)
               (lambda (process &optional key &rest rest)
                 (if (eq key :remote)
                     (vector 10 0 0 5 40000)
                   (apply contact process key rest)))))
      (funcall fn))))

(defun gmacs-test-server--http-exchange (request)
  "Send REQUEST to the HTTP port; return (:raw BYTES :closed BOOL).
:closed is non-nil when the server closed the connection within the
usual wait.  The client process is always deleted."
  (let* ((chunks nil)
         (process (make-network-process
                   :name "gmacs-test-http-exchange" :host "127.0.0.1"
                   :service (gmacs-test-server--http-port) :family 'ipv4
                   :coding 'binary :noquery t :buffer nil
                   :filter (lambda (_process string) (push string chunks))
                   :sentinel #'ignore))
         (closed nil))
    (unwind-protect
        (progn
          (ignore-errors (process-send-string process request))
          (setq closed (gmacs-test-server--wait-until
                        (lambda () (not (process-live-p process))))))
      (delete-process process))
    (list :raw (apply #'concat (reverse chunks)) :closed closed)))

(ert-deftest gmacs-test-server-non-loopback-peer-refused ()
  "A peer that is not loopback is dropped by both listeners.
HTTP: the accept hook closes the connection, so even a perfect request
with the right token and Host gets no page.  WebSocket: :on-open refuses
the connection, so a correct hello never earns `ready' and no client is
registered (API.org 6.2 `:log', 6.3 control table)."
  (gmacs-test-require-api 'gmacs-server-clients)
  (gmacs-test-server--with-patient-server
    (let ((request (gmacs-test-server--request
                    "GET" (gmacs-test-server--root-target)
                    (list (gmacs-test-server--host-header)))))
      (ert-info ("positive control: the same request from loopback is served")
        (should (eql 200 (gmacs-test-server--status
                          (gmacs-test-server--http-raw request)))))
      (gmacs-test-server--call-as-foreign-peer
       (lambda ()
         (ert-info ("HTTP from 10.0.0.5")
           (let ((exchange (gmacs-test-server--http-exchange request)))
             (should (plist-get exchange :closed))
             (should-not (string-search "200 OK" (plist-get exchange :raw)))
             (should-not (string-search (gmacs-test-server-token)
                                        (plist-get exchange :raw)))))
         (ert-info ("WebSocket from 10.0.0.5")
           (gmacs-test-server--with-ws (state)
             (when (gmacs-test-server--ws-wait-open state)
               (ignore-errors
                 (gmacs-test-server--hello state (gmacs-test-server-token))))
             (should (gmacs-test-server--wait-until
                      (lambda () (gmacs-test-server--ws-closed-p state))))
             (should-not (gmacs-test-server--ws-find state "ready"))
             (should-not (gmacs-test-call 'gmacs-server-clients)))))))))

(ert-deftest gmacs-test-server-http-header-limit ()
  "A header block over 8192 bytes is answered 431; one under it is served.
The limit is read from `gmacs-http-max-header-bytes', so lowering it
turns a 2000-byte block that the default admits into a 431."
  (gmacs-test-server--with-quiet-server
    (let ((good (list (gmacs-test-server--host-header))))
      (ert-info ("7000 bytes of headers are fine")
        (should (eql 200 (gmacs-test-server--status
                          (gmacs-test-server--http-raw
                           (gmacs-test-server--request
                            "GET" (gmacs-test-server--root-target)
                            (append good
                                    (list (concat "X-Pad: "
                                                  (make-string 7000 ?a))))))))))
      (ert-info ("9000 bytes of complete headers")
        (should (equal "HTTP/1.1 431 Request Header Fields Too Large"
                       (plist-get (gmacs-test-server--http-raw
                                   (gmacs-test-server--request
                                    "GET" (gmacs-test-server--root-target)
                                    (append good
                                            (list (concat
                                                   "X-Pad: "
                                                   (make-string 9000 ?a))))))
                                  :status-line))))
      (ert-info ("9000 bytes that never finish the header block")
        (let ((response (gmacs-test-server--http-raw
                         (concat "GET / HTTP/1.1\r\n"
                                 (gmacs-test-server--host-header) "\r\n"
                                 "X-Pad: " (make-string 9000 ?a)))))
          (should (eql 431 (gmacs-test-server--status response)))
          (gmacs-test-server--should-have-mandated-headers response)))
      (ert-info ("the limit is `gmacs-http-max-header-bytes', default 8192")
        (should (boundp 'gmacs-http-max-header-bytes))
        (should (eql 8192 (eval (car (get 'gmacs-http-max-header-bytes
                                          'standard-value))
                                t)))
        (let ((gmacs-http-max-header-bytes 1024))
          (should (eql 431 (gmacs-test-server--status
                            (gmacs-test-server--http-raw
                             (gmacs-test-server--request
                              "GET" (gmacs-test-server--root-target)
                              (append good
                                      (list (concat "X-Pad: "
                                                    (make-string 2000
                                                                 ?a))))))))))))))

(ert-deftest gmacs-test-server-http-rejects-body ()
  "A request announcing a body is answered 405, and only GET is served."
  (gmacs-test-server--with-quiet-server
    (let ((host (gmacs-test-server--host-header))
          (target (gmacs-test-server--root-target)))
      (dolist (raw (list (gmacs-test-server--request
                          "GET" target (list host "Content-Length: 0"))
                         (concat (gmacs-test-server--request
                                  "GET" target (list host "Content-Length: 5"))
                                 "hello")))
        (ert-info ((format "request %S" (substring raw 0 3)))
          (let ((response (gmacs-test-server--http-raw raw)))
            (should (equal "HTTP/1.1 405 Method Not Allowed"
                           (plist-get response :status-line)))
            (gmacs-test-server--should-have-mandated-headers response))))
      (ert-info ("POST is not served")
        (gmacs-test-server--should-refuse
         (gmacs-test-server--http-raw
          (gmacs-test-server--request "POST" target (list host))))))))

;;;; 6.3 A real WebSocket client end to end

(ert-deftest gmacs-test-server-ws-good-hello-ready ()
  "A hello with the right token gets `ready' and registers one client.
The client is deregistered again when the socket closes."
  (gmacs-test-require-api 'gmacs-server-clients
                          'gmacs-server-client-for-websocket)
  (gmacs-test-server--with-quiet-server
    (gmacs-test-server--with-ws (state)
      (should (gmacs-test-server--ws-wait-open state))
      (should-not (gmacs-test-call 'gmacs-server-clients))
      (gmacs-test-server--hello state (gmacs-test-server-token))
      (let ((ready (gmacs-test-server--ws-wait-type state "ready")))
        (should ready)
        (should (equal "ready" (car (gmacs-test-server--ws-types state))))
        (should (eql 1 (plist-get ready :seq)))
        (should (eql 1 (plist-get ready :schemaVersion))))
      (should-not (gmacs-test-server--ws-closed-p state))
      (let ((clients (gmacs-test-call 'gmacs-server-clients)))
        (should (= 1 (length clients)))
        (let ((client (car clients)))
          (should (string-match-p "\\`c[0-9]+\\'" (plist-get client :id)))
          (should (eq client (gmacs-test-call
                              'gmacs-server-client-for-websocket
                              (plist-get client :ws))))
          (should-not (gmacs-test-call 'gmacs-server-client-for-websocket
                                       (plist-get state :ws)))))
      (ert-info ("closing the socket deregisters the client")
        (websocket-close (plist-get state :ws))
        (should (gmacs-test-server--wait-until
                 (lambda () (null (gmacs-test-call 'gmacs-server-clients)))))))))

(ert-deftest gmacs-test-server-ws-bad-token ()
  "A hello with a wrong token gets one `bad-token' error and is closed."
  (gmacs-test-require-api 'gmacs-server-clients)
  (gmacs-test-server--with-patient-server
    (let* ((token (gmacs-test-server-token))
           (flipped (concat (substring token 0 63)
                            (if (eq (aref token 63) ?0) "1" "0"))))
      (dolist (bad (list flipped "" (substring token 0 63) :null))
        (ert-info ((format "token %S" (if (stringp bad) (length bad) bad)))
          (gmacs-test-server--with-ws (state)
            (should (gmacs-test-server--ws-wait-open state))
            (gmacs-test-server--hello state bad)
            (should (gmacs-test-server--wait-until
                     (lambda () (gmacs-test-server--ws-closed-p state))))
            (gmacs-test-server--pump 0.1)
            (let ((messages (plist-get state :messages)))
              (should (= 1 (length messages)))
              (should (equal "error" (plist-get (car messages) :type)))
              (should (equal "bad-token" (plist-get (car messages) :code)))
              (should (eq t (plist-get (car messages) :fatal))))
            (should-not (gmacs-test-call 'gmacs-server-clients))))))))

(ert-deftest gmacs-test-server-ws-schema-mismatch ()
  "A hello with the right token but schemaVersion 2 is refused and closed."
  (gmacs-test-require-api 'gmacs-server-clients)
  (gmacs-test-server--with-patient-server
    (gmacs-test-server--with-ws (state)
      (should (gmacs-test-server--ws-wait-open state))
      (gmacs-test-server--hello state (gmacs-test-server-token) 2)
      (should (gmacs-test-server--wait-until
               (lambda () (gmacs-test-server--ws-closed-p state))))
      (should-not (gmacs-test-server--ws-find state "ready"))
      (should (equal "schema-mismatch"
                     (plist-get (gmacs-test-server--ws-find state "error")
                                :code)))
      (should-not (gmacs-test-call 'gmacs-server-clients)))))

(ert-deftest gmacs-test-server-ws-bad-token-hides-schema-version ()
  "A hello wrong in both token and schemaVersion is answered `bad-token'.
API.org 6.3: the token is checked first, so a peer without it learns
nothing else.  Answering `schema-mismatch' here would tell an
unauthenticated peer which schema version this daemon speaks."
  (gmacs-test-require-api 'gmacs-server-clients)
  (gmacs-test-server--with-patient-server
    (let* ((token (gmacs-test-server-token))
           (flipped (concat (substring token 0 63)
                            (if (eq (aref token 63) ?0) "1" "0"))))
      (dolist (bad (list flipped "" :null))
        (dolist (version (list 2 0 "1" :null))
          (ert-info ((format "token %S, schemaVersion %S"
                             (if (stringp bad) (length bad) bad) version))
            (gmacs-test-server--with-ws (state)
              (should (gmacs-test-server--ws-wait-open state))
              (gmacs-test-server--ws-send
               state (list :type "hello" :token bad :schemaVersion version
                           :client "ert" :seq 1))
              (should (gmacs-test-server--wait-until
                       (lambda () (gmacs-test-server--ws-closed-p state))))
              (gmacs-test-server--pump 0.1)
              (let ((messages (plist-get state :messages)))
                (should (= 1 (length messages)))
                (should (equal "error" (plist-get (car messages) :type)))
                (should (equal "bad-token" (plist-get (car messages) :code)))
                (should (eq t (plist-get (car messages) :fatal)))
                ;; Nothing in the reply names a schema version.
                (should-not (string-match-p
                             "schema"
                             (downcase (json-serialize (car messages))))))
              (should-not (gmacs-test-call 'gmacs-server-clients)))))))))

(ert-deftest gmacs-test-server-ws-shapeless-first-frame-closed ()
  "A first frame that is JSON but not a typed object closes, with no reply.
An array, a scalar, an empty object and an object with no `type' are all
\"anything but hello\" (API.org 6.3): the connection is closed and the
peer is told nothing, exactly as for a typed message."
  (gmacs-test-require-api 'gmacs-server-clients)
  (gmacs-test-server--with-patient-server
    (dolist (frame '("[1,2]" "[]" "7" "\"hello\"" "true" "null" "{}"
                     "{\"seq\":1}" "{\"type\":7,\"seq\":1}"
                     "{\"type\":null}" "[{\"type\":\"hello\"}]"))
      (ert-info ((format "first frame %s" frame))
        (gmacs-test-server--with-ws (state)
          (should (gmacs-test-server--ws-wait-open state))
          (websocket-send-text (plist-get state :ws) frame)
          (should (gmacs-test-server--wait-until
                   (lambda () (gmacs-test-server--ws-closed-p state))))
          (gmacs-test-server--pump 0.1)
          (should-not (plist-get state :messages))
          (should-not (gmacs-test-call 'gmacs-server-clients)))))))

(ert-deftest gmacs-test-server-ws-non-hello-first-closed ()
  "Any message other than hello before authenticating closes, no reply."
  (gmacs-test-require-api 'gmacs-server-clients)
  (gmacs-test-server--with-patient-server
    (dolist (first (list (list :type "attach" :buffer "*scratch*" :seq 1)
                         (list :type "ping")
                         (list :type "eval" :form "(+ 1 2)" :seq 1)
                         (list :type "invoke" :command "ignore"
                               :args [] :pos :null :buffer "*scratch*")))
      (ert-info ((format "first message %s" (plist-get first :type)))
        (gmacs-test-server--with-ws (state)
          (should (gmacs-test-server--ws-wait-open state))
          (gmacs-test-server--ws-send state first)
          (should (gmacs-test-server--wait-until
                   (lambda () (gmacs-test-server--ws-closed-p state))))
          (gmacs-test-server--pump 0.1)
          (should-not (plist-get state :messages))
          (should-not (gmacs-test-call 'gmacs-server-clients)))))
    (ert-info ("a frame that is not JSON at all")
      (gmacs-test-server--with-ws (state)
        (should (gmacs-test-server--ws-wait-open state))
        (websocket-send-text (plist-get state :ws) "not json")
        (should (gmacs-test-server--wait-until
                 (lambda () (gmacs-test-server--ws-closed-p state))))
        (should-not (plist-get state :messages))))))

(ert-deftest gmacs-test-server-ws-hello-deadline ()
  "A connection that never says hello is closed after `gmacs-hello-timeout'.
A connection that authenticates in time is not: its deadline is cancelled."
  (gmacs-test-require-api 'gmacs-server-clients)
  (let ((gmacs-hello-timeout 0.5))
    (gmacs-test-server--with-quiet-server
      (gmacs-test-server--with-ws (state)
        (should (gmacs-test-server--ws-wait-open state))
        (let ((opened (float-time)))
          (should (gmacs-test-server--wait-until
                   (lambda () (gmacs-test-server--ws-closed-p state))
                   4.0))
          (ert-info ("closed by the deadline, not straight away")
            (should (>= (- (float-time) opened) 0.35))))
        (should-not (plist-get state :messages))
        (should-not (gmacs-test-call 'gmacs-server-clients)))
      (ert-info ("a client that did say hello outlives the deadline")
        (gmacs-test-server--with-ws (state)
          (gmacs-test-server--authenticated-client state)
          (gmacs-test-server--pump 1.2)
          (should-not (gmacs-test-server--ws-closed-p state))
          (should (= 1 (length (gmacs-test-call 'gmacs-server-clients)))))))))

(ert-deftest gmacs-test-server-ws-origin ()
  "A foreign Origin is refused even with the right token; local ones pass."
  (gmacs-test-require-api 'gmacs-server-clients)
  (gmacs-test-server--with-patient-server
    (let ((port (gmacs-test-server--http-port)))
      (dolist (origin (list nil "null"
                            (format "http://127.0.0.1:%d" port)
                            (format "http://localhost:%d" port)))
        (ert-info ((format "accepted Origin %S" origin))
          (gmacs-test-server--with-ws
              (state (and origin (list (cons "Origin" origin))))
            (gmacs-test-server--authenticated-client state)
            (should-not (gmacs-test-server--ws-closed-p state)))))
      (dolist (origin (list "http://evil.example"
                            (format "https://127.0.0.1:%d" port)
                            (format "https://localhost:%d" port)
                            (format "http://127.0.0.1:%d"
                                    (gmacs-test-server--ws-port))
                            (format "http://evil.example:%d" port)))
        (ert-info ((format "refused Origin %S" origin))
          (gmacs-test-server--with-ws (state (list (cons "Origin" origin)))
            (when (gmacs-test-server--ws-wait-open state)
              (ignore-errors
                (gmacs-test-server--hello state (gmacs-test-server-token))))
            (should (gmacs-test-server--wait-until
                     (lambda () (gmacs-test-server--ws-closed-p state))))
            (should-not (gmacs-test-server--ws-find state "ready"))
            (should-not (gmacs-test-call 'gmacs-server-clients))))))))

;;;; 6.7 Clients and sending

(defun gmacs-test-server--probes (state)
  "Return the :probe value of every probe message STATE received, in order."
  (delq nil (mapcar (lambda (m) (plist-get m :probe))
                    (plist-get state :messages))))

(defun gmacs-test-server--probe (probe)
  "Return a harmless server-to-client message tagged with PROBE."
  (list :type "pong" :generatedAt 1 :probe probe))

(defun gmacs-test-server--wait-probe (states probe)
  "Wait until one of STATES has received PROBE; return that state or nil."
  (gmacs-test-server--wait-until
   (lambda () (seq-find (lambda (state)
                          (member probe (gmacs-test-server--probes state)))
                        states))))

(ert-deftest gmacs-test-server-send-broadcast-close-client ()
  "Send reaches exactly its client, broadcast reaches all, close deregisters.
A send to a closed client returns nil instead of signalling, and the
closed client no longer counts towards a broadcast."
  (gmacs-test-require-api 'gmacs-server-clients 'gmacs-server-send
                          'gmacs-server-broadcast 'gmacs-server-close-client
                          'gmacs-server-client-for-websocket)
  (gmacs-test-server--with-quiet-server
    (gmacs-test-server--with-ws (a)
      (gmacs-test-server--with-ws (b)
        (gmacs-test-server--authenticated-client a)
        (gmacs-test-server--authenticated-client b)
        (let* ((clients (gmacs-test-call 'gmacs-server-clients))
               (target (car clients))
               (target-state nil)
               (other-state nil))
          (should (= 2 (length clients)))
          (should-not (equal (plist-get (car clients) :id)
                             (plist-get (cadr clients) :id)))
          (ert-info ("send reaches one client and only that one")
            (should (eq t (gmacs-test-call 'gmacs-server-send target
                                           (gmacs-test-server--probe "one"))))
            (setq target-state (gmacs-test-server--wait-probe (list a b) "one"))
            (should target-state)
            (setq other-state (if (eq target-state a) b a))
            (gmacs-test-server--pump 0.1)
            (should (equal '("one") (gmacs-test-server--probes target-state)))
            (should-not (gmacs-test-server--probes other-state)))
          (ert-info ("broadcast reaches every client and counts them")
            (should (eql 2 (gmacs-test-call 'gmacs-server-broadcast
                                            (gmacs-test-server--probe "all"))))
            (should (gmacs-test-server--wait-until
                     (lambda ()
                       (and (member "all" (gmacs-test-server--probes a))
                            (member "all" (gmacs-test-server--probes b)))))))
          (ert-info ("close-client deregisters and closes the socket")
            (should (eq t (gmacs-test-call 'gmacs-server-close-client target
                                           "test")))
            (should (equal (list (plist-get (cadr clients) :id))
                           (mapcar (lambda (c) (plist-get c :id))
                                   (gmacs-test-call 'gmacs-server-clients))))
            (should-not (gmacs-test-call 'gmacs-server-client-for-websocket
                                         (plist-get target :ws)))
            (should (gmacs-test-server--wait-until
                     (lambda () (gmacs-test-server--ws-closed-p target-state))))
            (should-not (gmacs-test-server--ws-closed-p other-state)))
          (ert-info ("a send to the closed client fails quietly")
            (let ((warning-minimum-log-level :emergency)
                  (warning-minimum-level :emergency))
              (should-not (gmacs-test-call 'gmacs-server-send target
                                           (gmacs-test-server--probe "dead")))))
          (ert-info ("broadcast now reaches only the survivor")
            (should (eql 1 (gmacs-test-call 'gmacs-server-broadcast
                                            (gmacs-test-server--probe "last"))))
            (should (gmacs-test-server--wait-until
                     (lambda () (member "last" (gmacs-test-server--probes
                                                other-state)))))
            (should-not (member "dead" (gmacs-test-server--probes
                                        target-state)))
            (should-not (member "last" (gmacs-test-server--probes
                                        target-state)))))))))

(ert-deftest gmacs-test-server-broadcast-attached-targets-attached-clients ()
  "`gmacs-server-broadcast-attached' reaches only clients attached to BUFFER.
Before any attachment it sends nothing; after one client attaches to the
buffer through the protocol, exactly that client receives it."
  (gmacs-test-require-api 'gmacs-server-clients
                          'gmacs-server-broadcast-attached
                          'gmacs-protocol-handle)
  (let ((buffer (generate-new-buffer "gmacs-test-server-attached")))
    (unwind-protect
        (gmacs-test-server--with-quiet-server
          (gmacs-test-server--with-ws (a)
            (gmacs-test-server--with-ws (b)
              (gmacs-test-server--authenticated-client a)
              (gmacs-test-server--authenticated-client b)
              (ert-info ("nobody is attached yet")
                (should (eql 0 (gmacs-test-call
                                'gmacs-server-broadcast-attached buffer
                                (gmacs-test-server--probe "none"))))
                (gmacs-test-server--pump 0.1)
                (should-not (gmacs-test-server--probes a))
                (should-not (gmacs-test-server--probes b)))
              (gmacs-test-server--ws-send
               a (list :type "attach" :buffer (buffer-name buffer) :seq 2))
              (should (gmacs-test-server--ws-wait-type a "model"))
              (ert-info ("only the attached client receives it")
                (should (eql 1 (gmacs-test-call
                                'gmacs-server-broadcast-attached buffer
                                (gmacs-test-server--probe "attached"))))
                (should (gmacs-test-server--wait-probe (list a) "attached"))
                (gmacs-test-server--pump 0.1)
                (should-not (gmacs-test-server--probes b)))
              (ert-info ("another buffer reaches nobody")
                (should (eql 0 (gmacs-test-call
                                'gmacs-server-broadcast-attached
                                (get-buffer-create " *gmacs-test-other*")
                                (gmacs-test-server--probe "other"))))))))
      (when (get-buffer " *gmacs-test-other*")
        (kill-buffer " *gmacs-test-other*"))
      (gmacs-test--kill-buffer-quietly buffer))))

;;;; 6.8 The command filter

(ert-deftest gmacs-test-server-command-filter-empty-hook-allows ()
  "With no filter functions every command is allowed."
  (let ((gmacs-command-filter-functions nil))
    (should (eq t (gmacs-test-call 'gmacs-server-command-allowed-p
                                   'forward-char '(1))))
    (should (eq t (gmacs-test-call 'gmacs-server-command-allowed-p
                                   'delete-file '("/tmp/x"))))))

(ert-deftest gmacs-test-server-command-filter-allowing-and-denying ()
  "Every function must allow; the first denial wins and stops the walk."
  (let* ((seen nil)
         (allow (lambda (command args)
                  (push (list 'allow command args) seen)
                  'yes))
         (deny-delete (lambda (command _args)
                        (push (list 'deny command) seen)
                        (not (eq command 'delete-file))))
         (never (lambda (_command _args)
                  (push 'never seen)
                  t)))
    (ert-info ("an allowing function: allowed, normalised to t")
      (let ((gmacs-command-filter-functions (list allow)))
        (setq seen nil)
        (should (eq t (gmacs-test-call 'gmacs-server-command-allowed-p
                                       'forward-char '(2))))
        (should (equal '((allow forward-char (2))) seen))))
    (ert-info ("a denying function: denied for its command only")
      (let ((gmacs-command-filter-functions (list allow deny-delete)))
        (should-not (gmacs-test-call 'gmacs-server-command-allowed-p
                                     'delete-file '("/tmp/x")))
        (should (eq t (gmacs-test-call 'gmacs-server-command-allowed-p
                                       'forward-char nil)))))
    (ert-info ("a denial stops the walk")
      (let ((gmacs-command-filter-functions (list deny-delete never)))
        (setq seen nil)
        (should-not (gmacs-test-call 'gmacs-server-command-allowed-p
                                     'delete-file nil))
        (should-not (memq 'never seen))))))

(ert-deftest gmacs-test-server-command-filter-signal-denies ()
  "A filter function that signals denies the command and does not escape."
  (let ((gmacs-command-filter-functions
         (list (lambda (_command _args) (error "Filter exploded"))
               (lambda (_command _args) t)))
        (warning-minimum-log-level :emergency)
        (warning-minimum-level :emergency)
        (result 'unset))
    (setq result (gmacs-test-call 'gmacs-server-command-allowed-p
                                  'forward-char nil))
    (should-not result))
  (ert-info ("a signal after an allowing function still denies")
    (let ((gmacs-command-filter-functions
           (list (lambda (_command _args) t)
                 (lambda (_command _args) (signal 'wrong-type-argument
                                                  '(stringp 1)))))
          (warning-minimum-log-level :emergency)
          (warning-minimum-level :emergency))
      (should-not (gmacs-test-call 'gmacs-server-command-allowed-p
                                   'forward-char nil)))))

;;;; 6.3, 7.5 Stopping

(ert-deftest gmacs-test-server-stop-removes-everything ()
  "Stop closes both listeners, every client and connection, and the timers.
A pending WebSocket, an authenticated one, an idle HTTP connection and,
when the protocol layer is loaded, a scheduled render are all live when
`gmacs-server-stop' runs; none of them may survive it."
  (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-stop
                          'gmacs-server-running-p 'gmacs-server-clients)
  (ert-info ("precondition: no package timer is pending before the start")
    (should-not (gmacs-test-server--describe-timers
                 (gmacs-test-server--gmacs-timers))))
  (let ((buffer (generate-new-buffer "gmacs-test-server-render"))
        (idle nil) (pending nil) (authed nil)
        (http-port nil) (ws-port nil))
    (unwind-protect
        (progn
          (gmacs-test-server--with-quiet-server
            (setq http-port (gmacs-test-server--http-port)
                  ws-port (gmacs-test-server--ws-port))
            (setq idle (make-network-process
                        :name "gmacs-test-http-idle" :host "127.0.0.1"
                        :service http-port :family 'ipv4 :coding 'binary
                        :noquery t :buffer nil :filter #'ignore
                        :sentinel #'ignore))
            (setq pending (gmacs-test-server--ws-connect))
            (setq authed (gmacs-test-server--ws-connect))
            (should (gmacs-test-server--ws-wait-open pending))
            (gmacs-test-server--authenticated-client authed)
            (should (= 1 (length (gmacs-test-call 'gmacs-server-clients))))
            (when (fboundp 'gmacs-protocol-notify-change)
              ;; Attach, edit, and notify: a render is now scheduled.
              (gmacs-test-server--ws-send
               authed (list :type "attach" :buffer (buffer-name buffer)
                            :seq 2))
              (gmacs-test-server--wait-until
               (lambda () (or (gmacs-test-server--ws-find authed "model")
                              (gmacs-test-server--ws-find authed "error"))))
              (with-current-buffer buffer (insert "changed"))
              (funcall 'gmacs-protocol-notify-change buffer)
              (ert-info ("precondition: a render is now scheduled")
                (should (seq-find (lambda (timer)
                                    (eq (timer--function timer)
                                        'gmacs-protocol-render-dirty))
                                  (append timer-list timer-idle-list)))))
            (should (gmacs-test-server--server-processes)))
          ;; `gmacs-test-with-server' has now called `gmacs-server-stop'.
          ;; Timers are checked first, before any wait below pumps the
          ;; event loop: an idle render timer could otherwise fire and
          ;; hide its own leak.
          (should-not (gmacs-test-server--describe-timers
                       (gmacs-test-server--gmacs-timers)))
          (should-not (gmacs-test-call 'gmacs-server-running-p))
          (should-not (gmacs-test-call 'gmacs-server-clients))
          (should-not (gmacs-test-server-http-port))
          (should-not (gmacs-test-server-ws-port))
          (should-not (gmacs-test-server-token))
          (should (gmacs-test-server--wait-until
                   (lambda () (and (gmacs-test-server--ws-closed-p pending)
                                   (gmacs-test-server--ws-closed-p authed)
                                   (not (process-live-p idle))))))
          (should-not (mapcar #'process-name
                              (gmacs-test-server--server-processes)))
          (should-not (gmacs-test-server--describe-timers
                       (gmacs-test-server--gmacs-timers)))
          (ert-info ("both ports now refuse connections")
            (dolist (port (list http-port ws-port))
              (should-error (delete-process
                             (make-network-process
                              :name "gmacs-test-http-probe" :host "127.0.0.1"
                              :service port :family 'ipv4 :noquery t
                              :buffer nil :filter #'ignore
                              :sentinel #'ignore))
                            :type 'file-error))))
      (when pending (gmacs-test-server--ws-dispose pending))
      (when authed (gmacs-test-server--ws-dispose authed))
      (when (processp idle) (delete-process idle))
      ;; Never let a leaked package timer poison the rest of the run.
      (mapc #'cancel-timer (gmacs-test-server--gmacs-timers))
      (gmacs-test--kill-buffer-quietly buffer))))

(ert-deftest gmacs-test-server-stop-survives-broken-state ()
  "Stop still removes the HTTP listener when the WS listener died first.
Also: stopping twice, and stopping when nothing runs, both return t."
  (gmacs-test-require-api 'gmacs-server-stop 'gmacs-server-running-p)
  (should (eq t (gmacs-test-call 'gmacs-server-stop)))
  (gmacs-test-server--with-quiet-server
    (let ((ws (seq-filter #'gmacs-test--gmacs-websocket-listener-p
                          (process-list))))
      (should (= 1 (length ws)))
      (delete-process (car ws))
      (should-not (gmacs-test-call 'gmacs-server-running-p))
      (should (eq t (gmacs-test-call 'gmacs-server-stop)))
      (should (eq t (gmacs-test-call 'gmacs-server-stop)))
      (should-not (gmacs-test-server--server-processes)))))

;;;; Regression: fatal hello errors echo seq; the upgrade has a deadline

(ert-deftest gmacs-test-server-ws-fatal-hello-errors-echo-seq ()
  "`bad-token' and `schema-mismatch' answer a `hello' and echo its seq.
API.org 7.1: the seq of a client message is echoed on every message sent
in direct response to it, and the fatal refusal of a `hello' is one."
  (gmacs-test-server--with-patient-server
    (ert-info ("bad-token")
      (gmacs-test-server--with-ws (state)
        (should (gmacs-test-server--ws-wait-open state))
        (gmacs-test-server--ws-send
         state (list :type "hello" :token "wrong" :schemaVersion 1
                     :client "ert" :seq 41))
        (should (gmacs-test-server--ws-wait-type state "error"))
        (let ((reply (gmacs-test-server--ws-find state "error")))
          (should (equal "bad-token" (plist-get reply :code)))
          (should (eq t (plist-get reply :fatal)))
          (should (equal 41 (plist-get reply :seq))))))
    (ert-info ("schema-mismatch")
      (gmacs-test-server--with-ws (state)
        (should (gmacs-test-server--ws-wait-open state))
        (gmacs-test-server--ws-send
         state (list :type "hello" :token (gmacs-test-server-token)
                     :schemaVersion 2 :client "ert" :seq 42))
        (should (gmacs-test-server--ws-wait-type state "error"))
        (let ((reply (gmacs-test-server--ws-find state "error")))
          (should (equal "schema-mismatch" (plist-get reply :code)))
          (should (eq t (plist-get reply :fatal)))
          (should (equal 42 (plist-get reply :seq))))))
    (ert-info ("a hello with no seq is refused with a null seq")
      (gmacs-test-server--with-ws (state)
        (should (gmacs-test-server--ws-wait-open state))
        (gmacs-test-server--ws-send
         state (list :type "hello" :token "wrong" :schemaVersion 1
                     :client "ert"))
        (should (gmacs-test-server--ws-wait-type state "error"))
        (should (eq :null (plist-get (gmacs-test-server--ws-find state "error")
                                     :seq)))))))

(defun gmacs-test-server--raw-ws-connection ()
  "Open a plain TCP connection to the WebSocket listener and return it."
  (make-network-process :name "gmacs-test-ws-raw" :host "127.0.0.1"
                        :service (gmacs-test-server--ws-port) :family 'ipv4
                        :noquery t :buffer nil :coding 'binary
                        :filter #'ignore :sentinel #'ignore))

(ert-deftest gmacs-test-server-ws-unfinished-upgrade-has-a-deadline ()
  "A connection that never completes its upgrade request is closed.
The hello deadline starts only once the upgrade is complete, so a peer
that sends half a header block, or nothing at all, would otherwise hold
a descriptor on the WebSocket listener for as long as it liked.  Both
are closed after `gmacs-hello-timeout', and not straight away."
  (gmacs-test-require-api 'gmacs-server-stop)
  (let ((gmacs-hello-timeout 0.5))
    (gmacs-test-server--with-quiet-server
      (let ((partial nil) (silent nil))
        (unwind-protect
            (let ((opened (float-time)))
              (setq partial (gmacs-test-server--raw-ws-connection))
              (setq silent (gmacs-test-server--raw-ws-connection))
              (process-send-string partial "GET / HTTP/1.1\r\nHost: x\r\n")
              (gmacs-test-server--pump 0.15)
              (ert-info ("still open before the deadline")
                (should (process-live-p partial))
                (should (process-live-p silent)))
              (should (gmacs-test-server--wait-until
                       (lambda () (and (not (process-live-p partial))
                                       (not (process-live-p silent))))
                       4.0))
              (should (>= (- (float-time) opened) 0.35))
              (ert-info ("nothing is left waiting")
                (should-not (symbol-value 'gmacs--ws-upgrading))
                (should-not (gmacs-test-server--gmacs-timers))))
          (when (processp partial) (delete-process partial))
          (when (processp silent) (delete-process silent))))
      (ert-info ("a client that upgrades and says hello is not affected")
        (gmacs-test-server--with-ws (state)
          (gmacs-test-server--authenticated-client state)
          (gmacs-test-server--pump 1.2)
          (should-not (gmacs-test-server--ws-closed-p state))))))
  (ert-info ("stop leaves no deadline and no watcher behind")
    (gmacs-test-server--with-patient-server
      (let ((raw (gmacs-test-server--raw-ws-connection)))
        (unwind-protect
            (progn
              (gmacs-test-server--pump 0.15)
              (should (symbol-value 'gmacs--ws-upgrading))
              (gmacs-test-call 'gmacs-server-stop)
              (should-not (symbol-value 'gmacs--ws-upgrading))
              (should-not (gmacs-test-server--gmacs-timers))
              (should-not (memq 'gmacs--ws-watch-accepts
                                (get-variable-watchers
                                 'websocket-server-websockets))))
          (delete-process raw))))))

(ert-deftest gmacs-test-server-ws-upgrade-request-size-is-capped ()
  "An upgrade request longer than `gmacs-http-max-header-bytes' is closed.
The websocket library keeps everything an unfinished request sends; the
WebSocket listener applies the cap the HTTP listener already has."
  (gmacs-test-server--with-patient-server
    (let ((raw (gmacs-test-server--raw-ws-connection)))
      (unwind-protect
          (progn
            (process-send-string
             raw (concat "GET / HTTP/1.1\r\nHost: x\r\nX-Pad: "
                         (make-string (* 2 (symbol-value
                                            'gmacs-http-max-header-bytes))
                                      ?a)))
            (should (gmacs-test-server--wait-until
                     (lambda () (not (process-live-p raw))) 4.0)))
        (delete-process raw)))))

(provide 'gmacs-test-server)

;;; gmacs-test-server.el ends here
