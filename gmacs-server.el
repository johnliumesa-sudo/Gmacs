;;; gmacs-server.el --- Loopback HTTP and WebSocket transport for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>
;; Maintainer: John Liu <John.Liu@mesaaz.gov>
;; URL: https://github.com/johnliumesa-sudo/Gmacs

;; This file is part of Gmacs.

;;; Commentary:

;; The transport half of Gmacs, and all of its security.  Two loopback
;; listeners run side by side, on two unrelated OS-assigned ports:
;;
;;   1. An HTTP listener Gmacs implements itself with `make-network-process'.
;;      It serves exactly the files inside the package's `assets/' directory
;;      and nothing else.  There is no arbitrary-file endpoint, and there must
;;      never be one.
;;   2. A WebSocket listener created with `websocket-server' from the
;;      `websocket' package, which carries the live channel.  Message dispatch
;;      belongs to `gmacs-protocol.el'; this file only authenticates a
;;      connection and hands decoded messages over.
;;
;; The already-installed general-purpose elisp web server is deliberately not
;; used, and none of its symbols is referenced anywhere in this package.  The
;; reason is recorded in DESIGN.org section 9: that package keeps its bind
;; address in a single global variable, and the user's init.el sets that
;; variable to "0.0.0.0" for org-roam-ui, commented "Force the server to
;; listen to Tailscale/LAN".  A Gmacs built on it would therefore inherit the
;; setting and bind to every interface, Tailscale included, with no error and
;; a perfectly working GUI -- arbitrary elisp execution published to the
;; tailnet.  Gmacs owns its own listener so that cannot happen, and the
;; invariant test greps these sources to keep it that way.
;;
;; The defences, in the order an attacker meets them:
;;
;;   * Both listeners are bound with the literal string "127.0.0.1", written
;;     at the call site.  It is never read from a variable, so no
;;     configuration change anywhere can move the bind.
;;   * Every accepted peer is re-checked at accept time with
;;     `gmacs-server-loopback-peer-p', independently of the bind, so a future
;;     refactor of the bind cannot silently open the server.
;;   * The HTTP `Host' header must be exactly "127.0.0.1:PORT" or
;;     "localhost:PORT".  This is the DNS-rebinding defence, and it matters
;;     more than the bind does: a malicious page can resolve its own domain to
;;     127.0.0.1 and the request then genuinely originates locally.
;;   * `Origin', when present on HTTP and always on the WebSocket, must match
;;     the same two hosts over plain http.  An https origin is forged -- there
;;     is no TLS here.
;;   * A 256-bit token, regenerated on every start, is required on the page
;;     load and again in the WebSocket `hello' message, within a deadline.
;;   * Every command the browser asks for passes through
;;     `gmacs-command-filter-functions', which defaults to allow-all.
;;
;; Every process filter, sentinel, timer and websocket callback in this file
;; wraps its whole body in `condition-case'.  A bug in Gmacs must not wedge
;; the user's daemon (DESIGN.org D2), and `gmacs-server-stop' must tear the
;; listeners down even when the server is already in a broken state.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url-util)
(require 'websocket)
(require 'gmacs-core)
(require 'gmacs-settings)
(require 'gmacs-session)

(declare-function gmacs-protocol-handle "gmacs-protocol" (client message))

;;;; Internal state

(defvar gmacs--http-process nil
  "The HTTP listener process, or nil when Gmacs is not running.")

(defvar gmacs--ws-process nil
  "The WebSocket listener process, or nil when Gmacs is not running.")

(defvar gmacs--http-connections nil
  "List of live HTTP connection processes accepted by the listener.")

(defvar gmacs--server-token nil
  "The current session token, or nil.
Never logged, never messaged, never written anywhere but the 0600
session file.")

(defvar gmacs--clients nil
  "List of authenticated client plists, newest first.
Each is (:ws WEBSOCKET :id STRING :buffer BUFFER-OR-NIL :model MODEL-OR-NIL
:advanced BOOL :opened FLOAT).  Every key is present from creation, so
`plist-put' by another module mutates in place and this list sees it.")

(defvar gmacs--ws-pending nil
  "List of (:ws WEBSOCKET :timer TIMER :opened FLOAT) awaiting `hello'.")

(defvar gmacs--ws-upgrading nil
  "List of (WEBSOCKET . TIMER) for connections that have not upgraded yet.
A connection is here from the moment the WebSocket listener accepts it
until its HTTP upgrade request is complete, when it moves to
`gmacs--ws-pending', or until TIMER closes it.")

(defvar gmacs--client-counter 0
  "Counter used to mint client ids such as \"c3\".")

(defconst gmacs--bootstrap-placeholder "__GMACS_BOOTSTRAP__"
  "The literal string `assets/index.html' carries exactly once.
It is replaced at serve time, and only for the \"/\" route, with
`gmacs-server-bootstrap-json'.")

(defconst gmacs--http-connection-idle 10
  "Seconds an HTTP connection may stay open without completing a request.")

(defconst gmacs--http-linger 5
  "Seconds to wait after replying before forcibly deleting a connection.")

(defconst gmacs--http-asset-routes '("/gmacs.css" "/gmacs.js")
  "The request paths answered with a file from `assets/', byte for byte.
Together with \"/\" and \"/favicon.ico\" this is the whole route table of
API.org section 6.2; every other path is answered 404.")

(defvar gmacs--server-stop-functions nil
  "Functions `gmacs-server-stop' calls, with no arguments, as it tears down.
This is how a module layered above the transport releases what it scheduled
on the server's behalf -- the protocol layer's render timer above all --
without this file requiring that module, which the load order forbids.  Each
function is called under its own guard: one that signals is logged and the
rest still run, and the listeners are closed regardless.")

(defvar gmacs-command-filter-functions nil
  "Abnormal hook consulted before any command requested by the browser runs.
Each function is called with two arguments, COMMAND (a symbol) and ARGS (a
list).  Returning nil denies the command; any other value permits it.  The
default value is nil, which permits everything -- this is the user's own
editor, not a sandbox.

A user who wants to deny, say, `delete-file' from the GUI adds a function
here.  Gmacs publishes a hook rather than inventing a policy language.")

;;;; Settings access, defensively

;; These `defcustom's live in gmacs-settings.el, which this file requires.
;; They are read through accessors so that a partially loaded package still
;; refuses connections safely rather than signalling inside a process filter.

(defun gmacs--http-max-header-bytes ()
  "Return the maximum size in bytes of an acceptable HTTP header block."
  (let ((n (bound-and-true-p gmacs-http-max-header-bytes)))
    (if (and (integerp n) (> n 0)) n 8192)))

(defun gmacs--hello-timeout ()
  "Return the number of seconds a client has to send a valid `hello'."
  (let ((n (bound-and-true-p gmacs-hello-timeout)))
    (if (and (numberp n) (> n 0)) n 5.0)))

(defun gmacs--advanced-p ()
  "Return non-nil when Advanced mode is active."
  (and (fboundp 'gmacs-settings-advanced-p)
       (gmacs-settings-advanced-p)
       t))

;;;; Token

(defun gmacs-server-generate-token ()
  "Return a fresh 64-character lowercase hex token, 256 bits of entropy.
Read from /dev/urandom when that is readable, and otherwise derived with
`secure-hash' from several locally varying quantities."
  (or (gmacs--token-from-urandom)
      (secure-hash 'sha256
                   (format "%s%s%s%s"
                           (emacs-pid)
                           (float-time)
                           (random most-positive-fixnum)
                           (recent-keys)))))

(defun gmacs--token-from-urandom ()
  "Return 64 hex characters read from /dev/urandom, or nil on any failure."
  (condition-case nil
      (when (file-readable-p "/dev/urandom")
        (with-temp-buffer
          (set-buffer-multibyte nil)
          ;; A start position is rejected on a character device, so only the
          ;; end position is passed.  Verified on Emacs 31.1.
          (insert-file-contents-literally "/dev/urandom" nil nil 32)
          (let ((bytes (buffer-string)))
            (when (= (length bytes) 32)
              (mapconcat (lambda (b) (format "%02x" b)) bytes "")))))
    (error nil)))

(defun gmacs-server-token ()
  "Return the current session token string, or nil when not running."
  gmacs--server-token)

(defun gmacs-server-token-valid-p (string)
  "Return t when STRING is the current session token.
Comparison checks the length first and then compares every character
without exiting early on the first difference, so it leaks no information
about how much of a guess was correct."
  (let ((token gmacs--server-token))
    (and (stringp string)
         (stringp token)
         (= (length string) (length token))
         (let ((diff 0)
               (i 0)
               (n (length token)))
           (while (< i n)
             (setq diff (logior diff (logxor (aref string i) (aref token i))))
             (setq i (1+ i)))
           (= diff 0)))))

;;;; Ports and addresses

(defun gmacs--process-port (process)
  "Return the TCP port PROCESS is bound to, or nil."
  (condition-case nil
      (when (process-live-p process)
        (let ((service (process-contact process :service)))
          (cond
           ((integerp service) service)
           ((and (stringp service) (string-match-p "\\`[0-9]+\\'" service))
            (string-to-number service))
           (t (let ((local (process-contact process :local)))
                (and (vectorp local)
                     (> (length local) 0)
                     (aref local (1- (length local)))))))))
    (error nil)))

(defun gmacs-server-http-port ()
  "Return the port of the HTTP listener, or nil when it is not running."
  (gmacs--process-port gmacs--http-process))

(defun gmacs-server-ws-port ()
  "Return the port of the WebSocket listener, or nil when it is not running."
  (gmacs--process-port gmacs--ws-process))

(defun gmacs-server-local-address (&optional which)
  "Return the bound address vector of a listener as `process-contact' reports it.
WHICH is the symbol `http' (the default) or `ws'.  The value is the vector
from (process-contact PROC :local), such as [127 0 0 1 57330], or nil when
that listener is not running.  The loopback invariant test asserts on this."
  (let ((process (if (eq which 'ws) gmacs--ws-process gmacs--http-process)))
    (condition-case nil
        (when (process-live-p process)
          (process-contact process :local))
      (error nil))))

(defun gmacs-server-loopback-peer-p (process)
  "Return t when PROCESS is a connection whose peer address is loopback.
The peer must be exactly 127.0.0.1 or exactly ::1.  Anything else, an
unreadable contact, a nil remote address or a non-process argument returns
nil.  This fails closed on purpose: it is the accept-time check that holds
even if the bind address is ever changed by mistake."
  (condition-case nil
      (let ((remote (and (processp process) (process-contact process :remote))))
        (cond
         ((not (vectorp remote)) nil)
         ;; IPv4: [A B C D PORT]
         ((= (length remote) 5)
          (and (eq (aref remote 0) 127)
               (eq (aref remote 1) 0)
               (eq (aref remote 2) 0)
               (eq (aref remote 3) 1)
               t))
         ;; IPv6: eight groups plus the port.  Only ::1 counts.
         ((= (length remote) 9)
          (and (eq (aref remote 0) 0)
               (eq (aref remote 1) 0)
               (eq (aref remote 2) 0)
               (eq (aref remote 3) 0)
               (eq (aref remote 4) 0)
               (eq (aref remote 5) 0)
               (eq (aref remote 6) 0)
               (eq (aref remote 7) 1)
               t))
         (t nil)))
    (error nil)))

;;;; Host and Origin validation

(defun gmacs-server-valid-host-p (host)
  "Return t when HOST is an acceptable HTTP Host header value.
Only \"127.0.0.1:PORT\" and \"localhost:PORT\", where PORT is the port the
HTTP listener is actually bound to, are accepted.  A bare host with no port,
a different port, \"[::1]:PORT\", any other name, nil and the empty string
are all rejected.

Binding to loopback is not by itself a defence against DNS rebinding: a
malicious page can resolve an attacker-controlled name to 127.0.0.1, and the
request then genuinely originates from this machine.  The Host header is
what distinguishes the two cases."
  (let ((port (gmacs-server-http-port)))
    (and (stringp host)
         (integerp port)
         (or (string= host (format "127.0.0.1:%d" port))
             (string= host (format "localhost:%d" port)))
         t)))

(defun gmacs-server-valid-origin-p (origin &optional process)
  "Return t when ORIGIN is an acceptable Origin header value.
ORIGIN is the raw header value, or nil when the request carried none.

Accepted: \"http://127.0.0.1:PORT\" and \"http://localhost:PORT\" for the
HTTP listener's own port.  Also accepted: no origin at all, or the literal
string \"null\", provided the peer is loopback -- a non-browser client such
as the ERT websocket client sends no Origin, and the integration tests have
to be able to connect.

Rejected: everything else, and in particular an https origin of either host,
because there is no TLS here and such an origin can only be forged.

PROCESS, when given, is the connection the origin arrived on and is checked
with `gmacs-server-loopback-peer-p'.  When it is omitted the peer has
already been verified at accept time."
  (let ((port (gmacs-server-http-port)))
    (cond
     ((not (integerp port)) nil)
     ;; Only a wholly absent Origin or the literal "null" counts as "no
     ;; origin".  An empty string is neither, and is refused here; an empty
     ;; `Origin:' header never arrives as one, because the websocket library
     ;; reports a header with no value as nil.
     ((or (null origin) (equal origin "null"))
      (if process (gmacs-server-loopback-peer-p process) t))
     ((not (stringp origin)) nil)
     ((or (string= origin (format "http://127.0.0.1:%d" port))
          (string= origin (format "http://localhost:%d" port)))
      t)
     (t nil))))

;;;; Assets

(defvar gmacs--server-file (or load-file-name buffer-file-name)
  "Absolute name of this file, captured at load time.
Used to locate `assets/' when the package is not yet on `load-path'.")

(defun gmacs-server-asset-directory ()
  "Return the absolute directory name, with a trailing slash, of `assets/'.
Located next to `gmacs.el' when that library is findable, and otherwise next
to this file, so the directory resolves in a checkout as well as in an
installed package."
  (let* ((library (ignore-errors (locate-library "gmacs")))
         (base (or (and library (file-name-directory library))
                   (and gmacs--server-file
                        (file-name-directory gmacs--server-file)))))
    (and base (file-name-as-directory (expand-file-name "assets" base)))))

(defun gmacs--asset-file (path)
  "Return the absolute file inside `assets/' named by PATH, or nil.
PATH is a decoded request path such as \"/gmacs.css\".  It is servable only
when it is a single path segment of [A-Za-z0-9._-] characters, resolves to a
regular file whose directory is exactly the asset directory, and whose
`file-truename' is still inside the asset directory, so a symlink cannot
point out of it.  Every other input, including \"..\", any embedded slash,
any \"~\" and any percent-encoded separator, yields nil."
  (condition-case nil
      (let ((dir (gmacs-server-asset-directory)))
        (when (and dir
                   (stringp path)
                   (string-match-p "\\`/[A-Za-z0-9._-]*\\'" path))
          (let* ((rel (substring path 1))
                 (file (and (not (string-empty-p rel))
                            (expand-file-name rel dir))))
            (when (and file
                       (string= (file-name-directory file) dir)
                       (file-exists-p file)
                       (file-regular-p file))
              (let ((true-dir (file-name-as-directory (file-truename dir)))
                    (true-file (file-truename file)))
                (and (string-prefix-p true-dir true-file)
                     (string= (file-name-directory true-file) true-dir)
                     file))))))
    (error nil)))

(defun gmacs--mime-type (file)
  "Return the MIME type string to serve FILE as."
  (let ((extension (downcase (or (file-name-extension file) ""))))
    (cond
     ((string= extension "html") "text/html; charset=utf-8")
     ((string= extension "css") "text/css; charset=utf-8")
     ((string= extension "js") "text/javascript; charset=utf-8")
     ((string= extension "svg") "image/svg+xml")
     (t "application/octet-stream"))))

(defun gmacs--read-file-bytes (file)
  "Return the contents of FILE as a unibyte string of its exact bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun gmacs-server-serve-asset (path)
  "Return a response plist for the asset named by PATH.
The value is (:status 200 :type MIME :body BYTES) when PATH names a regular
file inside `assets/', and (:status 404 :type TYPE :body BYTES) otherwise.

BODY is a unibyte string of the file's exact bytes.  Assets are served byte
for byte: the static scan that proves no shipped asset references an external
URL reads the files on disk, and would prove nothing about what the browser
received if the server were free to rewrite them.  The sole exception is the
bootstrap substitution in `index.html', which the \"/\" route performs on the
value returned here."
  (let ((file (gmacs--asset-file path)))
    (if (null file)
        (list :status 404
              :type "text/plain; charset=utf-8"
              :body "Not Found")
      (condition-case err
          (list :status 200
                :type (gmacs--mime-type file)
                :body (gmacs--read-file-bytes file))
        (error
         (gmacs-log 'warn "Gmacs could not read asset %s: %S" file err)
         (list :status 404
               :type "text/plain; charset=utf-8"
               :body "Not Found"))))))

;;;; Bootstrap

(defun gmacs--html-escape-script (string)
  "Return STRING with every angle bracket escaped as a JSON unicode escape.
An unescaped \"</script\" inside the bootstrap JSON would end the element
early.  \\u003C and \\u003E are valid JSON and parse back to the brackets."
  (replace-regexp-in-string
   ">" "\\u003E"
   (replace-regexp-in-string "<" "\\u003C" string t t)
   t t))

(defun gmacs-server-bootstrap-plist ()
  "Return the plist the browser bootstraps itself from.
It carries the schema version, this daemon's name, both ports, the session
token, and the two presentation settings the first paint needs."
  (let ((http-port (gmacs-server-http-port))
        (ws-port (gmacs-server-ws-port))
        (theme (bound-and-true-p gmacs-theme)))
    (list :schemaVersion 1
          :daemon (or (bound-and-true-p server-name) "0")
          :httpPort (or http-port :null)
          :wsPort (or ws-port :null)
          :token (or gmacs--server-token :null)
          :advanced (if (gmacs--advanced-p) t :false)
          :theme (cond ((stringp theme) theme)
                       ((and theme (symbolp theme)) (symbol-name theme))
                       (t "auto")))))

(defun gmacs-server-bootstrap-json ()
  "Return the bootstrap plist as JSON, safe to place inside a script element."
  (gmacs--html-escape-script
   (gmacs-json-encode (gmacs-server-bootstrap-plist))))

(defun gmacs--serve-index ()
  "Return a response plist for the \"/\" route.
This is `assets/index.html' with its single bootstrap placeholder replaced.
Nothing else in the file is touched."
  (let ((response (gmacs-server-serve-asset "/index.html")))
    (if (/= (plist-get response :status) 200)
        response
      (let* ((body (plist-get response :body))
             (json (encode-coding-string (gmacs-server-bootstrap-json) 'utf-8)))
        (plist-put response :body
                   (replace-regexp-in-string
                    (regexp-quote gmacs--bootstrap-placeholder) json body t t))))))

;;;; URL

(defun gmacs-server-url ()
  "Return the URL of this daemon's GUI, token included, or nil.
The user never sees or types the token: `gmacs-start' hands this string
straight to `browse-url'."
  (let ((port (gmacs-server-http-port)))
    (and (integerp port)
         (stringp gmacs--server-token)
         (format "http://127.0.0.1:%d/?token=%s" port gmacs--server-token))))

;;;; HTTP request parsing

(defun gmacs--percent-decode (string)
  "Return STRING with percent escapes decoded, as UTF-8 text.
Encoded carriage returns and line feeds are left encoded, so a request
cannot smuggle a header separator through the path."
  (decode-coding-string (url-unhex-string string nil) 'utf-8))

(defun gmacs--parse-query (string)
  "Return the query STRING as an alist of decoded (NAME . VALUE) strings.
STRING is the part of the request target after the first question mark."
  (let ((result nil))
    (dolist (pair (split-string (or string "") "[&;]" t))
      (let* ((split (string-match "=" pair))
             (name (if split (substring pair 0 split) pair))
             (value (if split (substring pair (1+ split)) "")))
        (push (cons (gmacs--percent-decode
                     (replace-regexp-in-string "+" " " name t t))
                    (gmacs--percent-decode
                     (replace-regexp-in-string "+" " " value t t)))
              result)))
    (nreverse result)))

(defun gmacs--parse-headers (lines)
  "Return LINES parsed into an alist of (NAME . VALUE), or the symbol `invalid'.
NAME is downcased.  Obsolete line folding, a malformed field line, and a
repeated `Host' or `Content-Length' are all rejected rather than guessed at,
because every one of them is a request-smuggling primitive."
  (let ((headers nil)
        (invalid nil))
    (dolist (line lines)
      (cond
       (invalid nil)
       ((string-empty-p line) nil)
       ((string-match-p "\\`[ \t]" line) (setq invalid t))
       ((string-match
         "\\`\\([!#$%&'*+.^_`|~0-9A-Za-z-]+\\)[ \t]*:[ \t]*\\(.*?\\)[ \t]*\\'"
         line)
        (let ((name (downcase (match-string 1 line)))
              (value (match-string 2 line)))
          (if (and (assoc name headers)
                   (member name '("host" "content-length")))
              (setq invalid t)
            (push (cons name value) headers))))
       (t (setq invalid t))))
    (if invalid 'invalid (nreverse headers))))

(defun gmacs-server-parse-request (string)
  "Parse STRING, a complete HTTP request header block, into a plist.
The value is (:method METHOD :path PATH :query ALIST :headers ALIST :target
TARGET), or nil when STRING is not a complete, well-formed request.

METHOD is upcased.  PATH is the percent-decoded path with the query string
removed.  Query and header names are decoded and downcased respectively.
Anything malformed returns nil: a request this parser cannot read is
rejected, never guessed at."
  (condition-case nil
      (let ((end (and (stringp string) (string-match "\r\n\r\n" string))))
        (when end
          (let* ((lines (split-string (substring string 0 end) "\r\n"))
                 (request-line (car lines))
                 (headers (gmacs--parse-headers (cdr lines))))
            (when (and (stringp request-line)
                       (not (eq headers 'invalid))
                       (string-match
                        "\\`\\([A-Za-z]+\\) \\([^ \t]+\\) HTTP/1\\.[01]\\'"
                        request-line))
              (let* ((method (upcase (match-string 1 request-line)))
                     (target (match-string 2 request-line))
                     (split (string-match "\\?" target))
                     (raw-path (if split (substring target 0 split) target))
                     (raw-query (and split (substring target (1+ split))))
                     (path (gmacs--percent-decode raw-path)))
                (when (and (string-prefix-p "/" path)
                           (not (string-match-p "[\0-\037\177]" path)))
                  (list :method method
                        :path path
                        :query (gmacs--parse-query raw-query)
                        :headers headers
                        :target target)))))))
    (error nil)))

;;;; HTTP responses

(defun gmacs--http-status-text (status)
  "Return the reason phrase for the integer STATUS."
  (cond
   ((= status 200) "OK")
   ((= status 204) "No Content")
   ((= status 400) "Bad Request")
   ((= status 403) "Forbidden")
   ((= status 404) "Not Found")
   ((= status 405) "Method Not Allowed")
   ((= status 431) "Request Header Fields Too Large")
   ((= status 500) "Internal Server Error")
   (t "Error")))

(defun gmacs--http-csp ()
  "Return the Content-Security-Policy header value.
This is a second, runtime enforcement of the fully-local rule, alongside the
static scan of the shipped assets.  It contains no `unsafe-inline' for
scripts, which is why the bootstrap is a non-executing application/json
script element rather than an inline assignment."
  (let ((ws-port (gmacs-server-ws-port)))
    (concat "default-src 'none'; script-src 'self'; style-src 'self'; "
            "img-src 'self' data:; connect-src "
            (if (integerp ws-port)
                (format "ws://127.0.0.1:%d" ws-port)
              "'none'")
            "; font-src 'self'; base-uri 'none'; form-action 'none'; "
            "frame-ancestors 'none'")))

(defun gmacs--http-format-response (status type body)
  "Return a complete HTTP/1.1 response as a unibyte string.
STATUS is an integer, TYPE a MIME type string or nil, BODY a string or nil.
A multibyte BODY is encoded as UTF-8 first, so Content-Length always counts
the bytes actually written."
  (let* ((bytes (cond ((null body) "")
                      ((multibyte-string-p body) (encode-coding-string body 'utf-8))
                      (t body)))
         (head (list (format "HTTP/1.1 %d %s" status
                             (gmacs--http-status-text status)))))
    (when (and type (/= status 204))
      (push (concat "Content-Type: " type) head))
    ;; A 204 carries no body and must not announce a length.
    (unless (= status 204)
      (push (format "Content-Length: %d" (length bytes)) head))
    (push "Cache-Control: no-store" head)
    (push "X-Content-Type-Options: nosniff" head)
    (push "Referrer-Policy: no-referrer" head)
    (push (concat "Content-Security-Policy: " (gmacs--http-csp)) head)
    (push "Connection: close" head)
    (concat (encode-coding-string
             (concat (mapconcat #'identity (nreverse head) "\r\n") "\r\n\r\n")
             'utf-8)
            (if (= status 204) "" bytes))))

(defun gmacs--http-cancel-timer (process)
  "Cancel any pending guard timer on the HTTP connection PROCESS."
  (let ((timer (process-get process 'gmacs--timer)))
    (when (timerp timer)
      (cancel-timer timer))
    (process-put process 'gmacs--timer nil)))

(defun gmacs--http-reap (process)
  "Delete the HTTP connection PROCESS if it is somehow still alive."
  (condition-case nil
      (progn
        (gmacs--http-cancel-timer process)
        (gmacs--http-forget process)
        (when (process-live-p process)
          (delete-process process)))
    (error nil)))

(defun gmacs--http-forget (process)
  "Drop PROCESS from the list of live HTTP connections."
  (setq gmacs--http-connections (delq process gmacs--http-connections)))

(defun gmacs--http-reply (process status type body)
  "Send one HTTP response on PROCESS and half-close the connection.
STATUS is an integer, TYPE a MIME type string or nil, BODY a string or nil.
Replying twice on one connection is impossible: the first reply marks it."
  (condition-case err
      (unless (process-get process 'gmacs--answered)
        (process-put process 'gmacs--answered t)
        (process-put process 'gmacs--inbuf nil)
        (gmacs--http-cancel-timer process)
        (when (process-live-p process)
          (process-send-string process
                               (gmacs--http-format-response status type body))
          (ignore-errors (process-send-eof process))
          ;; The peer should close now.  If it does not, this does.
          (process-put process 'gmacs--timer
                       (run-at-time gmacs--http-linger nil
                                    #'gmacs--http-reap process))))
    (error
     (gmacs-log 'warn "Gmacs HTTP reply failed: %S" err)
     (ignore-errors (gmacs--http-reap process))))
  nil)

(defun gmacs--http-reply-text (process status text)
  "Send STATUS and the plain-text body TEXT on PROCESS."
  (gmacs--http-reply process status "text/plain; charset=utf-8" text))

;;;; HTTP listener callbacks

(defun gmacs--http-accept (_server connection _message)
  "Accept-time hook for the HTTP listener.
CONNECTION is the freshly accepted process.  A peer that is not loopback is
dropped here, before a single byte of its request is read, independently of
the address the listener is bound to."
  (condition-case err
      (if (not (gmacs-server-loopback-peer-p connection))
          (progn
            (gmacs-log 'warn "Gmacs refused a non-loopback HTTP peer: %S"
                       (ignore-errors (process-contact connection :remote)))
            (ignore-errors (delete-process connection)))
        (set-process-query-on-exit-flag connection nil)
        (process-put connection 'gmacs--inbuf nil)
        (process-put connection 'gmacs--answered nil)
        (push connection gmacs--http-connections)
        (process-put connection 'gmacs--timer
                     (run-at-time gmacs--http-connection-idle nil
                                  #'gmacs--http-reap connection)))
    (error
     (gmacs-log 'error "Gmacs HTTP accept failed: %S" err)
     (ignore-errors (delete-process connection))))
  nil)

(defun gmacs--http-filter (process string)
  "Accumulate STRING from PROCESS until a complete header block has arrived.
A request whose header block exceeds `gmacs-http-max-header-bytes' is
answered 431 and dropped.  A body is never read."
  (condition-case err
      (unless (process-get process 'gmacs--answered)
        (let ((accumulated (concat (or (process-get process 'gmacs--inbuf) "")
                                   string)))
          (process-put process 'gmacs--inbuf accumulated)
          (let ((end (string-match "\r\n\r\n" accumulated)))
            (cond
             ;; The size limit is checked before the terminator, so an
             ;; oversized block is refused whether or not it happens to have
             ;; arrived complete.
             ((> (length accumulated) (gmacs--http-max-header-bytes))
              (gmacs--http-reply-text process 431
                                      "Request Header Fields Too Large"))
             (end
              (process-put process 'gmacs--inbuf nil)
              (gmacs--http-dispatch process (substring accumulated 0 (+ end 4))))))))
    (error
     (gmacs-log 'error "Gmacs HTTP filter failed: %S" err)
     (ignore-errors
       (gmacs--http-reply-text process 500 "Internal Server Error"))))
  nil)

(defun gmacs--http-sentinel (process event)
  "Clean up after the HTTP connection PROCESS when EVENT reports it closed."
  (condition-case err
      (cond
       ((eq process gmacs--http-process)
        (unless (process-live-p process)
          (gmacs-log 'info "Gmacs HTTP listener stopped: %s"
                     (string-trim (or event "")))))
       ((not (process-live-p process))
        (gmacs--http-cancel-timer process)
        (gmacs--http-forget process)))
    (error (gmacs-log 'warn "Gmacs HTTP sentinel failed: %S" err)))
  nil)

(defun gmacs--http-dispatch (process raw)
  "Answer the request in RAW, a complete header block, on PROCESS.
Every refusal here is deliberate.  The order is Host first, because that is
the DNS-rebinding gate; then Origin when one is present; then the method and
the refusal to read a body; then the route."
  (let* ((request (gmacs-server-parse-request raw))
         (headers (and request (plist-get request :headers)))
         (method (and request (plist-get request :method)))
         (path (and request (plist-get request :path)))
         (query (and request (plist-get request :query))))
    (cond
     ((null request)
      (gmacs--http-reply-text process 400 "Bad Request"))
     ((not (gmacs-server-valid-host-p (cdr (assoc "host" headers))))
      (gmacs-log 'warn "Gmacs rejected HTTP request with Host %S"
                 (cdr (assoc "host" headers)))
      (gmacs--http-reply-text process 403 "Forbidden"))
     ((and (assoc "origin" headers)
           (not (gmacs-server-valid-origin-p (cdr (assoc "origin" headers))
                                             process)))
      (gmacs-log 'warn "Gmacs rejected HTTP request with Origin %S"
                 (cdr (assoc "origin" headers)))
      (gmacs--http-reply-text process 403 "Forbidden"))
     ((not (equal method "GET"))
      (gmacs--http-reply-text process 405 "Method Not Allowed"))
     ;; v1 answers GET only, one request per connection, and never reads a
     ;; body.  Announcing one is therefore an error rather than something to
     ;; skip over, which would leave bytes in the pipe.
     ((or (assoc "content-length" headers) (assoc "transfer-encoding" headers))
      (gmacs--http-reply-text process 405 "Method Not Allowed"))
     ;; The route table is closed (API.org 6.2).  "/" is the only door to
     ;; the bootstrapped page; "/index.html" is not a second one.
     ((equal path "/")
      (if (not (gmacs-server-token-valid-p (cdr (assoc "token" query))))
          (progn
            (gmacs-log 'warn "Gmacs rejected a page load with a bad token")
            (gmacs--http-reply-text process 403 "Forbidden"))
        (let ((response (gmacs--serve-index)))
          (gmacs--http-reply process
                             (plist-get response :status)
                             (plist-get response :type)
                             (plist-get response :body)))))
     ((equal path "/favicon.ico")
      (gmacs--http-reply process 204 nil nil))
     ((member path gmacs--http-asset-routes)
      ;; The static assets carry no secret and are referenced by the page
      ;; without a token, so only the page load itself is token-gated.  There
      ;; is no endpoint here that serves anything outside `assets/'.
      (let ((response (gmacs-server-serve-asset path)))
        (gmacs--http-reply process
                           (plist-get response :status)
                           (plist-get response :type)
                           (plist-get response :body))))
     (t
      ;; Anything else is 404, whatever happens to sit in `assets/'.  A file
      ;; there is not a route until it is listed above.
      (gmacs--http-reply-text process 404 "Not Found")))))

;;;; Clients

(defun gmacs-server-clients ()
  "Return the list of authenticated client plists."
  gmacs--clients)

(defun gmacs-server-client-for-websocket (ws)
  "Return the authenticated client plist whose socket is WS, or nil."
  (seq-find (lambda (client) (eq (plist-get client :ws) ws)) gmacs--clients))

(defun gmacs-server-send (client plist)
  "Send PLIST to CLIENT as one JSON text frame.
Return t on success and nil on failure.  A dead socket is logged and the
client is dropped; this never signals to the caller, because its callers are
process filters and timers."
  (condition-case err
      (let ((ws (plist-get client :ws)))
        (if (not (and ws (websocket-openp ws)))
            (progn (gmacs-server-close-client client "socket closed") nil)
          (websocket-send-text ws (gmacs-json-encode plist))
          t))
    (error
     (gmacs-log 'warn "Gmacs could not send to client %s: %S"
                (plist-get client :id) err)
     (ignore-errors (gmacs-server-close-client client "send failed"))
     nil)))

(defun gmacs-server-broadcast (plist)
  "Send PLIST to every authenticated client.  Return the number sent."
  (let ((count 0))
    (dolist (client (copy-sequence gmacs--clients))
      (when (gmacs-server-send client plist)
        (setq count (1+ count))))
    count))

(defun gmacs-server-broadcast-attached (buffer plist)
  "Send PLIST to every client attached to BUFFER.  Return the number sent.
BUFFER may be a buffer or a buffer name."
  (let ((target (if (bufferp buffer) buffer (get-buffer buffer)))
        (count 0))
    (when target
      (dolist (client (copy-sequence gmacs--clients))
        (when (and (eq (plist-get client :buffer) target)
                   (gmacs-server-send client plist))
          (setq count (1+ count)))))
    count))

(defun gmacs-server-close-client (client &optional reason)
  "Close CLIENT's socket and deregister it.  Return t.
REASON is a short string used only in the log."
  (condition-case err
      (let ((ws (plist-get client :ws)))
        (setq gmacs--clients (delq client gmacs--clients))
        (gmacs-log 'info "Gmacs closed client %s%s"
                   (or (plist-get client :id) "?")
                   (if reason (format " (%s)" reason) ""))
        (when ws
          (ignore-errors (websocket-close ws))))
    (error (gmacs-log 'warn "Gmacs failed to close a client: %S" err)))
  t)

;;;; WebSocket listener callbacks

(defun gmacs--ws-pending-entry (ws)
  "Return the pending-connection entry for WS, or nil."
  (seq-find (lambda (entry) (eq (plist-get entry :ws) ws)) gmacs--ws-pending))

(defun gmacs--ws-forget-pending (ws)
  "Drop WS from the pending list and cancel its hello deadline."
  (let ((entry (gmacs--ws-pending-entry ws)))
    (when entry
      (let ((timer (plist-get entry :timer)))
        (when (timerp timer) (cancel-timer timer)))
      (setq gmacs--ws-pending (delq entry gmacs--ws-pending)))))

(defun gmacs--ws-hello-expired (ws)
  "Close WS because it never sent a valid `hello' in time."
  (condition-case err
      (progn
        (gmacs--ws-forget-pending ws)
        (gmacs-log 'warn "Gmacs closed a websocket that never said hello")
        (ignore-errors (websocket-close ws)))
    (error (gmacs-log 'warn "Gmacs hello deadline failed: %S" err)))
  nil)

(defun gmacs--ws-reject (ws code message &optional seq)
  "Send one fatal error with CODE and MESSAGE to WS, then close it.
SEQ, when an integer, is the `seq' of the message being refused and is
echoed; a refusal that answers no message carries a null `seq'."
  (condition-case nil
      (when (websocket-openp ws)
        (websocket-send-text
         ws (gmacs-json-encode (list :type "error"
                                     :code code
                                     :message message
                                     :detail :null
                                     :seq (if (integerp seq) seq :null)
                                     :fatal t))))
    (error nil))
  (gmacs--ws-forget-pending ws)
  (ignore-errors (websocket-close ws))
  nil)

;; The hello deadline starts in `gmacs--ws-open', which the websocket
;; library calls only once a complete, valid upgrade request has arrived.  A
;; connection that never finishes that request never gets there.  The three
;; functions below cover the time before it: a deadline from the moment of
;; accept, and a cap on how much an unfinished request may send.
;;
;; The library offers no accept callback, so the accept is seen through the
;; one thing it does at that moment, which is add the new websocket to
;; `websocket-server-websockets'.

(defun gmacs--ws-drop-upgrading (ws reason)
  "Close WS, which never completed its upgrade, and forget it.
REASON is a short string for the log."
  (condition-case err
      (let ((entry (assq ws gmacs--ws-upgrading)))
        (when entry
          (when (timerp (cdr entry)) (cancel-timer (cdr entry)))
          (setq gmacs--ws-upgrading (delq entry gmacs--ws-upgrading)))
        (when (eq (websocket-ready-state ws) 'connecting)
          (gmacs-log 'warn "Gmacs closed a websocket connection: %s" reason)
          (ignore-errors (websocket-close ws))
          (let ((conn (websocket-conn ws)))
            (when (and (processp conn) (process-live-p conn))
              (ignore-errors (delete-process conn))))))
    (error (gmacs-log 'warn "Gmacs upgrade deadline failed: %S" err)))
  nil)

(defun gmacs--ws-upgrade-expired (ws)
  "Close WS if it still has not completed its upgrade request."
  (gmacs--ws-drop-upgrading ws "no upgrade request in time"))

(defun gmacs--ws-watch-accepts (_symbol newval operation where)
  "Start the upgrade deadline for each websocket just accepted.
A variable watcher on `websocket-server-websockets'; NEWVAL is the list
about to be stored, OPERATION and WHERE as for `add-variable-watcher'.
Only connections accepted by the Gmacs listener are touched."
  (condition-case err
      (when (and (eq operation 'set) (null where)
                 (processp gmacs--ws-process))
        (dolist (ws newval)
          (when (and (eq (websocket-server-conn ws) gmacs--ws-process)
                     (eq (websocket-ready-state ws) 'connecting)
                     (not (assq ws gmacs--ws-upgrading)))
            (push (cons ws (run-at-time (gmacs--hello-timeout) nil
                                        #'gmacs--ws-upgrade-expired ws))
                  gmacs--ws-upgrading))))
    (error (gmacs-log 'warn "Gmacs could not arm an upgrade deadline: %S" err)))
  nil)

(defun gmacs--ws-filter (process output)
  "Hand OUTPUT from the connection PROCESS to the websocket library.
Before the upgrade is complete the request is held to
`gmacs-http-max-header-bytes', the same cap the HTTP listener applies;
a longer one is closed unanswered.  Afterwards this adds nothing."
  (let ((ws (process-get process :websocket)))
    (if (and ws
             (eq (websocket-ready-state ws) 'connecting)
             (> (+ (length (websocket-inflight-input ws)) (length output))
                (gmacs--http-max-header-bytes))
             ;; A request that is complete within the cap is the library's
             ;; to judge, whatever follows it in the same read.
             (not (let ((end (string-match "\r\n\r\n"
                                           (concat (websocket-inflight-input ws)
                                                   output))))
                    (and end (<= (+ end 4) (gmacs--http-max-header-bytes))))))
        (gmacs--ws-drop-upgrading ws "upgrade request too large")
      (websocket-server-filter process output))))

(defun gmacs--ws-open (ws)
  "Admit the websocket WS as a pending, unauthenticated connection.
The peer is re-checked for loopback here, independently of the bind, and the
Origin is checked because the Host header of the upgrade request is not
reachable through the websocket library.  A connection that does not send a
valid `hello' within `gmacs-hello-timeout' seconds is closed with no reply,
which makes the deadline equivalent to rejecting at upgrade time.  The time
before this function runs, while the upgrade request is still arriving, has
its own deadline; see `gmacs--ws-watch-accepts'."
  (let ((entry (assq ws gmacs--ws-upgrading)))
    (when entry
      (when (timerp (cdr entry)) (cancel-timer (cdr entry)))
      (setq gmacs--ws-upgrading (delq entry gmacs--ws-upgrading))))
  (condition-case err
      (cond
       ((not (gmacs-server-loopback-peer-p (websocket-conn ws)))
        (gmacs-log 'warn "Gmacs refused a non-loopback websocket peer")
        (gmacs--ws-reject ws "bad-peer" "Connections are accepted from this machine only."))
       ((not (gmacs-server-valid-origin-p (websocket-origin ws)
                                          (websocket-conn ws)))
        (gmacs-log 'warn "Gmacs refused a websocket with Origin %S"
                   (websocket-origin ws))
        (gmacs--ws-reject ws "bad-origin" "This page is not allowed to connect."))
       (t
        (push (list :ws ws
                    :timer (run-at-time (gmacs--hello-timeout) nil
                                        #'gmacs--ws-hello-expired ws)
                    :opened (float-time))
              gmacs--ws-pending)))
    (error
     (gmacs-log 'error "Gmacs websocket open failed: %S" err)
     (ignore-errors (websocket-close ws))))
  nil)

(defun gmacs--ws-authenticate (ws message)
  "Complete the handshake for the pending websocket WS with MESSAGE.
MESSAGE is a decoded `hello'.  On success the client is registered and the
message is handed to the protocol layer, which answers `ready', `settings'
and `buffers' in that order."
  (let ((token (plist-get message :token))
        (version (plist-get message :schemaVersion)))
    (cond
     ;; Token first: a peer without it learns nothing else, not even which
     ;; schema version this daemon speaks (API.org 6.3).
     ((not (gmacs-server-token-valid-p token))
      (gmacs-log 'warn "Gmacs refused a websocket with an invalid token")
      (gmacs--ws-reject ws "bad-token" "Session token rejected."
                        (plist-get message :seq)))
     ((not (equal version 1))
      (gmacs-log 'warn "Gmacs refused a client with schemaVersion %S" version)
      (gmacs--ws-reject ws "schema-mismatch"
                        "This browser speaks a different schema version."
                        (plist-get message :seq)))
     (t
      (gmacs--ws-forget-pending ws)
      (setq gmacs--client-counter (1+ gmacs--client-counter))
      (let ((client (list :ws ws
                          :id (format "c%d" gmacs--client-counter)
                          :buffer nil
                          :model nil
                          :advanced (gmacs--advanced-p)
                          :opened (float-time))))
        (push client gmacs--clients)
        (gmacs-log 'info "Gmacs accepted client %s" (plist-get client :id))
        (if (fboundp 'gmacs-protocol-handle)
            (gmacs-protocol-handle client message)
          ;; The protocol layer is what answers a `hello'.  Without it the
          ;; transport is still usable on its own, and says so, rather than
          ;; leaving the browser unable to tell acceptance from silence.
          (gmacs-server-send client
                             (list :type "ready"
                                   :seq (or (plist-get message :seq) :null)
                                   :schemaVersion 1
                                   :daemon (or (bound-and-true-p server-name) "0")
                                   :version "0.1.0"
                                   :advanced (if (gmacs--advanced-p) t :false)))))))))

(defun gmacs--ws-message (ws frame)
  "Handle FRAME from the websocket WS.
Before a successful `hello', only a `hello' is read and anything else closes
the connection with no reply.  Afterwards the decoded message is handed to
the protocol layer, which owns dispatch."
  (condition-case err
      (let ((client (gmacs-server-client-for-websocket ws)))
        (if (not (eq (websocket-frame-opcode frame) 'text))
            (unless client
              (gmacs--ws-forget-pending ws)
              (ignore-errors (websocket-close ws)))
          (let* ((text (websocket-frame-text frame))
                 (message (condition-case nil (gmacs-json-decode text)
                            (error nil)))
                 (type (and (listp message) (plist-get message :type))))
            (cond
             ;; Unauthenticated.
             ((null client)
              (cond
               ((null (gmacs--ws-pending-entry ws))
                (ignore-errors (websocket-close ws)))
               ((equal type "hello")
                (gmacs--ws-authenticate ws message))
               (t
                ;; Closed with no reply: an unauthenticated peer learns
                ;; nothing about why.
                (gmacs--ws-forget-pending ws)
                (ignore-errors (websocket-close ws)))))
             ;; Authenticated.
             ((null message)
              (gmacs-server-send client
                                 (list :type "error"
                                       :code "internal"
                                       :message "Message was not valid JSON."
                                       :detail :null
                                       :seq :null
                                       :fatal :false)))
             ((fboundp 'gmacs-protocol-handle)
              (gmacs-protocol-handle client message))
             (t
              (gmacs-server-send client
                                 (list :type "error"
                                       :code "unknown-type"
                                       :message "This daemon has no protocol layer loaded."
                                       :detail (if (stringp type) type :null)
                                       :seq (or (plist-get message :seq) :null)
                                       :fatal :false)))))))
    (error (gmacs-log 'error "Gmacs websocket message failed: %S" err)))
  nil)

(defun gmacs--ws-close (ws)
  "Deregister the websocket WS after it has closed."
  (condition-case err
      (let ((client (gmacs-server-client-for-websocket ws))
            (upgrading (assq ws gmacs--ws-upgrading)))
        (when upgrading
          (when (timerp (cdr upgrading)) (cancel-timer (cdr upgrading)))
          (setq gmacs--ws-upgrading (delq upgrading gmacs--ws-upgrading)))
        (gmacs--ws-forget-pending ws)
        (when client
          (setq gmacs--clients (delq client gmacs--clients))
          (gmacs-log 'info "Gmacs client %s disconnected"
                     (plist-get client :id))))
    (error (gmacs-log 'warn "Gmacs websocket close failed: %S" err)))
  nil)

(defun gmacs--ws-error (ws type error)
  "Log ERROR raised by the websocket WS during the callback named TYPE."
  (condition-case nil
      (gmacs-log 'warn "Gmacs websocket error in %s for client %s: %S"
                 type
                 (or (plist-get (gmacs-server-client-for-websocket ws) :id) "?")
                 error)
    (error nil))
  nil)

;;;; The command filter

(defun gmacs-server-command-allowed-p (command args)
  "Return t when COMMAND with ARGS is permitted by the browser command filter.
Every function in `gmacs-command-filter-functions' is called with COMMAND, a
symbol, and ARGS, a list.  The command is permitted only when all of them
return non-nil; an empty hook permits everything.  A function that signals is
treated as a denial and logged, so the filter fails closed."
  (let ((allowed t))
    (dolist (function gmacs-command-filter-functions)
      (when allowed
        (setq allowed
              (condition-case err
                  (and (funcall function command args) t)
                (error
                 (gmacs-log 'warn "Gmacs command filter %S signalled, denying %S: %S"
                            function command err)
                 nil)))))
    (and allowed t)))

;;;; Start and stop

(defun gmacs-server-running-p ()
  "Return t when both the HTTP and the WebSocket listener are live."
  (and (processp gmacs--http-process)
       (process-live-p gmacs--http-process)
       (processp gmacs--ws-process)
       (process-live-p gmacs--ws-process)
       t))

(defun gmacs--check-index ()
  "Signal `gmacs-error' when `index.html' exists but cannot be bootstrapped.
A page served without the bootstrap substitution can never connect, so that
is a startup failure rather than something to discover in the browser.  A
missing `index.html' is only a warning: the transport is complete without the
front end, and the \"/\" route answers 404 until the assets are present."
  (let* ((directory (gmacs-server-asset-directory))
         (index (and directory (expand-file-name "index.html" directory))))
    (cond
     ((or (null index) (not (file-readable-p index)))
      (gmacs-log 'warn "Gmacs has no readable assets/index.html at %s"
                 (or index "<unknown>")))
     ((not (string-match-p (regexp-quote gmacs--bootstrap-placeholder)
                           (gmacs--read-file-bytes index)))
      (gmacs-error "Asset index.html does not contain %s"
                   gmacs--bootstrap-placeholder)))))

(defun gmacs-server-start (&optional http-port ws-port)
  "Start both loopback listeners and return (:http PORT :ws PORT :token TOKEN).
HTTP-PORT and WS-PORT force a particular port and exist for the test suite;
when they are omitted the operating system assigns both.  Calling this while
the server is already running changes nothing and returns the current values.

A fresh token is generated on every real start.  Both listeners are bound to
the literal address 127.0.0.1, written at the call site and never read from a
variable, so no configuration can move the bind off loopback."
  (if (gmacs-server-running-p)
      (list :http (gmacs-server-http-port)
            :ws (gmacs-server-ws-port)
            :token gmacs--server-token)
    (gmacs--check-index)
    ;; Leave nothing behind from a half-started previous attempt.
    (gmacs-server-stop)
    (setq gmacs--server-token (gmacs-server-generate-token))
    (condition-case err
        (setq gmacs--http-process
              (make-network-process
               :name     "gmacs-http"
               :server   t
               :host     "127.0.0.1"
               :service  (or http-port t)
               :family   'ipv4
               :coding   'binary
               :noquery  t
               :log      #'gmacs--http-accept
               :filter   #'gmacs--http-filter
               :sentinel #'gmacs--http-sentinel))
      (error
       (setq gmacs--http-process nil)
       (setq gmacs--server-token nil)
       (gmacs-error "Gmacs could not bind an HTTP listener on 127.0.0.1: %S" err)))
    (condition-case err
        (setq gmacs--ws-process
              (websocket-server
               (or ws-port 0)
               :host       "127.0.0.1"
               :on-open    #'gmacs--ws-open
               :on-message #'gmacs--ws-message
               :on-close   #'gmacs--ws-close
               :on-error   #'gmacs--ws-error))
      (error
       (setq gmacs--ws-process nil)
       (ignore-errors (delete-process gmacs--http-process))
       (setq gmacs--http-process nil)
       (setq gmacs--server-token nil)
       (gmacs-error "Gmacs could not bind a WebSocket listener on 127.0.0.1: %S"
                    err)))
    (set-process-query-on-exit-flag gmacs--http-process nil)
    (ignore-errors (set-process-query-on-exit-flag gmacs--ws-process nil))
    ;; Accepted connections inherit the listener's filter, so this is what
    ;; every one of them runs.  Neither step is what makes the listener
    ;; safe to reach -- the token is -- so a failure is logged, not fatal.
    (condition-case err
        (progn
          (set-process-filter gmacs--ws-process #'gmacs--ws-filter)
          (add-variable-watcher 'websocket-server-websockets
                                #'gmacs--ws-watch-accepts))
      (error (gmacs-log 'warn "Gmacs could not guard websocket upgrades: %S"
                        err)))
    ;; The registry is how the other daemons' GUIs find this one.  Failing to
    ;; write it costs the daemon switcher, not the server, so it warns rather
    ;; than aborting a listener that is already up.
    (condition-case err
        (when (fboundp 'gmacs-session-register)
          (gmacs-session-register (gmacs-server-http-port)
                                  (gmacs-server-ws-port)
                                  gmacs--server-token))
      (error (gmacs-log 'warn "Gmacs could not register its session: %S" err)))
    (gmacs-log 'info "Gmacs listening on 127.0.0.1 http %s ws %s"
               (gmacs-server-http-port) (gmacs-server-ws-port))
    (list :http (gmacs-server-http-port)
          :ws (gmacs-server-ws-port)
          :token gmacs--server-token)))

(defun gmacs-server-stop ()
  "Stop both listeners, close every connection, and return t.
Safe to call when nothing is running, and safe to call when the server is in
a broken state: every step is guarded on its own and the step after a failed
step still runs.  A `gmacs-stop' that signalled halfway through would leave a
listener behind, which is the one failure the user cannot recover from
without restarting the daemon."
  (dolist (client (copy-sequence gmacs--clients))
    (ignore-errors (gmacs-server-close-client client "server stopping")))
  (setq gmacs--clients nil)
  (dolist (entry (copy-sequence gmacs--ws-pending))
    (ignore-errors
      (let ((timer (plist-get entry :timer)))
        (when (timerp timer) (cancel-timer timer)))
      (websocket-close (plist-get entry :ws))))
  (setq gmacs--ws-pending nil)
  (ignore-errors
    (remove-variable-watcher 'websocket-server-websockets
                             #'gmacs--ws-watch-accepts))
  (dolist (entry (copy-sequence gmacs--ws-upgrading))
    (ignore-errors
      (when (timerp (cdr entry)) (cancel-timer (cdr entry)))))
  (setq gmacs--ws-upgrading nil)
  (ignore-errors
    (when (processp gmacs--ws-process)
      (websocket-server-close gmacs--ws-process)))
  (ignore-errors
    (when (and (processp gmacs--ws-process)
               (process-live-p gmacs--ws-process))
      (delete-process gmacs--ws-process)))
  (setq gmacs--ws-process nil)
  (dolist (connection (copy-sequence gmacs--http-connections))
    (ignore-errors (gmacs--http-cancel-timer connection))
    (ignore-errors (when (process-live-p connection)
                     (delete-process connection))))
  (setq gmacs--http-connections nil)
  ;; Belt and braces: anything the accept hook never got to record.
  (ignore-errors
    (dolist (process (process-list))
      (when (and (string-prefix-p "gmacs-http" (process-name process))
                 (not (eq process gmacs--http-process)))
        (ignore-errors (delete-process process)))))
  (ignore-errors
    (when (processp gmacs--http-process)
      (delete-process gmacs--http-process)))
  (setq gmacs--http-process nil)
  (ignore-errors
    (when (fboundp 'gmacs-session-unregister)
      (gmacs-session-unregister)))
  (setq gmacs--server-token nil)
  (setq gmacs--client-counter 0)
  ;; Last, because closing a client above can itself kill a buffer and so
  ;; schedule one more render through the buffer-list hook.  Idle timers
  ;; cannot fire in the middle of this function, so cancelling here leaves
  ;; nothing pending.  Each function is guarded on its own.
  (dolist (function (copy-sequence gmacs--server-stop-functions))
    (condition-case err
        (funcall function)
      (error
       (ignore-errors
         (gmacs-log 'warn "Gmacs stop function %S failed: %S" function err)))))
  t)

(provide 'gmacs-server)

;;; gmacs-server.el ends here
