;;; gmacs.el --- A friendly graphical interface for a running Emacs daemon  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>
;; Maintainer: John Liu <John.Liu@mesaaz.gov>
;; URL: https://github.com/johnliumesa-sudo/Gmacs
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (websocket "1.12"))
;; Keywords: convenience, tools, hypermedia

;; This file is part of Gmacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Gmacs serves a browser GUI for the Emacs daemon it runs in.  Emacs
;; computes a structured description of each buffer and ships it over a
;; loopback WebSocket; the browser only renders it and sends gestures back,
;; which run as the real Emacs commands.
;;
;; This file is the entry point and nothing more.  It requires every module
;; in the order of API.org section 1 and defines the handful of commands a
;; user actually types:
;;
;;   M-x gmacs-start     start both loopback listeners and open the browser
;;   M-x gmacs-open      reopen the browser tab, starting first if needed
;;   M-x gmacs-stop      tear everything down
;;   M-x gmacs-restart   stop, then start with a fresh port and token
;;   M-x gmacs-open-here show the GUI in an xwidget pane (gmacs-xwidget.el)
;;   M-x gmacs-version   report the version
;;
;; Ports are chosen by the operating system and the access token is
;; generated on every start, so there is nothing to configure: the URL
;; carrying the token is handed straight to `browse-url' and never shown.
;;
;; Every listener is bound to 127.0.0.1 only; see gmacs-server.el and
;; DESIGN.org section 9 for why that is enforced at the call site.

;;; Code:

(require 'cl-lib)

(defgroup gmacs nil
  "A friendly graphical interface for a running Emacs daemon."
  :group 'applications
  :prefix "gmacs-")

;; API.org section 1 load order.  Each module requires its own dependencies,
;; so listing them in that order loads every one exactly once.  Every module
;; but the xwidget pane is a hard dependency; the xwidget pane is optional
;; by DESIGN.org section 10, and its absence must cost nothing.
(require 'gmacs-core)
(require 'gmacs-settings)
(require 'gmacs-server)
(require 'gmacs-protocol)
(require 'gmacs-actions)
(require 'gmacs-procedural)
(require 'gmacs-chat)
(require 'gmacs-code)
(require 'gmacs-vcs)
(require 'gmacs-session)
(require 'gmacs-layout)
(require 'gmacs-export)
;; Soft, and guarded beyond `require''s NOERROR (which only covers a missing
;; file): a broken optional pane must never stop the rest of Gmacs loading.
(condition-case err
    (require 'gmacs-xwidget nil t)
  (error
   (display-warning 'gmacs
                    (format "Gmacs could not load its optional xwidget pane: %s"
                            (error-message-string err))
                    :warning)))
(require 'browse-url)


;;;; Internal state

(defconst gmacs--version "0.1.0"
  "The Gmacs version string, kept in step with the package header.")

(defvar gmacs--browse-function #'browse-url
  "Function called with the URL to show the GUI in a browser.
Defaults to `browse-url', so the user's `browse-url-browser-function'
decides which browser opens.  The test suite neutralises the browser by
binding `browse-url-browser-function' or this variable to `ignore'.")

(defvar gmacs--starting nil
  "Non-nil while `gmacs-start' is running, to make re-entry a no-op.
Loading `gmacs-custom-file' runs user code, and a settings file that
itself calls `gmacs-start' must not start a second pair of listeners.")


;;;; Internal helpers

(defun gmacs--redact (string &rest secrets)
  "Return STRING with the session token and every one of SECRETS removed.
Each non-empty string in SECRETS (typically a URL that carries the
token) is replaced by \"<redacted>\", as is the current session token,
any \"token=...\" query parameter and any run of 64 hex digits, the
token's shape.  Error messages from `browse-url', from a user's browser
function or from a failed write can echo the URL they were given, and
API.org 9.2 says the token is never an argument to `gmacs-log'.  A
non-string STRING yields \"\".  Never signals."
  (condition-case nil
      (if (not (stringp string))
          ""
        (let ((token (and (fboundp 'gmacs-server-token)
                          (ignore-errors (gmacs-server-token))))
              (result string))
          (dolist (secret (cons token secrets))
            (when (and (stringp secret) (> (length secret) 0))
              (setq result (string-replace secret "<redacted>" result))))
          (setq result (replace-regexp-in-string
                        "token=[^&#[:space:]\"']*" "token=<redacted>"
                        result t t))
          (replace-regexp-in-string "[0-9a-fA-F]\\{64\\}" "<redacted>"
                                    result t t)))
    (error "<unprintable error>")))

(defun gmacs--error-text (err &rest secrets)
  "Return the message of ERR with the token and SECRETS redacted.
ERR is a condition as bound by `condition-case'.  Never signals."
  (apply #'gmacs--redact
         (condition-case nil
             (error-message-string err)
           (error (format "%S" (car-safe err))))
         secrets))

(defun gmacs--browse (url)
  "Show URL in a browser through `gmacs--browse-function'.
Return non-nil when the browser was asked to open.  A browser that fails
to launch is logged and does not undo a server that is already up: the
user can still reach it with `gmacs-open'.  The logged reason has the
URL and the token redacted, because `browse-url' itself puts the URL
in its error message.  Never signals."
  (when (stringp url)
    (condition-case err
        (progn
          (funcall gmacs--browse-function url)
          t)
      (error
       (ignore-errors
         (gmacs-log 'warn "Gmacs could not open a browser: %s"
                    (gmacs--error-text err url)))
       nil))))

(defun gmacs--announce (format &rest args)
  "Show FORMAT with ARGS in the echo area when the user is watching.
The token is never an argument; see `gmacs--location'."
  (unless noninteractive
    (apply #'message format args)))

(defun gmacs--location ()
  "Return \"127.0.0.1:PORT\" for the HTTP listener, without the token.
This is the only form of the address that may be displayed or logged:
the user never sees or types the token (DESIGN.org section 9)."
  (let ((port (and (fboundp 'gmacs-server-http-port)
                   (ignore-errors (gmacs-server-http-port)))))
    (if (integerp port)
        (format "127.0.0.1:%d" port)
      "127.0.0.1")))

(defun gmacs--load-settings ()
  "Load the user's saved Gmacs settings from `gmacs-custom-file'.
A broken settings file is logged and skipped, because Gmacs must still
start with its defaults rather than refuse to run.  Never signals."
  (condition-case err
      (when (fboundp 'gmacs-settings-load)
        (gmacs-settings-load))
    (error
     (gmacs-log 'warn "Gmacs could not load its saved settings: %s"
                (gmacs--error-text err))
     nil)))

(defun gmacs--register-session ()
  "Write this daemon's entry in the session registry.  Never signals.
`gmacs-server-start' registers too; doing it again here is idempotent
and keeps the registry correct even if that step was skipped.  A failure
costs only the daemon switcher, so it warns rather than aborting."
  (condition-case err
      (when (and (fboundp 'gmacs-session-register)
                 (gmacs-running-p))
        (let ((http (gmacs-server-http-port))
              (ws (gmacs-server-ws-port))
              (token (gmacs-server-token)))
          (when (and (integerp http) (integerp ws) (stringp token))
            (gmacs-session-register http ws token))))
    (error
     (gmacs-log 'warn "Gmacs could not register its session: %s"
                (gmacs--error-text err))
     nil)))

(defun gmacs--install-hooks ()
  "Install the render hooks and this file's exit cleanup.  Never signals."
  (condition-case err
      (when (fboundp 'gmacs-protocol-install-hooks)
        (gmacs-protocol-install-hooks))
    (error
     (gmacs-log 'error "Gmacs could not install its render hooks: %s"
                (gmacs--error-text err))))
  (add-hook 'kill-emacs-hook #'gmacs--kill-emacs-cleanup))

(defun gmacs--kill-emacs-cleanup ()
  "Stop Gmacs as Emacs exits, so no stale session entry is left behind.
Runs from `kill-emacs-hook', where a signal would abort the exit, so
this never signals."
  (condition-case nil
      (gmacs-stop)
    (error nil)))

(defun gmacs--teardown-step (context function)
  "Call FUNCTION when it is defined, logging any failure under CONTEXT.
Never signals, so the next teardown step always runs (API.org 9.1)."
  (condition-case err
      (when (fboundp function)
        (funcall function))
    (error
     (ignore-errors
       (gmacs-log 'error "Gmacs could not %s: %s"
                  context (gmacs--error-text err))))))

(defun gmacs--start-listeners ()
  "Load settings, start both listeners, and wire everything up.
Return the URL.  Signals `gmacs-error' when Gmacs cannot start: the
listeners cannot be bound, or `gmacs-server-start' fails for any other
reason (such as an unusable index.html asset), or the server comes up
without a URL.  Everything already started is torn down first, and the
message never carries the token."
  (gmacs--load-settings)
  (condition-case err
      (gmacs-server-start)
    (error
     ;; Read the message before `gmacs-stop' clears the token it redacts.
     (let ((text (if (and (eq (car-safe err) 'gmacs-error)
                          (stringp (car-safe (cdr-safe err))))
                     (gmacs--redact (cadr err))
                   (format "Gmacs could not start its listeners: %s"
                           (gmacs--error-text err)))))
       (gmacs-stop)
       (gmacs-error "%s" text))))
  (unless (gmacs-running-p)
    (gmacs-stop)
    (gmacs-error "Gmacs could not start its listeners on 127.0.0.1"))
  (gmacs--register-session)
  (gmacs--install-hooks)
  (let ((url (gmacs-url)))
    (unless (stringp url)
      (gmacs-stop)
      (gmacs-error "Gmacs started but has no URL to open"))
    (gmacs-log 'info "Gmacs started on %s" (gmacs--location))
    url))


;;;; Public API (API.org section 10.1)

(defun gmacs-running-p ()
  "Return t when both the HTTP and the WebSocket listener are live."
  (and (fboundp 'gmacs-server-running-p)
       (ignore-errors (gmacs-server-running-p))
       t))

(defun gmacs-url ()
  "Return the URL of this daemon's GUI, or nil when Gmacs is not running.
The URL carries the session token, so it is meant for `browse-url' and
for the Advanced-mode copy-link button, never for a log."
  (let ((url (and (gmacs-running-p)
                  (fboundp 'gmacs-server-url)
                  (ignore-errors (gmacs-server-url)))))
    (and (stringp url) url)))

;;;###autoload
(defun gmacs-version ()
  "Return the Gmacs version string, and show it when called interactively."
  (interactive)
  (when (called-interactively-p 'interactive)
    (message "Gmacs %s" gmacs--version))
  gmacs--version)

;;;###autoload
(defun gmacs-start ()
  "Start Gmacs and open its GUI in the browser.  Return the URL.
Loads the saved settings from `gmacs-custom-file', starts the HTTP and
WebSocket listeners on 127.0.0.1 with operating-system-assigned ports and
a fresh token, registers this daemon in the session registry, installs
the render hooks, and finally hands the URL to `browse-url'.

Idempotent: when Gmacs is already running this only reopens the browser.

A nested call made while a start is already in progress (that is, from
the user's `gmacs-custom-file', which the outer call loads before the
listeners exist) starts nothing and returns `gmacs-url' as it stands,
which is nil until the listeners are up; the outer call goes on to
start Gmacs and returns the URL.  Every call that itself completes a
start returns the URL string.

Signals `gmacs-error' when Gmacs cannot start: when the listeners cannot
be bound, and also when the server fails to come up for another reason
\(for example an index.html asset without its bootstrap placeholder).
In every such case whatever had started is torn down first."
  (interactive)
  (if gmacs--starting
      (gmacs-url)
    (let ((gmacs--starting t)
          (fresh (not (gmacs-running-p)))
          url)
      (if fresh
          (setq url (gmacs--start-listeners))
        ;; Already running: make sure the hooks are in place (a bare
        ;; `gmacs-server-start' does not install them), then just reopen.
        (gmacs--install-hooks)
        (setq url (gmacs-url)))
      (gmacs--browse url)
      (when (called-interactively-p 'interactive)
        (gmacs--announce (if fresh
                             "Gmacs is running on %s"
                           "Gmacs is already running on %s")
                         (gmacs--location)))
      url)))

;;;###autoload
(defun gmacs-stop ()
  "Stop Gmacs and return t.
Closes every client, both listeners and the render timer, removes the
render hooks, and deletes this daemon's session registry entry.  Safe to
call when Gmacs is not running and when it is in a broken state: every
step is guarded on its own, and the step after a failed step still runs."
  (interactive)
  (let ((was-running (gmacs-running-p)))
    (gmacs--teardown-step "remove its render hooks" 'gmacs-protocol-remove-hooks)
    (gmacs--teardown-step "stop its listeners" 'gmacs-server-stop)
    (gmacs--teardown-step "remove its session entry" 'gmacs-session-unregister)
    ;; Closing clients inside `gmacs-server-stop' can schedule one more
    ;; render tick; removing the hooks again (idempotent) cancels it, so
    ;; no Gmacs timer survives a stop.
    (gmacs--teardown-step "cancel its render timer" 'gmacs-protocol-remove-hooks)
    (ignore-errors (remove-hook 'kill-emacs-hook #'gmacs--kill-emacs-cleanup))
    (when was-running
      (ignore-errors (gmacs-log 'info "Gmacs stopped")))
    (when (called-interactively-p 'interactive)
      (gmacs--announce (if was-running "Gmacs stopped" "Gmacs was not running"))))
  t)

;;;###autoload
(defun gmacs-restart ()
  "Stop Gmacs, start it again, and return the new URL.
The restart picks new ports and a new token, so any open tab is
disconnected and a new one is opened."
  (interactive)
  (gmacs-stop)
  (let ((url (gmacs-start)))
    (when (called-interactively-p 'interactive)
      (gmacs--announce "Gmacs restarted on %s" (gmacs--location)))
    url))

;;;###autoload
(defun gmacs-open ()
  "Open the Gmacs GUI in the browser and return its URL.
Starts Gmacs first when it is not running."
  (interactive)
  (if (not (gmacs-running-p))
      (gmacs-start)
    (gmacs--install-hooks)
    (let ((url (gmacs-url)))
      (gmacs--browse url)
      url)))

(provide 'gmacs)

;;; gmacs.el ends here
