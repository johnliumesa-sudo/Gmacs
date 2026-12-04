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

(defun gmacs--interactive-browse-allowed-p ()
  "Return non-nil when opening a browser makes sense in this Emacs.
A batch Emacs, such as a byte-compile or a batch test run, has no user
in front of it and must never launch a browser."
  (not noninteractive))

(defun gmacs--browse (url)
  "Show URL in a browser through `gmacs--browse-function'.
Return non-nil when the browser was asked to open.  A browser that fails
to launch is logged and does not undo a server that is already up: the
user can still reach it with `gmacs-open'.  Never signals."
  (when (and (stringp url) (gmacs--interactive-browse-allowed-p))
    (condition-case err
        (progn
          (funcall gmacs--browse-function url)
          t)
      (error
       ;; The URL carries the token, so it is never part of a log line.
       (gmacs-log 'warn "Gmacs could not open a browser: %s"
                  (error-message-string err))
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
                (error-message-string err))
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
                (error-message-string err))
     nil)))

(defun gmacs--install-hooks ()
  "Install the render hooks and this file's exit cleanup.  Never signals."
  (condition-case err
      (when (fboundp 'gmacs-protocol-install-hooks)
        (gmacs-protocol-install-hooks))
    (error
     (gmacs-log 'error "Gmacs could not install its render hooks: %s"
                (error-message-string err))))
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
                  context (error-message-string err))))))

(defun gmacs--start-listeners ()
  "Load settings, start both listeners, and wire everything up.
Return the URL.  Signals `gmacs-error' when the listeners cannot be
bound; any other failure is converted to `gmacs-error' as well, after
everything already started has been torn down again."
  (gmacs--load-settings)
  (condition-case err
      (gmacs-server-start)
    (error
     (gmacs-stop)
     (if (eq (car-safe err) 'gmacs-error)
         (signal (car err) (cdr err))
       (gmacs-error "Gmacs could not start its listeners: %s"
                    (error-message-string err)))))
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
A call made while a start is already in progress (for example from the
settings file) does nothing and returns the URL, or nil if there is none
yet.  Signals `gmacs-error' only when the listeners cannot be bound."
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
