;;; gmacs-xwidget.el --- Show the Gmacs GUI in an xwidget pane inside Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>
;; Maintainer: John Liu <John.Liu@mesaaz.gov>
;; URL: https://github.com/johnliumesa-sudo/Gmacs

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

;; `gmacs-open-here' shows the Gmacs GUI in an xwidget-webkit pane inside
;; Emacs, on exactly the URL the external browser uses.  Because the
;; server holds no per-client state, the pane and a browser tab can be
;; open at once and stay in sync.
;;
;; DESIGN.org section 10 makes this path optional and untested by
;; decision: it touches no server or front-end code, it must never
;; influence the design of anything else, and deleting this file costs
;; nothing.  On an Emacs built without xwidgets, or from a frame that
;; cannot show one, the command says so and points at `gmacs-open'.
;;
;; The pane is reused: a second `gmacs-open-here' reloads the pane it
;; created last (picking up a new port and token after a restart) instead
;; of opening another, and never navigates a webkit session the user
;; opened for something else.

;;; Code:

(require 'gmacs-server)

(declare-function gmacs-start "gmacs" ())
(declare-function gmacs-url "gmacs" ())
(declare-function xwidget-webkit-browse-url "xwidget" (url &optional new-session))
(declare-function xwidget-at "xwidget" (pos))

(defvar browse-url-browser-function)
(defvar browse-url-handlers)
(defvar xwidget-webkit-last-session-buffer)

(defvar gmacs--xwidget-buffer nil
  "The xwidget-webkit buffer `gmacs-open-here' last created, or nil.
Remembered so a repeated `gmacs-open-here' reuses the Gmacs pane and
never navigates a webkit session the user opened for something else.")

(defun gmacs--xwidget-available-p ()
  "Return non-nil when this Emacs can show an xwidget-webkit pane here.
Needs Emacs compiled with xwidgets, `xwidget-webkit-browse-url' defined,
and a graphical selected frame.  `xwidget-webkit-browse-url' is
autoloaded even in Emacs built without xwidgets, so `fboundp' alone does
not tell."
  (and (featurep 'xwidget-internal)
       (fboundp 'xwidget-webkit-browse-url)
       (display-graphic-p)))

(defun gmacs--xwidget-current-url ()
  "Return the GUI URL when Gmacs is running, or nil.
Prefers `gmacs-url' from gmacs.el and falls back to `gmacs-server-url'
when the entry point is not loaded."
  (let ((url (cond ((fboundp 'gmacs-url) (gmacs-url))
                   ((gmacs-server-running-p) (gmacs-server-url)))))
    (and (stringp url) url)))

(defun gmacs--xwidget-ensure-url ()
  "Start Gmacs when it is not running and return its URL, or nil.
The full start in gmacs.el is used when available, with the external
browser suppressed, because this command shows the GUI in a pane
instead.  When gmacs.el is absent or fails to load, only the listeners
are started."
  (or (gmacs--xwidget-current-url)
      (progn
        ;; Not at top level: gmacs.el loads this file, and this module
        ;; depends on the server only (API.org section 1).  A gmacs.el
        ;; that fails to load leaves the listeners-only path.
        (condition-case err
            (require 'gmacs nil t)
          (error
           (gmacs-log 'warn "Gmacs entry point did not load: %s"
                      (error-message-string err))))
        (if (fboundp 'gmacs-start)
            (let ((browse-url-browser-function #'ignore)
                  (browse-url-handlers nil))
              (gmacs-start))
          (gmacs-server-start))
        (gmacs--xwidget-current-url))))

(defun gmacs--xwidget-live-buffer ()
  "Return the Gmacs xwidget pane buffer when it still shows a webkit, or nil."
  (let ((buffer gmacs--xwidget-buffer))
    (and (buffer-live-p buffer)
         (fboundp 'xwidget-at)
         (with-current-buffer buffer
           (and (derived-mode-p 'xwidget-webkit-mode)
                (xwidget-at (point-min))))
         buffer)))

;;;###autoload
(defun gmacs-open-here ()
  "Show the Gmacs GUI in an xwidget-webkit pane inside Emacs.
Starts Gmacs first when it is not running, then calls
`xwidget-webkit-browse-url' on the same URL `gmacs-open' gives the
external browser.  Reuses the pane from an earlier call when it is still
alive.  Return the buffer displaying the xwidget, or nil.

Signals a `user-error' naming `gmacs-open' as the alternative when
`xwidget-webkit-browse-url' is unavailable: Emacs built without
xwidgets, or a selected frame that is not graphical."
  (interactive)
  (unless (gmacs--xwidget-available-p)
    (user-error "This Emacs cannot show an xwidget pane here; use M-x gmacs-open to open Gmacs in your browser"))
  (require 'xwidget)
  (let ((url (gmacs--xwidget-ensure-url))
        (pane (gmacs--xwidget-live-buffer)))
    (unless url
      (user-error "Gmacs is not running and could not be started; try M-x gmacs-open"))
    (if pane
        ;; With the pane current, its own session is the one navigated.
        (with-current-buffer pane
          (xwidget-webkit-browse-url url))
      (xwidget-webkit-browse-url url t)
      (setq pane (and (boundp 'xwidget-webkit-last-session-buffer)
                      (buffer-live-p xwidget-webkit-last-session-buffer)
                      xwidget-webkit-last-session-buffer))
      (setq gmacs--xwidget-buffer pane))
    pane))

(provide 'gmacs-xwidget)

;;; gmacs-xwidget.el ends here
