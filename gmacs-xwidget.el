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
;; Gmacs is always reached through `gmacs-start' (with the external
;; browser suppressed), never through a bare `gmacs-server-start': only
;; the entry point loads the settings and the protocol layer and installs
;; the render hooks, and it does so even when the listeners are already
;; up.  gmacs.el is required lazily, inside the command, because gmacs.el
;; itself loads this file.
;;
;; The pane is reused: a second `gmacs-open-here' only brings forward the
;; pane it created last when that pane already shows the current URL, and
;; navigates it only when the URL changed (a new port and token after a
;; restart).  It never navigates a webkit session the user opened for
;; something else.  The URL carries the session token, so the copy of it
;; that xwidget.el leaves in the pane buffer's text is removed, and the
;; pane's name never includes it.

;;; Code:

(require 'gmacs-server)

(declare-function gmacs-start "gmacs" ())
(declare-function xwidget-webkit-browse-url "xwidget" (url &optional new-session))
(declare-function xwidget-at "xwidget" (pos))
(declare-function xwidget-webkit-uri "xwidget.c" (xwidget))

(defvar browse-url-browser-function)
(defvar browse-url-handlers)
(defvar gmacs--browse-function)
(defvar xwidget-webkit-last-session-buffer)
(defvar xwidget-webkit-buffer-name-format)

(defvar gmacs--xwidget-buffer nil
  "The xwidget-webkit buffer `gmacs-open-here' last created, or nil.
Remembered so a repeated `gmacs-open-here' reuses the Gmacs pane and
never navigates a webkit session the user opened for something else.")

(defconst gmacs--xwidget-buffer-name-format "*xwidget-webkit: %T*"
  "Name format for the Gmacs pane, without the URL (it carries the token).
Set buffer-locally in the pane, where `xwidget-webkit-callback' reads
`xwidget-webkit-buffer-name-format' when it renames the buffer.")

(defun gmacs--xwidget-available-p ()
  "Return non-nil when this Emacs can show an xwidget-webkit pane here.
Needs Emacs compiled with xwidgets, `xwidget-webkit-browse-url' defined,
and a graphical selected frame.  `xwidget-webkit-browse-url' is
autoloaded even in Emacs built without xwidgets, so `fboundp' alone does
not tell."
  (and (featurep 'xwidget-internal)
       (fboundp 'xwidget-webkit-browse-url)
       (display-graphic-p)))

(defun gmacs--xwidget-ensure-url ()
  "Start Gmacs when needed and return its URL.
Always goes through `gmacs-start', with the external browser suppressed:
it is idempotent, and when the listeners are already up (for example
started by a bare `gmacs-server-start') it still installs the render
hooks, without which the pane would never update.  Signals a
`user-error' when gmacs.el cannot be loaded or Gmacs cannot start."
  ;; Not at top level: gmacs.el loads this file (API.org section 1).
  (condition-case err
      (require 'gmacs nil t)
    (error
     (gmacs-log 'warn "Gmacs entry point did not load: %s"
                (error-message-string err))))
  (unless (fboundp 'gmacs-start)
    (user-error "Gmacs could not load its entry point gmacs.el; check that the Gmacs directory is on `load-path'"))
  (let ((url (condition-case err
                 (let ((gmacs--browse-function #'ignore)
                       (browse-url-browser-function #'ignore)
                       (browse-url-handlers nil))
                   (gmacs-start))
               (error
                (user-error "Gmacs could not start: %s"
                            (error-message-string err))))))
    (unless (stringp url)
      (user-error "Gmacs is not running and could not be started; try M-x gmacs-open"))
    url))

(defun gmacs--xwidget-live-buffer ()
  "Return the Gmacs xwidget pane buffer when it still shows a webkit, or nil."
  (let ((buffer gmacs--xwidget-buffer))
    (and (buffer-live-p buffer)
         (fboundp 'xwidget-at)
         (with-current-buffer buffer
           (and (derived-mode-p 'xwidget-webkit-mode)
                (xwidget-at (point-min))))
         buffer)))

(defun gmacs--xwidget-pane-uri (pane)
  "Return the URL PANE's webkit shows, without any fragment, or nil."
  (let ((uri (and (fboundp 'xwidget-webkit-uri)
                  (ignore-errors
                    (with-current-buffer pane
                      (xwidget-webkit-uri (xwidget-at (point-min))))))))
    (and (stringp uri)
         (replace-regexp-in-string "#.*\\'" "" uri))))

(defun gmacs--xwidget-scrub-pane (pane)
  "Remove the token-carrying URL from PANE's text and name.
`xwidget-webkit--create-new-session-buffer' inserts the URL as invisible
text, and only its first character carries the xwidget display property,
so the rest is deleted; the buffer would otherwise expose the token to
anything that reads buffer text, the Gmacs GUI included.  The pane's
name format is pinned to one without the URL.  Never signals."
  (condition-case err
      (with-current-buffer pane
        (setq-local xwidget-webkit-buffer-name-format
                    gmacs--xwidget-buffer-name-format)
        (let ((inhibit-read-only t)
              (inhibit-modification-hooks t))
          (when (> (point-max) (1+ (point-min)))
            (delete-region (1+ (point-min)) (point-max)))))
    (error
     (gmacs-log 'warn "Gmacs could not scrub its xwidget pane: %s"
                (error-message-string err)))))

;;;###autoload
(defun gmacs-open-here ()
  "Show the Gmacs GUI in an xwidget-webkit pane inside Emacs.
Starts Gmacs first when it is not running, then calls
`xwidget-webkit-browse-url' on the same URL `gmacs-open' gives the
external browser.  Reuses the pane from an earlier call when it is still
alive, and reloads it only when the URL changed.  Return the buffer
displaying the xwidget, or nil.

Signals a `user-error' naming `gmacs-open' as the alternative when
`xwidget-webkit-browse-url' is unavailable: Emacs built without
xwidgets, or a selected frame that is not graphical."
  (interactive)
  (unless (gmacs--xwidget-available-p)
    (user-error "This Emacs cannot show an xwidget pane here; use M-x gmacs-open to open Gmacs in your browser"))
  (require 'xwidget)
  (let ((url (gmacs--xwidget-ensure-url))
        (pane (gmacs--xwidget-live-buffer)))
    (cond
     ((and pane (equal (gmacs--xwidget-pane-uri pane) url))
      ;; Already showing this URL: bring it forward, keep its state.
      (pop-to-buffer pane '((display-buffer-reuse-window
                             display-buffer-same-window))))
     (pane
      ;; With the pane current, its own session is the one navigated.
      (with-current-buffer pane
        (xwidget-webkit-browse-url url)))
     (t
      (xwidget-webkit-browse-url url t)
      (setq pane (and (boundp 'xwidget-webkit-last-session-buffer)
                      (buffer-live-p xwidget-webkit-last-session-buffer)
                      xwidget-webkit-last-session-buffer))
      (when pane
        (gmacs--xwidget-scrub-pane pane))
      (setq gmacs--xwidget-buffer pane)))
    pane))

(provide 'gmacs-xwidget)

;;; gmacs-xwidget.el ends here
