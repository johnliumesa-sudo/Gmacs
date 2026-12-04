;;; gmacs-test-hygiene.el --- The suite leaves no listener, timer or config change  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 5 and section 8 rules 3-5.  A leaked listener in the
;; user's daemon is a defect in the test suite, and so is a touched
;; init.el.  Both tests here carry the ert tag `gmacs-test-last', which
;; `gmacs-run-tests' runs after everything else, so they also catch leaks
;; and writes made by every earlier test in the run.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

(defun gmacs-test--function-mentions-gmacs-p (function)
  "Return non-nil when FUNCTION is, or is a closure over, a gmacs symbol.
A named function counts when its name starts with \"gmacs\"; an anonymous
closure counts when its printed form references a symbol so named.  Only a
yes or no is returned, never the printed form."
  (cond
   ((symbolp function)
    (and function (string-prefix-p "gmacs" (symbol-name function))))
   ((functionp function)
    (let ((print-length nil) (print-level 6))
      (string-match-p "\\_<gmacs[-a-z]"
                      (prin1-to-string function))))
   (t nil)))

(defun gmacs-test--gmacs-timers ()
  "Return a description of every pending timer that runs Gmacs code."
  (let ((found nil))
    (dolist (timer (append timer-list timer-idle-list))
      (let ((function (timer--function timer)))
        (when (gmacs-test--function-mentions-gmacs-p function)
          (push (if (symbolp function) function 'anonymous-gmacs-closure)
                found))))
    (nreverse found)))

(defun gmacs-test--describe-processes (processes)
  "Return name and status of each of PROCESSES, for a failure message."
  (mapcar (lambda (p) (list (process-name p) (process-status p))) processes))

(defun gmacs-test--leftover-buffers ()
  "Return the names of live buffers the harness itself creates and names.
Every buffer the suite makes with a gmacs-test name must be gone by the
end of the test that made it."
  (seq-filter (lambda (name)
                (string-match-p "\\`[ *]*gmacs-test-" name))
              (mapcar #'buffer-name (buffer-list))))

(ert-deftest gmacs-test-no-leaked-listeners ()
  "No Gmacs process, timer or test buffer survives a cycle or the run.
Checks before the cycle (leaks from earlier tests), then runs a full
server start and stop, then checks again."
  :tags '(gmacs-test-last)
  (gmacs-test-require-api 'gmacs-server-start 'gmacs-server-stop)
  (ert-info ("before the cycle: left behind by earlier tests")
    (should-not (gmacs-test--describe-processes
                 (gmacs-test--listener-processes)))
    (should-not (gmacs-test--gmacs-timers))
    (should-not (gmacs-test--leftover-buffers)))
  (gmacs-test-with-server
    (should (gmacs-test--listener-processes)))
  (ert-info ("after a start/stop cycle")
    (should-not (gmacs-test--describe-processes
                 (gmacs-test--listener-processes)))
    (should-not (gmacs-test--gmacs-timers))))

(ert-deftest gmacs-test-no-real-config-touched ()
  "The user's init file, custom file and ~/.emacs.d/gmacs are untouched.
Compares existence, modification time and size against the snapshot
`gmacs-run-tests' takes at suite start.  Contents are never read."
  :tags '(gmacs-test-last)
  (should gmacs-test--config-snapshot)
  (should (equal gmacs-test--config-snapshot (gmacs-test-config-stamps))))

(provide 'gmacs-test-hygiene)

;;; gmacs-test-hygiene.el ends here
