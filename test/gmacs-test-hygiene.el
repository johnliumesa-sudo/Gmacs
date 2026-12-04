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
(defvar recentf-list)
(defvar recentf-exclude)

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

;;;; Leaks that carry no gmacs name

(ert-deftest gmacs-test-no-leaked-processes ()
  "No process of any name that a test started is still running.
`gmacs-test-no-leaked-listeners' looks only at processes named gmacs or
owned by a Gmacs websocket.  A test that runs a major mode with the
user's hooks live can start a spell checker or a language server, which
has neither mark; TESTING.org section 8 rule 5 forbids leaving it."
  :tags '(gmacs-test-last)
  (should gmacs-test--config-snapshot)
  (should-not (gmacs-test-describe-new-processes)))

(ert-deftest gmacs-test-no-recentf-entries-added ()
  "No test put a temporary file on the user's recent-files list.
recentf saves that list under the real ~/.emacs.d, so an entry added
here is a write to the user's configuration that the file stamps of
`gmacs-test-no-real-config-touched' cannot see until Emacs exits
\(TESTING.org section 8 rules 3 and 4)."
  :tags '(gmacs-test-last)
  (should gmacs-test--config-snapshot)
  (should-not (gmacs-test-new-recentf-entries)))

(ert-deftest gmacs-test-hygiene-detects-a-foreign-process ()
  "The process check sees a process whose name has nothing to do with Gmacs.
Starts one, checks that it is reported with the test that started it and
that the gmacs-name check does not see it, then deletes it and checks
that the report is empty of it again."
  (let* ((gmacs-test--process-births gmacs-test--process-births)
         (process (make-process :name "hygiene-canary" :command '("cat")
                                :noquery t :connection-type 'pipe
                                :buffer nil)))
    (unwind-protect
        (progn
          (should (memq process (gmacs-test-new-processes)))
          (should-not (memq process (gmacs-test--listener-processes)))
          (gmacs-test-note-new-processes 'the-origin)
          (should (member '("hygiene-canary" "cat" the-origin)
                          (gmacs-test-describe-new-processes))))
      (delete-process process))
    (should-not (memq process (gmacs-test-new-processes)))
    (should-not (assoc "hygiene-canary"
                       (gmacs-test-describe-new-processes)))))

(ert-deftest gmacs-test-hygiene-detects-a-recentf-entry ()
  "The recentf check sees a temporary file added to `recentf-list'.
The list is rebound for the test, so nothing reaches the real one.  A
file outside the temporary and test directories is the user's own
business and is not reported, nor is an entry that predates the suite."
  (let* ((inside (expand-file-name "gmacs-test-hygiene-canary.txt"
                                   temporary-file-directory))
         (fixture (expand-file-name "fixtures/canary.eld" gmacs-test-dir))
         (outside "/gmacs-test-hygiene-nowhere/notes.txt")
         (old (expand-file-name "gmacs-test-hygiene-old.txt"
                                temporary-file-directory))
         (gmacs-test--recentf-snapshot (list old))
         (recentf-list (list inside outside old fixture)))
    (should (equal (list inside fixture) (gmacs-test-new-recentf-entries)))
    (setq recentf-list (list outside old))
    (should-not (gmacs-test-new-recentf-entries))))

(ert-deftest gmacs-test-hygiene-user-hooks-are-kept-out ()
  "`gmacs-test-without-user-hooks' runs no mode hook and feeds no recentf.
A major mode entered inside it, directly or by visiting a file, runs
neither its own hook nor a parent's nor `find-file-hook', and the file
is not offered to recentf, whatever the user has put on those hooks."
  (require 'recentf)
  (let* ((ran nil)
         (note (lambda () (push major-mode ran)))
         (directory (file-name-as-directory
                     (make-temp-file "gmacs-test-hygiene-" t)))
         (file (expand-file-name "note.txt" directory))
         (text-mode-hook (list note))
         (find-file-hook (list note))
         (after-change-major-mode-hook
          (cons note after-change-major-mode-hook))
         (recentf-list nil)
         (recentf-exclude nil)
         (visiting nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert "hello\n"))
          (gmacs-test-without-user-hooks
            (with-temp-buffer (text-mode))
            (setq visiting (find-file-noselect file))
            (should (eq 'text-mode
                        (buffer-local-value 'major-mode visiting)))
            (with-current-buffer visiting (recentf-track-opened-file))
            (kill-buffer visiting))
          (should-not ran)
          (should-not recentf-list))
      (when (buffer-live-p visiting)
        (gmacs-test--kill-buffer-quietly visiting))
      (delete-directory directory t))))

;;;; The host's deferred start-up is kept out of the tests

(ert-deftest gmacs-test-settle-host-runs-pending-idle-timers ()
  "`gmacs-test-settle-host' returns once one-shot idle timers have run.
A one-shot idle timer due within the window has fired by the time it
returns; one due far later is not waited for; a repeating idle timer,
which never stops being pending, does not hold it up; and with nothing
pending it returns at once."
  (let* ((ran nil)
         (soon (run-with-idle-timer 0.3 nil (lambda () (push 'soon ran))))
         (late (run-with-idle-timer 600 nil (lambda () (push 'late ran))))
         (again (run-with-idle-timer 500 t (lambda () (push 'again ran)))))
    (unwind-protect
        (progn
          (should (memq soon (gmacs-test--pending-one-shot-idle-timers 10)))
          (should-not (memq late
                            (gmacs-test--pending-one-shot-idle-timers 10)))
          (should-not (memq again
                            (gmacs-test--pending-one-shot-idle-timers 1000)))
          (let ((spent (gmacs-test-settle-host 20)))
            (should (equal '(soon) ran))
            (should (< spent 20)))
          (should-not (memq soon (gmacs-test--pending-one-shot-idle-timers 10)))
          ;; Nothing of ours is pending now; the limit is honoured even
          ;; if the host keeps something pending.
          (should (< (gmacs-test-settle-host 1) 3)))
      (cancel-timer soon)
      (cancel-timer late)
      (cancel-timer again))))

;;;; No skip in disguise

(defun gmacs-test--form-symbols (form)
  "Return every symbol in FORM, through lists, dotted pairs and vectors."
  (let ((found nil) (stack (list form)))
    (while stack
      (let ((item (pop stack)))
        (cond ((null item))
              ((symbolp item) (push item found))
              ((consp item) (push (car item) stack) (push (cdr item) stack))
              ((and (vectorp item) (not (recordp item)))
               (dotimes (i (length item)) (push (aref item i) stack))))))
    found))

(defun gmacs-test--defines-tests-p (symbols)
  "Return non-nil when SYMBOLS, from one form, show that it defines tests."
  (seq-some (lambda (symbol)
              (or (eq symbol 'ert-deftest)
                  (string-match-p "\\`gmacs-test-.*define-.*tests\\'"
                                  (symbol-name symbol))))
            symbols))

(defun gmacs-test--skips-in-disguise (file)
  "Return (FILE WHAT LINE) for each way FILE avoids running a test.
WHAT is `when', `unless', `if', `cond', `and' or `or' for a top-level
conditional form that defines tests, which makes them exist on some
machines and not on others; or it is `ert-skip', `skip-unless',
`skip-when' or `:expected-result' when a form uses one."
  (let ((found nil)
        (name (file-name-nondirectory file)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let* ((form (read (current-buffer)))
                   (line (save-excursion (backward-sexp)
                                         (line-number-at-pos)))
                   (symbols (gmacs-test--form-symbols form)))
              (when (and (memq (car-safe form) '(when unless if cond and or))
                         (gmacs-test--defines-tests-p symbols))
                (push (list name (car form) line) found))
              ;; Interned from strings so that this file passes its
              ;; own scan.
              (dolist (banned (mapcar #'intern
                                      '("ert-skip" "skip-unless" "skip-when"
                                        ":expected-result")))
                (when (memq banned symbols)
                  (push (list name banned line) found)))))
        (end-of-file nil)))
    (nreverse found)))

(ert-deftest gmacs-test-no-skips-in-disguise ()
  "No test file defines tests only when some package is installed.
A test wrapped in (when (locate-library ...)) is absent from the summary
on a machine without the package: not failed, not counted as skipped.
TESTING.org forbids skips, and that is one.  Nor may a test call
`ert-skip' or `skip-unless', or be marked as expected to fail."
  (let ((files (directory-files gmacs-test-dir t "\\.el\\'")))
    (should files)
    (should-not (mapcan #'gmacs-test--skips-in-disguise files))
    (ert-info ("the magit-status action tests are always defined")
      (dolist (check '("harvest" "coverage" "describe" "bar"))
        (should (ert-test-boundp
                 (intern (format "gmacs-test-actions-%s-magit-status"
                                 check))))))))

(ert-deftest gmacs-test-skips-in-disguise-are-detected ()
  "The scan reports a guarded definition, a skip and an expected failure.
An unconditional definition and an unrelated top-level conditional are
not reported."
  (let ((file (make-temp-file "gmacs-test-hygiene-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(when (locate-library \"magit\")\n"
                    "  (gmacs-test-actions--define-fixture-tests \"x\"))\n"
                    "(unless (featurep 'eat) (ert-deftest a () (should t)))\n"
                    "(ert-deftest b () (skip-unless (featurep 'eat)))\n"
                    "(ert-deftest c () :expected-result :failed (should nil))\n"
                    "(ert-deftest d () (should t))\n"
                    "(unless some-variable (setq some-variable 1))\n"))
          ;; Compared as text so that this file passes its own scan.
          (should (equal (concat "((when 1) (unless 3) (skip-unless 4)"
                                 " (:expected-result 5))")
                         (format "%S"
                                 (mapcar #'cdr
                                         (gmacs-test--skips-in-disguise
                                          file))))))
      (delete-file file))))

(ert-deftest gmacs-test-require-library-fails-without-the-library ()
  "`gmacs-test-require-library' fails the test for a missing library.
It returns quietly for one that is installed."
  (should-error (gmacs-test-require-library "gmacs-test-no-such-library")
                :type 'ert-test-failed)
  (gmacs-test-require-library "ert"))

(provide 'gmacs-test-hygiene)

;;; gmacs-test-hygiene.el ends here
