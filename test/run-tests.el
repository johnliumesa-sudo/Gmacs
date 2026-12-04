;;; run-tests.el --- Run the Gmacs tests inside a running Emacs  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The user's setup runs everything through emacsclient, so this
;; returns a summary string instead of exiting Emacs:
;;
;;   emacsclient --eval '(progn (load "/path/to/test/run-tests.el" nil t)
;;                              (gmacs-run-tests))'
;;
;; Loading this file makes a long-lived daemon reflect the files on disk:
;; it deletes every previously defined gmacs-test-* ert test, unloads any
;; gmacs* package feature that was loaded from a directory other than the
;; package root, puts the package root on `load-path', requires `gmacs'
;; (or, until gmacs.el exists, each module of API.org 1 found there), and
;; loads every test/gmacs-test-*.el from source, helper first.
;;
;; The package root defaults to the worktree containing this file.  To
;; test another checkout, `setq' `gmacs-test-package-root' before loading,
;; or start the daemon with GMACS_PACKAGE_ROOT set in its environment.

;;; Code:

(require 'ert)
(require 'subr-x)
(require 'cl-lib)
(require 'seq)

(defvar gmacs-test-package-root)
(defvar gmacs-test-dir)
(declare-function gmacs-test-resolve-package-root "gmacs-test-helper")
(declare-function gmacs-test-snapshot-config "gmacs-test-helper")
(declare-function gmacs-test-note-new-processes "gmacs-test-helper")
(declare-function gmacs-test-settle-host "gmacs-test-helper")

(defconst gmacs-test--modules
  '(gmacs-core gmacs-settings gmacs-session gmacs-server gmacs-actions
               gmacs-procedural gmacs-chat gmacs-code gmacs-vcs gmacs-layout
               gmacs-export gmacs-protocol gmacs-xwidget)
  "The modules of API.org 1, in dependency order, below `gmacs' itself.")

(defvar gmacs-test--load-errors nil
  "Errors from loading package modules at the last load, as (MODULE . ERR).")

(defvar gmacs-test--pushed-root nil
  "The `load-path' entry this file added last time, so it can be replaced.")

(defun gmacs-test--forget-tests ()
  "Delete every ert test named gmacs-test-*, so reloading starts clean."
  (dolist (test (ert-select-tests "\\`gmacs-test-" t))
    (ert-delete-test (ert-test-name test))))

(defun gmacs-test--package-feature-p (feature)
  "Return non-nil when FEATURE is a Gmacs package feature, not a test one."
  (let ((name (symbol-name feature)))
    (and (or (equal name "gmacs") (string-prefix-p "gmacs-" name))
         (not (string-prefix-p "gmacs-test" name)))))

(defun gmacs-test--feature-file (feature)
  "Return the file `load-history' records as providing FEATURE, or nil."
  (car (seq-find (lambda (entry)
                   (member (cons 'provide feature) (cdr entry)))
                 load-history)))

(defun gmacs-test--feature-directory (feature)
  "Return the true directory FEATURE was loaded from, or nil."
  (let ((file (gmacs-test--feature-file feature)))
    (and file (file-name-as-directory
               (file-truename (file-name-directory file))))))

(defun gmacs-test--unload-stale-features (root)
  "Unload every loaded Gmacs package feature not loaded from ROOT.
A running server is stopped first, since unloading its code would strand
its listeners."
  (let* ((root (file-name-as-directory (file-truename root)))
         (stale (seq-filter
                 (lambda (feature)
                   (and (gmacs-test--package-feature-p feature)
                        (not (equal (gmacs-test--feature-directory feature)
                                    root))))
                 features)))
    (when stale
      (dolist (stop '(gmacs-stop gmacs-server-stop))
        (when (fboundp stop) (ignore-errors (funcall stop))))
      (dolist (feature stale)
        (when (featurep feature)
          (ignore-errors (unload-feature feature t)))))))

(defun gmacs-test--use-package-root (root)
  "Make ROOT the `load-path' entry this file manages."
  (let ((entry (directory-file-name root)))
    (when gmacs-test--pushed-root
      (setq load-path (delete gmacs-test--pushed-root load-path)))
    (setq load-path (cons entry (delete entry load-path)))
    (setq gmacs-test--pushed-root entry)))

(defun gmacs-test--load-package (root)
  "Load the package from ROOT, recording errors in `gmacs-test--load-errors'.
Requires `gmacs'; until gmacs.el exists there, requires each module of
API.org 1 whose file is present in ROOT."
  (setq gmacs-test--load-errors nil)
  (let ((load-prefer-newer t))
    (if (file-exists-p (expand-file-name "gmacs.el" root))
        (condition-case err
            (require 'gmacs nil t)
          (error (push (cons 'gmacs err) gmacs-test--load-errors)))
      (dolist (module gmacs-test--modules)
        (when (file-exists-p (expand-file-name (format "%s.el" module) root))
          (condition-case err
              (require module nil t)
            (error (push (cons module err) gmacs-test--load-errors)))))))
  (setq gmacs-test--load-errors (nreverse gmacs-test--load-errors)))

(defun gmacs-test--load-suite ()
  "Forget stale state, load the package and every test file from disk."
  (let ((dir (file-name-directory (or load-file-name buffer-file-name)))
        (load-prefer-newer t))
    (gmacs-test--forget-tests)
    (load (expand-file-name "gmacs-test-helper.el" dir) nil t t)
    (let ((root (gmacs-test-resolve-package-root)))
      (gmacs-test--unload-stale-features root)
      (gmacs-test--use-package-root root)
      (gmacs-test--load-package root))
    (dolist (file (directory-files dir t "\\`gmacs-test-.*\\.el\\'"))
      (unless (equal (file-name-nondirectory file) "gmacs-test-helper.el")
        (load file nil t t)))))

(gmacs-test--load-suite)

(defun gmacs-test--last-p (test)
  "Return non-nil when TEST must run after all others (hygiene checks)."
  (memq 'gmacs-test-last (ert-test-tags test)))

(defun gmacs-test--ordered (tests)
  "Return TESTS sorted by name, with `gmacs-test-last' tests at the end."
  (let ((sorted (sort (copy-sequence tests)
                      (lambda (a b) (string< (ert-test-name a)
                                             (ert-test-name b))))))
    (append (seq-remove #'gmacs-test--last-p sorted)
            (seq-filter #'gmacs-test--last-p sorted))))

(defun gmacs-test--condition-text (result)
  "Return RESULT's condition as text, truncated for a summary line."
  (let* ((print-length 20) (print-level 8)
         (text (format "%S" (and (ert-test-result-with-condition-p result)
                                 (ert-test-result-with-condition-condition
                                  result)))))
    (if (> (length text) 1500) (concat (substring text 0 1500) " ...") text)))

(defun gmacs-run-tests (&optional selector)
  "Run the Gmacs tests matching SELECTOR (default all); return a summary.
SELECTOR is an ert selector; a string is a regexp on the test name, so a
name prefix works too.  Only tests named gmacs-test-* are ever run.  The
summary is \"N tests: P passed, F failed, S skipped\" followed by one
line per failure or skip, and one per package module that failed to load.
Never calls `kill-emacs'.

The host Emacs is first given the chance to finish any start-up work it
deferred to an idle timer (`gmacs-test-settle-host'), so that the work
does not land inside a test that measures time, and so that what it
starts is not taken for something a test left behind."
  (gmacs-test-settle-host)
  (gmacs-test-snapshot-config)
  (let* ((tests (gmacs-test--ordered
                 (ert-select-tests (list 'and "\\`gmacs-test-"
                                         (or selector "\\`gmacs-test-"))
                                   t)))
         (failed 0) (skipped 0) lines)
    (dolist (test tests)
      (ert-run-test test)
      (gmacs-test-note-new-processes (ert-test-name test))
      (let ((result (ert-test-most-recent-result test)))
        (cond ((ert-test-passed-p result))
              ((ert-test-skipped-p result) (cl-incf skipped)
               (push (format "SKIP %s" (ert-test-name test)) lines))
              (t (cl-incf failed)
                 (push (format "FAIL %s\n     %s" (ert-test-name test)
                               (gmacs-test--condition-text result))
                       lines)))))
    (dolist (load-error gmacs-test--load-errors)
      (push (format "LOAD %s: %S" (car load-error) (cdr load-error)) lines))
    (format "%d tests: %d passed, %d failed, %d skipped\n%s"
            (length tests) (- (length tests) failed skipped) failed skipped
            (string-join (nreverse lines) "\n"))))

(provide 'run-tests)
;;; run-tests.el ends here
