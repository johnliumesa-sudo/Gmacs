;;; gmacs-test-procedural.el --- Classification tests over the Gmacs fixture corpus  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 4: per-fixture classification and the coverage
;; metric.
;;
;; One test per row of `gmacs-test-fixture-table' is generated at load
;; time, named gmacs-test-classify-FIXTURE.  Each asserts that the fixture
;; exists and that `gmacs-extract' classifies it into one of the categories
;; the table allows.  A missing fixture is a failure, not a skip: the
;; corpus is required.
;;
;; `gmacs-test-classification-coverage' asserts that at least
;; `gmacs-test-coverage-threshold' of the corpus classifies better than
;; "generic" with confidence above 0.5.  The threshold is a ratchet.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

(defvar gmacs-test-coverage-threshold 0.6
  "Minimum fraction of fixtures that must classify better than \"generic\".
A fixture counts when its category is not \"generic\" and its confidence
is above 0.5.  TESTING.org section 4: this is a ratchet.  It may be raised
when the cascade improves; lowering it requires explicit sign-off recorded
in the pull request.")

(defun gmacs-test-fixture-classification (name)
  "Return (CATEGORY . CONFIDENCE) from extracting fixture NAME."
  (gmacs-test-with-fixture name
    (let ((model (gmacs-test-extract (current-buffer))))
      (cons (gmacs-test-model-category model)
            (gmacs-test-model-confidence model)))))

(defun gmacs-test-check-classification (name)
  "Assert fixture NAME classifies into a category its table row allows."
  (let ((allowed (gmacs-test-fixture-allowed-categories name)))
    (should allowed)
    (gmacs-test-require-api 'gmacs-extract 'gmacs-model-category
                            'gmacs-model-confidence)
    (unless (gmacs-test-fixture-exists-p name)
      (ert-fail (list "Required fixture not captured yet"
                      :fixture name
                      :source (plist-get (cdr (assoc name gmacs-test-fixture-table))
                                         :source))))
    (let ((result (gmacs-test-fixture-classification name)))
      (ert-info ((format "%s classified as %S with confidence %S; allowed %S"
                         name (car result) (cdr result) allowed))
        (should (member (car result) allowed))))))

(defun gmacs-test--define-classification-tests ()
  "Define gmacs-test-classify-FIXTURE for every row of the fixture table."
  (dolist (row gmacs-test-fixture-table)
    (let* ((fixture (car row))
           (name (intern (concat "gmacs-test-classify-" fixture))))
      (ert-set-test
       name
       (make-ert-test
        :name name
        :documentation
        (format "Fixture %s (%s) classifies as one of %S.  TESTING.org 4."
                fixture (plist-get (cdr row) :source)
                (plist-get (cdr row) :categories))
        :body (lambda () (gmacs-test-check-classification fixture))))
      (push (cons 'ert-deftest name) current-load-list))))

(gmacs-test--define-classification-tests)

(ert-deftest gmacs-test-classification-coverage ()
  "At least `gmacs-test-coverage-threshold' of fixtures beat \"generic\".
Counted over every fixture in the corpus; an empty corpus fails."
  (gmacs-test-require-api 'gmacs-extract 'gmacs-model-category
                          'gmacs-model-confidence)
  (let ((names (gmacs-test-fixture-names))
        (good 0)
        (report nil))
    (unless names
      (ert-fail (list "Fixture corpus is empty: coverage is undefined"
                      :directory (abbreviate-file-name gmacs-test-fixtures-dir))))
    (dolist (name names)
      (let* ((result (gmacs-test-fixture-classification name))
             (counts (and (not (equal (car result) "generic"))
                          (numberp (cdr result))
                          (> (cdr result) 0.5))))
        (when counts (setq good (1+ good)))
        (push (list name (car result) (cdr result)) report)))
    (let ((fraction (/ (float good) (length names))))
      (ert-info ((format "coverage %d/%d = %.2f, threshold %.2f; %S"
                         good (length names) fraction
                         gmacs-test-coverage-threshold (nreverse report)))
        (should (>= fraction gmacs-test-coverage-threshold))))))

(provide 'gmacs-test-procedural)

;;; gmacs-test-procedural.el ends here
