;;; gmacs-test-capture.el --- Record fixtures and regenerate goldens for Gmacs  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Authoring tools for the fixture corpus (TESTING.org section 4).  This
;; file defines no ert tests and is never run by the suite.
;;
;; `gmacs-test-capture-fixture' records a live buffer as
;; test/fixtures/NAME.eld: its text after `font-lock-ensure', as a
;; propertized string; `major-mode'; the buffer-local variables the
;; cascade consults; an imenu snapshot; whether a process was attached;
;; point; the features the mode needs; and whether replay may run the
;; mode function.
;;
;; Sanitising is structural.  A text property, local or imenu entry is
;; kept only when it is plain data that reads back equal (see
;; `gmacs-test-plain-data-p'); markers become integers; markers, overlays,
;; EIEIO objects, processes, buffers and closures are dropped.
;; `buffer-file-name' is rewritten to /tmp/gmacs-fixture/BASENAME.  The
;; written file is then put through `gmacs-test-privacy-violations' and
;; refused if any rule fires, so a home path, login, host name or real
;; e-mail address cannot be checked in by accident.  Capture from scratch
;; buffers and public content only, and read the file before committing.
;;
;; `gmacs-test-regenerate-expected' rewrites the goldens.  A human must
;; read the resulting diff.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (require 'gmacs-test-helper
           (expand-file-name "gmacs-test-helper"
                             (file-name-directory (macroexp-file-name)))))

(defvar imenu-create-index-function)
(defvar imenu--rescan-item)

(defconst gmacs-test-capture-locals
  '(tabulated-list-format tabulated-list-entries tabulated-list-sort-key
                          tabulated-list-padding comint-prompt-regexp
                          comint-last-prompt outline-regexp outline-minor-mode
                          proced-header-line)
  "Buffer-local variables recorded in a fixture when they are local.
`buffer-file-name' is always recorded, rewritten to a neutral path.
`proced-header-line' is here because proced is not a tabulated-list
derivative on every Emacs, and its column labels live only there.")

(defconst gmacs-test-capture-neutral-directory "/tmp/gmacs-fixture/"
  "Directory every captured `buffer-file-name' is rewritten into.")

;;;; Sanitising

(defun gmacs-test--sanitize-string (string)
  "Return a copy of STRING keeping only plain-data text properties."
  (let ((copy (substring-no-properties string)))
    (dolist (interval (object-intervals string))
      (let ((kept nil))
        (cl-loop for (prop value) on (nth 2 interval) by #'cddr
                 when (gmacs-test-plain-data-p value)
                 do (setq kept (append kept (list prop value))))
        (when kept
          (set-text-properties (nth 0 interval) (nth 1 interval) kept copy))))
    copy))

(defun gmacs-test--sanitize-value (value)
  "Return VALUE as plain data, or throw `gmacs-test--unprintable'.
Markers and overlays become integer positions and strings lose their
non-plain properties; anything else that is not plain data throws."
  (cond
   ((markerp value)
    (or (marker-position value) (throw 'gmacs-test--unprintable nil)))
   ((overlayp value)
    (or (overlay-start value) (throw 'gmacs-test--unprintable nil)))
   ((stringp value) (gmacs-test--sanitize-string value))
   ((or (numberp value) (gmacs-test--plain-symbol-p value)) value)
   ((proper-list-p value) (mapcar #'gmacs-test--sanitize-value value))
   ((consp value)
    (cons (gmacs-test--sanitize-value (car value))
          (gmacs-test--sanitize-value (cdr value))))
   ((and (vectorp value) (not (recordp value)))
    (vconcat (mapcar #'gmacs-test--sanitize-value value)))
   (t (throw 'gmacs-test--unprintable nil))))

(defun gmacs-test--try-sanitize (value)
  "Return (SANITIZED) for VALUE, or nil when it cannot be made plain."
  (catch 'gmacs-test--unprintable
    (list (gmacs-test--sanitize-value value))))

(defun gmacs-test--sanitize-tabulated-cell (cell)
  "Return CELL, a tabulated-list column value, as plain data.
A button cell (LABEL . PROPS) with unprintable props keeps only LABEL."
  (or (car (gmacs-test--try-sanitize cell))
      (and (consp cell) (stringp (car cell))
           (gmacs-test--sanitize-string (car cell)))
      ""))

(defun gmacs-test--sanitize-tabulated-entries (entries)
  "Return tabulated-list ENTRIES as plain data.
An id that is not plain (a package-desc record, say) becomes its index."
  (let ((index 0))
    (mapcar (lambda (entry)
              (prog1
                  (list (let ((id (gmacs-test--try-sanitize (car entry))))
                          (if id (car id) index))
                        (vconcat
                         (mapcar #'gmacs-test--sanitize-tabulated-cell
                                 (cadr entry))))
                (setq index (1+ index))))
            entries)))

(defun gmacs-test--sanitize-tabulated-format (format)
  "Return tabulated-list FORMAT as plain data.
A sort predicate that is a closure becomes t, which still means sortable."
  (vconcat
   (mapcar (lambda (column)
             (or (car (gmacs-test--try-sanitize column))
                 (list (gmacs-test--sanitize-string (nth 0 column))
                       (nth 1 column)
                       (and (nth 2 column) t))))
           format)))

(defun gmacs-test--imenu-subalist-p (item)
  "Return non-nil when imenu ITEM is a submenu (NAME . SUBALIST)."
  (and (consp item) (consp (cdr item)) (listp (cadr item))
       (not (eq (car-safe (cadr item)) 'lambda))))

(defun gmacs-test--sanitize-imenu (index)
  "Return imenu INDEX as plain data, dropping entries that cannot be.
The \"*Rescan*\" pseudo-entry is dropped too."
  (let ((rescan (and (boundp 'imenu--rescan-item) (car imenu--rescan-item))))
    (delq nil
          (mapcar (lambda (item)
                    (cond
                     ((not (consp item)) nil)
                     ((and rescan (equal (car item) rescan)) nil)
                     ((gmacs-test--imenu-subalist-p item)
                      (cons (gmacs-test--sanitize-string (format "%s" (car item)))
                            (gmacs-test--sanitize-imenu (cdr item))))
                     (t (car (gmacs-test--try-sanitize item)))))
                  index))))

;;;; Capture

(defun gmacs-test--capture-locals (buffer)
  "Return the fixture :locals alist for BUFFER."
  (with-current-buffer buffer
    (let ((locals nil))
      (dolist (var gmacs-test-capture-locals)
        (when (local-variable-p var)
          (let* ((raw (symbol-value var))
                 (value
                  (pcase var
                    ('tabulated-list-entries
                     (list (gmacs-test--sanitize-tabulated-entries
                            (if (functionp raw) (funcall raw) raw))))
                    ('tabulated-list-format
                     (list (gmacs-test--sanitize-tabulated-format raw)))
                    (_ (gmacs-test--try-sanitize raw)))))
            (when value
              (push (cons var (car value)) locals)))))
      (push (cons 'buffer-file-name
                  (and buffer-file-name
                       (concat gmacs-test-capture-neutral-directory
                               (file-name-nondirectory buffer-file-name))))
            locals)
      (nreverse locals))))

(defun gmacs-test--capture-imenu (buffer)
  "Return a plain-data imenu index for BUFFER, or nil.
Calls `imenu-create-index-function' directly, so BUFFER's own imenu cache
is left alone, under a five second timeout."
  (with-current-buffer buffer
    (condition-case nil
        (progn
          (require 'imenu)
          (with-timeout (5 nil)
            (save-excursion
              (save-restriction
                (widen)
                (gmacs-test--sanitize-imenu
                 (funcall imenu-create-index-function))))))
      (error nil))))

(defun gmacs-test--mode-features (mode)
  "Return the loaded features defining MODE and its parent modes."
  (let ((features nil))
    (while mode
      (let* ((file (ignore-errors (symbol-file mode 'defun)))
             (feature (and file (intern (file-name-base file)))))
        (when (and feature (featurep feature))
          (cl-pushnew feature features)))
      (setq mode (get mode 'derived-mode-parent)))
    (nreverse features)))

(defun gmacs-test-capture-plist (&optional buffer)
  "Return the fixture plist for BUFFER, which defaults to the current one.
Nothing is written; see `gmacs-test-capture-fixture'."
  (with-current-buffer (or buffer (current-buffer))
    (save-restriction
      (widen)
      (ignore-errors (font-lock-ensure))
      (list :name (buffer-name)
            :major-mode major-mode
            :text (gmacs-test--sanitize-string
                   (buffer-substring (point-min) (point-max)))
            :locals (gmacs-test--capture-locals (current-buffer))
            :imenu (gmacs-test--capture-imenu (current-buffer))
            :process-p (and (get-buffer-process (current-buffer)) t)
            :point (point)
            :features (gmacs-test--mode-features major-mode)
            :run-mode (and (provided-mode-derived-p
                            major-mode '(prog-mode text-mode))
                           t)
            :captured (format-time-string "%Y-%m-%d")))))

(defun gmacs-test-print-fixture (fixture)
  "Return FIXTURE printed as the text of an .eld file."
  (let ((print-length nil)
        (print-level nil)
        (print-circle nil)
        (print-escape-newlines nil)
        (print-escape-control-characters t)
        (print-escape-nonascii nil)
        (print-quoted t))
    (concat ";; -*- mode: lisp-data; coding: utf-8 -*-\n"
            ";; Gmacs test fixture.  Generated by gmacs-test-capture-fixture.\n"
            "("
            (mapconcat (lambda (key)
                         (concat (symbol-name key) " "
                                 (prin1-to-string (plist-get fixture key))))
                       gmacs-test-fixture-keys
                       "\n ")
            ")\n")))

(defun gmacs-test-capture-fixture (name &optional buffer)
  "Record BUFFER (default the current buffer) as fixture NAME.
Writes `gmacs-test-fixtures-dir'/NAME.eld, overwriting it, and returns the
file name.  Signals, writing nothing, when the printed fixture breaks a
privacy rule of `gmacs-test-privacy-violations' or does not read back."
  (unless (string-match-p "\\`[a-z0-9][a-z0-9-]*\\'" name)
    (error "Fixture name must be lowercase letters, digits and hyphens: %S"
           name))
  (let* ((fixture (gmacs-test-capture-plist buffer))
         (printed (gmacs-test-print-fixture fixture))
         (violations (gmacs-test-privacy-violations printed))
         (file (gmacs-test-fixture-file name)))
    (when violations
      (error "Fixture %s not written: privacy rules matched: %s"
             name (string-join violations ", ")))
    (unless (equal-including-properties
             (plist-get (car (read-from-string
                              (substring printed
                                         (string-search "(" printed))))
                        :text)
             (plist-get fixture :text))
      (error "Fixture %s not written: its text does not read back" name))
    (make-directory (file-name-directory file) t)
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-file file
        (insert printed)))
    file))

(defun gmacs-test-capture-current-buffer (name)
  "Interactively record the current buffer as fixture NAME.
Asks before overwriting an existing fixture."
  (interactive
   (list (completing-read "Fixture name: "
                          (mapcar #'car gmacs-test-fixture-table))))
  (when (or (not (gmacs-test-fixture-exists-p name))
            (yes-or-no-p (format "Fixture %s exists; overwrite? " name)))
    (let ((file (gmacs-test-capture-fixture name (current-buffer))))
      (message "Captured %s; read it before committing" file)
      file)))

;;;; Goldens

(defun gmacs-test--json-scalar (value)
  "Return the JSON text of the scalar VALUE via `gmacs-json-encode'."
  (let ((wrapped (gmacs-test-json-encode (vector value))))
    (substring wrapped 1 -1)))

(defun gmacs-test--json-pretty (value indent)
  "Return VALUE as indented JSON text at INDENT spaces.
Plists become objects, vectors arrays, nil the empty object (API.org 3.3)."
  (let ((pad (make-string (+ indent 2) ?\s))
        (close (make-string indent ?\s)))
    (cond
     ((null value) "{}")
     ((gmacs-test--keyword-plist-p value)
      (concat "{\n"
              (mapconcat
               (lambda (pair)
                 (concat pad (gmacs-test--json-scalar
                              (substring (symbol-name (car pair)) 1))
                         ": " (gmacs-test--json-pretty (cdr pair) (+ indent 2))))
               (cl-loop for (k v) on value by #'cddr collect (cons k v))
               ",\n")
              "\n" close "}"))
     ((and (vectorp value) (= (length value) 0)) "[]")
     ((and (vectorp value) (not (recordp value)))
      (concat "[\n"
              (mapconcat (lambda (x)
                           (concat pad (gmacs-test--json-pretty x (+ indent 2))))
                         value ",\n")
              "\n" close "]"))
     (t (gmacs-test--json-scalar value)))))

(defun gmacs-test-regenerate-expected (&optional names)
  "Rewrite test/expected/NAME.json from the current extraction of NAMES.
NAMES defaults to every fixture.  Each golden is the
`gmacs-test-model-shape' projection of `gmacs-extract' on the replayed
fixture, pretty-printed.  Returns the files written.

THIS IS NEVER CALLED BY THE SUITE.  Regenerating a golden is a deliberate
act: a human must read the resulting diff (git diff test/expected) and
include it in the pull request, because a golden silently regenerated to
match a bug is worse than no golden at all (TESTING.org section 4)."
  (interactive)
  (gmacs-test-require-api 'gmacs-extract 'gmacs-json-encode)
  (let ((written nil))
    (dolist (name (or names (gmacs-test-fixture-names)))
      (let* ((model (gmacs-test-with-fixture name
                      (gmacs-test-extract (current-buffer))))
             (text (concat (gmacs-test--json-pretty
                            (gmacs-test-model-shape model) 0)
                           "\n"))
             (file (gmacs-test-expected-file name)))
        (make-directory (file-name-directory file) t)
        (let ((coding-system-for-write 'utf-8-unix))
          (with-temp-file file
            (insert text)))
        (push file written)))
    (setq written (nreverse written))
    (when (called-interactively-p 'interactive)
      (message "Regenerated %d golden(s); read the diff before committing"
               (length written)))
    written))

(provide 'gmacs-test-capture)

;;; gmacs-test-capture.el ends here
