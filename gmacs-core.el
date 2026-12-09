;;; gmacs-core.el --- View model and extractor registry for Gmacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 John Liu

;; Author: John Liu <John.Liu@mesaaz.gov>

;; This file is part of Gmacs.

;;; Commentary:

;; This is the shared substrate every other Gmacs module depends on.  It
;; requires nothing else from Gmacs and nothing else from Gmacs may be
;; required here: the dependency graph is strictly layered with this file at
;; the root (API.org section 1).
;;
;; It provides, in order:
;;
;; - Error, logging and failure-containment primitives (API.org section 9).
;;   A Gmacs bug must never wedge the daemon, so `gmacs-safely' turns any
;;   signal into a value.
;;
;; - JSON encoding and decoding through exactly two functions, which bind
;;   `:null-object' and `:false-object' so that elisp nil can never reach the
;;   wire as the JSON object `{}' (API.org section 3.3).
;;
;; - The view model: constructors for every node type of DESIGN.org section 4,
;;   accessors, a depth-first walker, text accounting for invariant I2, and
;;   the single serialisation point `gmacs-model-to-json'.
;;
;; - Stable node ids.  An id is a path, not a counter, because a counter
;;   renumbers everything below an inserted line and so cannot satisfy
;;   DESIGN.org section 4 invariant 2 (API.org section 4.5).
;;
;; - The font-lock harvester: `gmacs-faces-at', `gmacs-face-class',
;;   `gmacs-spans-in-region' and `gmacs-lines-in-region'.  Every extractor
;;   module calls these and none reimplements them.  Fontification is only
;;   ever forced over the requested region, never over the whole buffer
;;   (DESIGN.org section 5).
;;
;; - The extractor registry: registration, probe evaluation, priority
;;   resolution, the buffer-local override and the customize override
;;   (DESIGN.org D4, API.org section 5).  The registry is fully functional
;;   with zero registrants.
;;
;; - `gmacs-extract', the one entry point, which turns a buffer and a region
;;   into a complete model envelope and never signals.
;;
;; No extractor is implemented here.  No `defcustom' is defined here; the
;; settings this file consults live in gmacs-settings.el and are read through
;; `gmacs--setting', which supplies the documented default until that file is
;; loaded.

;;; Code:

(require 'cl-lib)                       ; cl-defun
(require 'subr-x)                       ; string-empty-p, string-trim, hash-table-values

;;;; Forward declarations
;;
;; These are `defcustom' in gmacs-settings.el, which requires this file.  We
;; may not require it back, so they are declared special without a value and
;; read through `gmacs--setting'.

(defvar gmacs-id-max-length)
(defvar gmacs-render-margin)
(defvar gmacs-render-span)
(defvar gmacs-fontify-timeout)
(defvar gmacs-extractor-overrides)
(defvar gmacs-debug)

(declare-function gmacs-actions-for-buffer "gmacs-actions" (buffer &optional pos))

(defun gmacs--setting (symbol default)
  "Return the value of SYMBOL if it is bound, otherwise DEFAULT.
Used for the gmacs-settings.el customization variables that this file
consults but may not require."
  (if (boundp symbol) (symbol-value symbol) default))

;;;; Constants

(defconst gmacs-schema-version 1
  "The view-model schema version Gmacs emits and accepts.
DESIGN.org section 4 defines version 1.  Added fields are additive and do
not bump it; a removed, renamed or retyped field bumps it to 2.")

(defconst gmacs-categories
  '("chat" "outline" "code" "table" "diff" "chart" "generic")
  "The complete list of Gmacs categories.
A category is a view-model type and therefore a browser renderer
\(DESIGN.org section 15).  Extractors are per mode; renderers are per
category.")

(defconst gmacs-node-types
  '("document" "section" "paragraph" "line" "code" "table" "chat" "diff"
    "chart" "button" "html" "span")
  "The complete list of view-model node type strings.
A genuinely new type requires a browser renderer and is therefore a core
change, not an adapter change (DESIGN.org D3).")

(defconst gmacs-column-types '("text" "number" "date")
  "The complete list of table column type strings.
Column type is what makes the generic chart toggle possible.")

(defconst gmacs-turn-roles '("user" "assistant" "system" "tool")
  "The complete list of chat turn roles.")

(defconst gmacs-diff-statuses '("added" "removed" "modified" "renamed")
  "The complete list of diff-file status strings.")

(defconst gmacs-diff-line-kinds '("added" "removed" "context")
  "The complete list of diff-line kind strings.")

(defconst gmacs-chart-kinds '("bar" "line")
  "The complete list of chart kind strings.")

(defconst gmacs-root-id "r"
  "The id of the root document node, always the literal string \"r\".")

(defconst gmacs-procedural-extractor 'gmacs-extractor-procedural
  "The name of the priority-0 extractor that always claims.
It lives in gmacs-procedural.el.  This file only needs to know the symbol,
so that `gmacs-select-extractor' can exclude it from the probe round and
fall back to it afterwards.")

(defconst gmacs-log-buffer-name " *gmacs-log*"
  "Name of the Gmacs log buffer.
The leading space hides it from the user's buffer list.")

;;;; Errors, logging and failure containment

(define-error 'gmacs-error "Gmacs error")

(defun gmacs-error (format &rest args)
  "Signal `gmacs-error' with FORMAT and ARGS formatted as its data.
This is how Gmacs reports its own invariant violations.  It always
signals and therefore never returns."
  (signal 'gmacs-error (list (apply #'format format args))))

(defun gmacs-log (level format &rest args)
  "Log a message at LEVEL, formatting FORMAT with ARGS.
LEVEL is one of `debug', `info', `warn' or `error'.  The line is written
to the hidden buffer named by `gmacs-log-buffer-name'.  At `warn' and
`error' it is additionally reported through `display-warning' with the
`gmacs' type, so a real problem is visible without the user having to
know the log buffer exists.  `debug' is suppressed unless `gmacs-debug'
is non-nil.

This function never signals, because it is called from process filters,
sentinels and timers.  The session token must never be passed to it."
  (condition-case nil
      (unless (and (eq level 'debug) (not (gmacs--setting 'gmacs-debug nil)))
        (let ((message (apply #'format format args)))
          (with-current-buffer (get-buffer-create gmacs-log-buffer-name)
            (let ((inhibit-read-only t))
              (goto-char (point-max))
              (insert (format-time-string "[%Y-%m-%d %H:%M:%S] ")
                      (upcase (symbol-name level))
                      " " message "\n")))
          (when (memq level '(warn error))
            (display-warning 'gmacs message
                             (if (eq level 'error) :error :warning)))))
    (error nil))
  nil)

(defun gmacs--condition-message (err)
  "Return a human-readable message for the condition ERR."
  (condition-case nil
      (if (eq (car-safe err) 'gmacs-error)
          (or (car-safe (cdr-safe err)) "Gmacs error")
        (error-message-string err))
    (error "Unprintable error")))

(defun gmacs--condition-code (err)
  "Return the error-code string for the condition ERR.
`gmacs-error' reports its own symbol name; anything else is
\"internal\"."
  (if (eq (car-safe err) 'gmacs-error) "gmacs-error" "internal"))

(defun gmacs--safely-failure (err context)
  "Build the failure result for condition ERR raised inside CONTEXT.
Logs and returns the `:error' result expected by `gmacs-safely'."
  (let ((message (gmacs--condition-message err)))
    (gmacs-log 'error "%s: %s" context message)
    (list :error (list :code (gmacs--condition-code err)
                       :message message
                       :detail context))))

(defmacro gmacs-safely (context &rest body)
  "Evaluate BODY, catching every error.
CONTEXT is a string describing what was being attempted; it is used in
the log and in the message sent to the browser.

Returns (:ok VALUE) on success, or
\(:error (:code CODE :message MESSAGE :detail CONTEXT)) on failure, where
CODE is \"gmacs-error\" for a `gmacs-error' and \"internal\" for any
other signal.  Never rethrows.  A quit is not caught."
  (declare (indent 1) (debug (form body)))
  (let ((err (gensym "gmacs--err")))
    `(condition-case ,err
         (list :ok (progn ,@body))
       (error (gmacs--safely-failure ,err ,context)))))

(defun gmacs-result-ok-p (result)
  "Return t when RESULT is an `:ok' result from `gmacs-safely'."
  (eq (car-safe result) :ok))

(defun gmacs-result-value (result)
  "Return the value carried by the `:ok' RESULT, or nil."
  (and (gmacs-result-ok-p result) (cadr result)))

(defun gmacs-result-error (result)
  "Return the error plist carried by the `:error' RESULT, or nil."
  (and (eq (car-safe result) :error) (cadr result)))

;;;; JSON

(defun gmacs-json-encode (value)
  "Encode VALUE as a JSON string.
The only JSON encoder in Gmacs.  Binds the null and false objects to
`:null' and `:false' so that elisp nil, which is the empty plist and
would otherwise silently serialise as the JSON object `{}', can never
reach the wire by accident.

JSON text is Unicode, and `json-serialize' refuses any string holding a
character that is not: a raw eight-bit byte, a unibyte non-ASCII byte or
a lone surrogate.  Buffer text, buffer names and file names can all
hold those, so when the first attempt is refused VALUE is copied with
each such character replaced by U+FFFD and encoded again.  One
character becomes one character, so every position and length a view
model carries stays true.  VALUE itself is never modified."
  (condition-case nil
      (json-serialize value :null-object :null :false-object :false)
    (wrong-type-argument
     (json-serialize (gmacs--json-sanitize value)
                     :null-object :null :false-object :false))))

(defun gmacs--json-char-ok-p (char)
  "Return non-nil when CHAR may appear in a JSON string.
Everything in Unicode except the surrogate block; raw bytes lie above
the Unicode range and are refused with it."
  (and (< char #x110000)
       (not (<= #xD800 char #xDFFF))))

(defun gmacs--json-sanitize-string (string)
  "Return STRING, or a copy with each non-Unicode character as U+FFFD.
The result has exactly as many characters as STRING."
  (let ((text (if (multibyte-string-p string)
                  string
                (string-to-multibyte string))))
    (if (seq-every-p #'gmacs--json-char-ok-p text)
        text
      (apply #'string
             (mapcar (lambda (char)
                       (if (gmacs--json-char-ok-p char) char #xFFFD))
                     text)))))

(defun gmacs--json-sanitize (value)
  "Return VALUE with every string made safe for `json-serialize'.
Walks vectors, plists, alists and hash tables, copying as it goes, and
leaves numbers, keywords and other symbols alone."
  (cond
   ((stringp value) (gmacs--json-sanitize-string value))
   ((vectorp value) (vconcat (mapcar #'gmacs--json-sanitize value)))
   ((consp value)
    (let ((out nil)
          (tail value))
      (while (consp tail)
        (push (gmacs--json-sanitize (car tail)) out)
        (setq tail (cdr tail)))
      (let ((result (nreverse out)))
        ;; An alist cell: keep the dotted tail.
        (when tail
          (setcdr (last result) (gmacs--json-sanitize tail)))
        result)))
   ((hash-table-p value)
    (let ((copy (make-hash-table :test (hash-table-test value)
                                 :size (hash-table-count value))))
      (maphash (lambda (key item)
                 (puthash (gmacs--json-sanitize key)
                          (gmacs--json-sanitize item)
                          copy))
               value)
      copy))
   (t value)))

(defun gmacs-json-decode (string)
  "Decode the JSON text STRING into a keyword plist.
The only JSON decoder in Gmacs.  Objects become plists with keyword
keys, arrays become vectors, JSON null becomes `:null' and JSON false
becomes `:false', so decoded values obey exactly the same conventions as
values Gmacs constructs itself."
  (json-parse-string string
                     :object-type 'plist
                     :array-type 'array
                     :null-object :null
                     :false-object :false))

;;;; Coercion helpers
;;
;; The one place where elisp nil is tolerated, precisely so that it cannot
;; reach the wire (API.org section 4.3).

(defun gmacs--plain (value)
  "Return VALUE with text properties stripped, if it is a string."
  (if (stringp value) (substring-no-properties value) value))

(defun gmacs--req-string (value field)
  "Return VALUE as a plain string, or signal that FIELD is missing."
  (unless (stringp value)
    (gmacs-error "Gmacs: required field :%s must be a string, got %S"
                 field value))
  (substring-no-properties value))

(defun gmacs--req-member (value field allowed)
  "Return VALUE as a plain string after checking it is in ALLOWED.
FIELD names the field for the error message."
  (let ((string (gmacs--req-string value field)))
    (unless (member string allowed)
      (gmacs-error "Gmacs: :%s must be one of %S, got %S" field allowed string))
    string))

(defun gmacs--req-id (value)
  "Return the node id VALUE as a plain, non-empty string."
  (let ((id (gmacs--req-string value "id")))
    (when (string-empty-p id)
      (gmacs-error "Gmacs: :id must not be empty"))
    id))

(defun gmacs--req-pos (value)
  "Return the buffer position VALUE as an integer.
POS is a 1-based Emacs buffer position, never a marker and never an
offset into the region."
  (cond
   ((integerp value) value)
   ((markerp value) (marker-position value))
   (t (gmacs-error "Gmacs: :pos must be an integer, got %S" value))))

(defun gmacs--req-int (value field default)
  "Return VALUE as an integer, or DEFAULT when VALUE is nil.
FIELD names the field for the error message."
  (cond
   ((null value) default)
   ((integerp value) value)
   (t (gmacs-error "Gmacs: :%s must be an integer, got %S" field value))))

(defun gmacs--opt-string (value)
  "Return VALUE as a plain string, or `:null' when it is absent."
  (cond
   ((or (null value) (eq value :null)) :null)
   ((stringp value) (substring-no-properties value))
   ((symbolp value) (symbol-name value))
   (t (format "%s" value))))

(defun gmacs--opt-number (value)
  "Return VALUE when it is a number, or `:null' when it is absent."
  (cond
   ((or (null value) (eq value :null)) :null)
   ((numberp value) value)
   (t (gmacs-error "Gmacs: expected a number or nil, got %S" value))))

(defun gmacs--bool (value)
  "Return t or `:false' for VALUE.
Elisp nil and `:false' both become `:false'; anything else becomes t."
  (if (or (null value) (eq value :false)) :false t))

(defun gmacs--vec (value)
  "Return VALUE as a vector, defaulting an absent VALUE to the empty vector.
Arrays in the view model are always vectors: an elisp list in an array
position serialises to a JSON object and is a bug."
  (cond
   ((null value) (vector))
   ((vectorp value) value)
   ((listp value) (vconcat value))
   (t (gmacs-error "Gmacs: expected a vector or list, got %S" value))))

(defun gmacs--string-vec (value field)
  "Return VALUE as a vector of plain strings.
FIELD names the field for the error message."
  (let ((items (gmacs--vec value)))
    (vconcat (mapcar (lambda (item)
                       (if (stringp item)
                           (substring-no-properties item)
                         (gmacs-error "Gmacs: :%s must hold strings, got %S"
                                      field item)))
                     items))))

(defun gmacs--confidence (value default)
  "Return VALUE clamped into [0.0, 1.0] as a float, or DEFAULT when absent."
  (let ((number (if (numberp value) value default)))
    (float (max 0.0 (min 1.0 (if (numberp number) number 0.0))))))

(defun gmacs--plistp (value)
  "Return non-nil when VALUE looks like a non-empty keyword plist."
  (and (consp value) (keywordp (car value))))

;;;; Ids
;;
;; An id is a path, not a counter (API.org section 4.5).

(defun gmacs-id-sanitize (s)
  "Return S reduced to a safe id component.
S is downcased, every character outside [a-z0-9_-] is replaced by an
underscore, runs of underscores are collapsed, the result is truncated to
24 characters, and an empty result becomes \"x\"."
  (let* ((text (if (stringp s) (substring-no-properties s) (format "%s" s)))
         (mapped (replace-regexp-in-string "[^a-z0-9_-]" "_" (downcase text) t t))
         (collapsed (replace-regexp-in-string "_+" "_" mapped t t))
         (clipped (if (> (length collapsed) 24) (substring collapsed 0 24) collapsed)))
    (if (string-empty-p clipped) "x" clipped)))

(defun gmacs-pos-key (pos)
  "Return the sibling key for a node originating at buffer position POS."
  (format "p%d" (gmacs--req-pos pos)))

(defun gmacs-make-id (parent-id key)
  "Return a stable node id for KEY under PARENT-ID.
PARENT-ID is the parent node's id, or nil for the root.  KEY is a short
string identifying this node among its siblings; it is passed through
`gmacs-id-sanitize'.  A result longer than `gmacs-id-max-length' is
replaced by a deterministic hash, so the id remains stable across
re-renders."
  (let* ((part (gmacs-id-sanitize key))
         (id (if (and (stringp parent-id) (not (string-empty-p parent-id)))
                 (concat parent-id "/" part)
               part))
         (limit (gmacs--setting 'gmacs-id-max-length 96)))
    (if (and (integerp limit) (> (length id) limit))
        (concat "h" (substring (secure-hash 'sha1 id) 0 16))
      id)))

;;;; Node constructors
;;
;; Every constructor is a `cl-defun' with keyword arguments, returns a plist
;; in the field order of API.org section 4.2, and strips text properties from
;; every string it is given.

(cl-defun gmacs-node-document (&key id pos children)
  "Build a document node.
ID and POS are required.  CHILDREN is a vector of nodes and defaults to
the empty vector.  The root document node's ID is always
`gmacs-root-id'."
  (list :type "document"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :children (gmacs--vec children)))

(cl-defun gmacs-node-section (&key id pos level title collapsed children)
  "Build a section node.
ID, POS and TITLE are required.  LEVEL is an integer of at least 1 and
defaults to 1.  COLLAPSED defaults to `:false'.  CHILDREN is a vector of
nodes and defaults to the empty vector."
  (list :type "section"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :level (max 1 (gmacs--req-int level "level" 1))
        :title (gmacs--req-string title "title")
        :collapsed (gmacs--bool collapsed)
        :children (gmacs--vec children)))

(cl-defun gmacs-node-paragraph (&key id pos spans)
  "Build a paragraph node.
ID and POS are required.  SPANS is a vector of spans and defaults to the
empty vector."
  (list :type "paragraph"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :spans (gmacs--vec spans)))

(cl-defun gmacs-node-line (&key id pos spans)
  "Build a line node, used for terminal-ish and log content.
ID and POS are required.  SPANS is a vector of spans and defaults to the
empty vector.  The trailing newline is not part of any span;
`gmacs-node-text' reinserts it between siblings."
  (list :type "line"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :spans (gmacs--vec spans)))

(cl-defun gmacs-node-code (&key id pos language spans)
  "Build a code node.
ID and POS are required.  LANGUAGE is a lowercase language string or
`:null'.  SPANS is a vector of spans and defaults to the empty vector."
  (list :type "code"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :language (gmacs--opt-string language)
        :spans (gmacs--vec spans)))

(cl-defun gmacs-node-table (&key id pos columns rows sortable)
  "Build a table node.
ID and POS are required.  COLUMNS is a vector built with `gmacs-column'
and ROWS a vector built with `gmacs-row'; both default to the empty
vector.  SORTABLE defaults to `:false'."
  (list :type "table"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :columns (gmacs--vec columns)
        :rows (gmacs--vec rows)
        :sortable (gmacs--bool sortable)))

(cl-defun gmacs-node-chat (&key id pos turns)
  "Build a chat node.
ID and POS are required.  TURNS is a vector built with `gmacs-turn' and
defaults to the empty vector."
  (list :type "chat"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :turns (gmacs--vec turns)))

(cl-defun gmacs-node-diff (&key id pos files)
  "Build a diff node.
ID and POS are required.  FILES is a vector built with `gmacs-diff-file'
and defaults to the empty vector."
  (list :type "diff"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :files (gmacs--vec files)))

(cl-defun gmacs-node-chart (&key id pos kind series source-table-id)
  "Build a chart node.
ID and POS are required.  KIND is \"bar\" or \"line\" and defaults to
\"bar\".  SERIES is a vector built with `gmacs-series'.
SOURCE-TABLE-ID is the id of the table this chart was derived from, or
`:null'.

A chart is derived, not source text, so it is exempt from content-loss
accounting."
  (list :type "chart"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :kind (gmacs--req-member (or kind "bar") "kind" gmacs-chart-kinds)
        :series (gmacs--vec series)
        :sourceTableId (gmacs--opt-string source-table-id)))

(cl-defun gmacs-node-button (&key id pos label command args binding doc)
  "Build a button node.
ID, POS, LABEL and COMMAND are required.  ARGS is a vector and defaults
to the empty vector.  BINDING is the key description shown on the button
and DOC the command's documentation; both default to `:null'.

The binding is surfaced deliberately: Gmacs teaches Emacs rather than
hiding it."
  (list :type "button"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :label (gmacs--req-string label "label")
        :command (gmacs--req-string
                  ;; nil is a symbol too; it must not become "nil".
                  (if (and command (symbolp command) (not (keywordp command)))
                      (symbol-name command)
                    command)
                  "command")
        :args (gmacs--vec args)
        :binding (gmacs--opt-string binding)
        :doc (gmacs--opt-string doc)))

(cl-defun gmacs-node-html (&key id pos html)
  "Build an html escape-hatch node.
ID, POS and HTML are required.  The adapter owns its own escaping.

An html node is exempt from content-loss accounting, so an extractor
that emits one must register the buffer range it covers with
`gmacs-record-opaque-range' or invariant I2 goes red, which is the
correct outcome: an unaccounted-for html node is indistinguishable from
lost text."
  (list :type "html"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :html (gmacs--req-string html "html")))

(cl-defun gmacs-span (&key id pos text face link)
  "Build a span, the leaf node of the view model.
ID, POS and TEXT are required.  FACE is the Gmacs face class string, or
`:null'.  LINK is the link target string, or `:null'."
  (list :type "span"
        :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :text (gmacs--req-string text "text")
        :face (gmacs--opt-string face)
        :link (gmacs--opt-string link)))

;;;; Sub-structure constructors

(cl-defun gmacs-column (&key key label type)
  "Build a table column.
KEY and LABEL are required.  TYPE is one of \"text\", \"number\" or
\"date\" and defaults to \"text\".

A column is metadata rather than content, so it is the one structure
without an id and a position: it does not originate at a buffer position
and is never individually patched.  Column TYPE is what makes a generic
table-to-chart toggle possible."
  (list :key (gmacs--req-string key "key")
        :label (gmacs--req-string label "label")
        :type (gmacs--req-member (or type "text") "type" gmacs-column-types)))

(cl-defun gmacs-row (&key id pos cells values)
  "Build a table row.
ID and POS are required.  CELLS is a vector of display strings.  VALUES
is the parallel numeric projection used by charts: index I of VALUES
corresponds to index I of CELLS and is a number when that column's type
is \"number\" or \"date\" (dates as Unix seconds), `:null' otherwise.
VALUES is padded with `:null' to the length of CELLS."
  (let* ((cell-vec (gmacs--string-vec cells "cells"))
         (raw (gmacs--vec values))
         (width (length cell-vec))
         (value-vec (make-vector width :null)))
    (when (> (length raw) width)
      (gmacs-log 'warn "Row %s has %d values for %d cells; extras dropped"
                 id (length raw) width)
      (setq raw (substring raw 0 width)))
    (dotimes (i (length raw))
      (aset value-vec i (gmacs--opt-number (aref raw i))))
    (list :id (gmacs--req-id id)
          :pos (gmacs--req-pos pos)
          :cells cell-vec
          :values value-vec)))

(cl-defun gmacs-turn (&key id pos role author time children)
  "Build a chat turn.
ID, POS and ROLE are required; ROLE is one of \"user\", \"assistant\",
\"system\" or \"tool\".  AUTHOR is a display name or `:null'.  TIME is
Unix seconds or `:null'.  CHILDREN is a vector of nodes."
  (list :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :role (gmacs--req-member role "role" gmacs-turn-roles)
        :author (gmacs--opt-string author)
        :time (gmacs--opt-number time)
        :children (gmacs--vec children)))

(cl-defun gmacs-diff-file (&key id pos path old-path status hunks)
  "Build a diff file.
ID, POS, PATH and STATUS are required; STATUS is one of \"added\",
\"removed\", \"modified\" or \"renamed\".  OLD-PATH is the pre-rename
path or `:null'.  HUNKS is a vector built with `gmacs-diff-hunk'."
  (list :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :path (gmacs--req-string path "path")
        :oldPath (gmacs--opt-string old-path)
        :status (gmacs--req-member status "status" gmacs-diff-statuses)
        :hunks (gmacs--vec hunks)))

(cl-defun gmacs-diff-hunk (&key id pos header old-start old-count
                                new-start new-count lines)
  "Build a diff hunk.
ID, POS and HEADER are required.  OLD-START, OLD-COUNT, NEW-START and
NEW-COUNT are integers defaulting to 0.  LINES is a vector built with
`gmacs-diff-line'."
  (list :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :header (gmacs--req-string header "header")
        :oldStart (gmacs--req-int old-start "oldStart" 0)
        :oldCount (gmacs--req-int old-count "oldCount" 0)
        :newStart (gmacs--req-int new-start "newStart" 0)
        :newCount (gmacs--req-int new-count "newCount" 0)
        :lines (gmacs--vec lines)))

(cl-defun gmacs-diff-line (&key id pos kind old-line new-line text)
  "Build a diff line.
ID, POS, KIND and TEXT are required; KIND is one of \"added\",
\"removed\" or \"context\".  OLD-LINE and NEW-LINE are line numbers or
`:null'.  TEXT excludes the leading +, - or space marker, which the
browser derives from KIND."
  (list :id (gmacs--req-id id)
        :pos (gmacs--req-pos pos)
        :kind (gmacs--req-member kind "kind" gmacs-diff-line-kinds)
        :oldLine (gmacs--opt-number old-line)
        :newLine (gmacs--opt-number new-line)
        :text (gmacs--req-string text "text")))

(cl-defun gmacs-series (&key id label points)
  "Build a chart series.
ID and LABEL are required.  POINTS is a vector built with `gmacs-point'.
A series has no position: it is derived from a table or from `git log',
not from one place in the buffer."
  (list :id (gmacs--req-id id)
        :label (gmacs--req-string label "label")
        :points (gmacs--vec points)))

(cl-defun gmacs-point (&key x y label)
  "Build one point of a chart series.
X is the categorical or date value, Y the number, and LABEL an optional
display string defaulting to `:null'."
  (when (null x)
    (gmacs-error "Gmacs: a chart point requires :x"))
  (list :x (gmacs--plain x)
        :y (let ((value (gmacs--opt-number y)))
             (if (eq value :null)
                 (gmacs-error "Gmacs: a chart point requires a numeric :y")
               value))
        :label (gmacs--opt-string label)))

(cl-defun gmacs-action (&key id label binding doc primary destructive)
  "Build an action, a command exposed to the GUI.
ID and LABEL are required; ID is the command name as a string.  BINDING
is the key description and DOC the first line of the real docstring;
both default to `:null'.  PRIMARY and DESTRUCTIVE default to `:false'.

BINDING is surfaced in the UI on purpose: a beginner clicks the labelled
button, sees the key sequence on it, and some weeks later uses the
keyboard."
  (list :id (gmacs--req-string
             ;; nil is a symbol too; it must not become "nil".
             (if (and id (symbolp id) (not (keywordp id)))
                 (symbol-name id)
               id)
             "id")
        :label (gmacs--req-string label "label")
        :binding (gmacs--opt-string binding)
        :doc (gmacs--opt-string doc)
        :primary (gmacs--bool primary)
        :destructive (gmacs--bool destructive)))

;;;; Node accessors and traversal

(defun gmacs-node-type (node)
  "Return the type string of NODE, or nil for a sub-structure."
  (plist-get node :type))

(defun gmacs-node-id (node)
  "Return the id string of NODE."
  (plist-get node :id))

(defun gmacs-node-pos (node)
  "Return the buffer position of NODE."
  (plist-get node :pos))

(defun gmacs-node-get (node prop)
  "Return the value of the keyword PROP in NODE."
  (plist-get node prop))

(defun gmacs-node-put (node prop value)
  "Set the keyword PROP of NODE to VALUE and return NODE, destructively."
  (plist-put node prop value))

(defconst gmacs--children-field-by-type
  '(("document" . :children)
    ("section" . :children)
    ("paragraph" . :spans)
    ("line" . :spans)
    ("code" . :spans)
    ("table" . :rows)
    ("chat" . :turns)
    ("diff" . :files)
    ("chart" . :series))
  "Map from node type string to the plist key holding its child nodes.
Only `gmacs--children-field' consults this; nothing else may hardcode
the mapping.")

(defun gmacs--children-field (node)
  "Return the plist key under which NODE stores its child nodes, or nil.
Typed nodes are resolved through `gmacs--children-field-by-type'.
Sub-structures carry no type, so they are resolved structurally: a turn
holds :children, a diff-file holds :hunks and a diff-hunk holds :lines."
  (let* ((type (gmacs-node-type node))
         (entry (and type (assoc type gmacs--children-field-by-type))))
    (cond
     (entry (cdr entry))
     (type nil)                        ; span, button, html: leaves
     ((plist-member node :children) :children)
     ((plist-member node :hunks) :hunks)
     ((plist-member node :lines) :lines)
     (t nil))))

(defun gmacs-node-children (node)
  "Return the child nodes of NODE as a vector, whatever the type calls them.
Document and section use :children, paragraph, line and code use :spans,
chat uses :turns, table uses :rows, diff uses :files, chart uses
:series, a turn uses :children, a diff-file uses :hunks and a diff-hunk
uses :lines.  Spans, buttons and html nodes have no children.

This is the one function that knows the container-field-per-type
mapping."
  (let ((field (gmacs--children-field node)))
    (if field (gmacs--vec (plist-get node field)) (vector))))

(defun gmacs-node-set-children (node vector)
  "Write VECTOR into NODE's child field and return NODE, destructively."
  (let ((field (gmacs--children-field node)))
    (if field
        (plist-put node field (gmacs--vec vector))
      (gmacs-error "Gmacs: node of type %S has no children field"
                   (gmacs-node-type node)))))

(defun gmacs-node-walk (node fn)
  "Call FN on NODE and every descendant, depth-first and pre-order.
FN is called as (FN NODE DEPTH), where the depth of NODE itself is 0.
Descent uses `gmacs-node-children', so it reaches sub-structures.
Always returns nil."
  (let ((stack (list (cons node 0))))
    (while stack
      (let* ((entry (pop stack))
             (current (car entry))
             (depth (cdr entry)))
        (when (gmacs--plistp current)
          (funcall fn current depth)
          (let ((children (gmacs-node-children current))
                (pushed nil))
            (dotimes (i (length children))
              (push (cons (aref children i) (1+ depth)) pushed))
            ;; `pushed' is reversed, so pushing it on gives document order.
            (dolist (child pushed)
              (push child stack)))))))
  nil)

(defun gmacs-node-find (node id)
  "Return the node at or below NODE whose id is ID, or nil."
  (catch 'gmacs--found
    (gmacs-node-walk node
                     (lambda (candidate _depth)
                       (when (equal (gmacs-node-id candidate) id)
                         (throw 'gmacs--found candidate))))
    nil))

(defun gmacs-node-parent (node id)
  "Return the parent, at or below NODE, of the node whose id is ID, or nil."
  (catch 'gmacs--found
    (gmacs-node-walk node
                     (lambda (candidate _depth)
                       (let ((children (gmacs-node-children candidate)))
                         (dotimes (i (length children))
                           (when (equal (gmacs-node-id (aref children i)) id)
                             (throw 'gmacs--found candidate))))))
    nil))

(defun gmacs-dedupe-ids (root)
  "Make every id at or below ROOT unique and return ROOT, destructively.
ROOT is walked in document order.  The first node to claim an id keeps
it; the Nth subsequent claimant gets ID~N.  Deterministic: the same tree
always dedupes identically.

`gmacs-extract' calls this on every model before returning.  No
extractor calls it and no extractor works around it."
  (let ((seen (make-hash-table :test 'equal)))
    (gmacs-node-walk
     root
     (lambda (node _depth)
       (let ((id (gmacs-node-id node)))
         (when (stringp id)
           (let ((count (gethash id seen 0)))
             (puthash id (1+ count) seen)
             (when (> count 0)
               (gmacs-node-put node :id (format "%s~%d" id (1+ count))))))))))
  root)

;;;; Content accounting (invariant I2)

(defun gmacs--children-text (node separator)
  "Return the text of NODE's children joined by SEPARATOR."
  (let ((children (gmacs-node-children node))
        (parts nil))
    (dotimes (i (length children))
      (push (gmacs-node-text (aref children i)) parts))
    (mapconcat #'identity (nreverse parts) separator)))

(defun gmacs-node-text (node)
  "Return the source text NODE accounts for, in document order.
A span and a diff-line contribute their text, a row its cells joined by
a tab, a section its title followed by its children.  An html node, a
chart and a button contribute the empty string: html is markup rather
than text and opts out through `gmacs-record-opaque-range', while charts
and buttons are derived rather than harvested.  Every other type
contributes the concatenation of its children.

Children are separated by a newline under document, section, chat, turn,
table, diff, diff-file and diff-hunk, and by nothing between spans.

This is the definition invariant I2 asserts against: the formatter is
permitted to misclassify, and never permitted to silently drop the
user's content."
  (if (not (gmacs--plistp node))
      ""
    (let ((type (gmacs-node-type node)))
      (cond
       ((equal type "span") (or (plist-get node :text) ""))
       ((member type '("html" "chart" "button")) "")
       ((equal type "section")
        (let ((title (or (plist-get node :title) ""))
              (body (gmacs--children-text node "\n")))
          (cond
           ((string-empty-p body) title)
           ((string-empty-p title) body)
           (t (concat title "\n" body)))))
       ((member type '("paragraph" "line" "code"))
        (gmacs--children-text node ""))
       ((and (null type) (plist-member node :cells))
        (mapconcat #'identity (append (plist-get node :cells) nil) "\t"))
       ((and (null type) (plist-member node :kind) (plist-member node :text))
        (or (plist-get node :text) ""))
       ;; document, table, chat, diff, turn, diff-file, diff-hunk, series.
       (t (gmacs--children-text node "\n"))))))

(defun gmacs-text-normalize (string)
  "Return STRING with CRLF turned to LF, whitespace runs collapsed and trimmed.
This is the \"modulo whitespace\" of DESIGN.org section 4 invariant 3,
defined once so that the invariant test and the extractors cannot
disagree."
  (let* ((text (if (stringp string) (substring-no-properties string) ""))
         (unix (replace-regexp-in-string "\r\n?" "\n" text t t))
         (collapsed (replace-regexp-in-string "[ \t\n\r\f\v]+" " " unix t t)))
    (string-trim collapsed)))

(defvar gmacs--opaque-ranges nil
  "Buffer ranges covered by html nodes during the current extraction.
Bound by `gmacs-extract' and appended to by `gmacs-record-opaque-range'.")

(defun gmacs-record-opaque-range (start end)
  "Record that buffer range START to END is covered by an opaque node.
An extractor emitting an html node must call this, because
`gmacs-node-text' returns the empty string for html and the content-loss
invariant would otherwise be unable to tell an escape hatch from lost
text.  Returns nil."
  (when (and (integerp start) (integerp end))
    (push (list :start (min start end) :end (max start end))
          gmacs--opaque-ranges))
  nil)

(defun gmacs--opaque-ranges-vector ()
  "Return the opaque ranges recorded so far, in record order, as a vector."
  (vconcat (reverse gmacs--opaque-ranges)))

;;;; Faces

(defconst gmacs--face-class-alist
  '((font-lock-keyword-face            . "gmacs-face--keyword")
    (font-lock-string-face             . "gmacs-face--string")
    (font-lock-comment-face            . "gmacs-face--comment")
    (font-lock-comment-delimiter-face  . "gmacs-face--comment")
    (font-lock-doc-face                . "gmacs-face--doc")
    (font-lock-doc-markup-face         . "gmacs-face--doc")
    (font-lock-function-name-face      . "gmacs-face--function")
    (font-lock-function-call-face      . "gmacs-face--function")
    (font-lock-variable-name-face      . "gmacs-face--variable")
    (font-lock-variable-use-face       . "gmacs-face--variable")
    (font-lock-type-face               . "gmacs-face--type")
    (font-lock-constant-face           . "gmacs-face--constant")
    (font-lock-builtin-face            . "gmacs-face--builtin")
    (font-lock-preprocessor-face       . "gmacs-face--preprocessor")
    (font-lock-negation-char-face      . "gmacs-face--negation")
    (font-lock-number-face             . "gmacs-face--number")
    (font-lock-operator-face           . "gmacs-face--punctuation")
    (font-lock-punctuation-face        . "gmacs-face--punctuation")
    (font-lock-bracket-face            . "gmacs-face--punctuation")
    (font-lock-delimiter-face          . "gmacs-face--punctuation")
    (font-lock-property-name-face      . "gmacs-face--property")
    (font-lock-property-use-face       . "gmacs-face--property")
    (font-lock-warning-face            . "gmacs-face--warning")
    (warning                           . "gmacs-face--warning")
    (error                             . "gmacs-face--error")
    (compilation-error                 . "gmacs-face--error")
    (success                           . "gmacs-face--success")
    (compilation-info                  . "gmacs-face--success")
    (bold                              . "gmacs-face--bold")
    (italic                            . "gmacs-face--italic")
    (underline                         . "gmacs-face--underline")
    (link                              . "gmacs-face--link")
    (org-link                          . "gmacs-face--link")
    (button                            . "gmacs-face--link")
    (highlight                         . "gmacs-face--highlight")
    (region                            . "gmacs-face--highlight")
    (match                             . "gmacs-face--highlight")
    (shadow                            . "gmacs-face--muted")
    (diff-added                        . "gmacs-face--added")
    (diff-refine-added                 . "gmacs-face--added")
    (diff-removed                      . "gmacs-face--removed")
    (diff-refine-removed               . "gmacs-face--removed")
    (diff-hunk-header                  . "gmacs-face--diff-header")
    (diff-header                       . "gmacs-face--diff-header")
    (diff-file-header                  . "gmacs-face--diff-header")
    (org-level-1                       . "gmacs-face--heading-1")
    (org-level-2                       . "gmacs-face--heading-2")
    (org-level-3                       . "gmacs-face--heading-3")
    (org-level-4                       . "gmacs-face--heading-4")
    (org-level-5                       . "gmacs-face--heading-5")
    (org-level-6                       . "gmacs-face--heading-6")
    (org-level-7                       . "gmacs-face--heading-7")
    (org-level-8                       . "gmacs-face--heading-8")
    (magit-section-heading             . "gmacs-face--heading-2")
    (magit-branch-local                . "gmacs-face--branch")
    (magit-branch-remote               . "gmacs-face--branch")
    (magit-hash                        . "gmacs-face--hash"))
  "The complete Emacs-face to Gmacs-face-class map.
Anything absent maps to nil and the span renders unstyled.  The map is
deliberately closed: an open-ended mapping would make the stylesheet
unbounded.")

(defvar gmacs--face-class-table
  (let ((table (make-hash-table :test 'eq)))
    (dolist (cell gmacs--face-class-alist)
      (puthash (car cell) (cdr cell) table))
    table)
  "Hash-table form of `gmacs--face-class-alist', keyed by face symbol.")

(defun gmacs-face-class (face)
  "Return the Gmacs CSS class for FACE, or nil.
FACE is a face symbol, a face name string, a list of either, or nil.
For a list, the first element that maps wins.  Mapping happens in elisp
so the browser never parses Emacs face names and the stylesheet styles a
closed set."
  (cond
   ((null face) nil)
   ((symbolp face) (gethash face gmacs--face-class-table))
   ((stringp face) (gethash (intern-soft face) gmacs--face-class-table))
   ((consp face)
    (if (keywordp (car face))
        nil                             ; an anonymous face plist
      (let ((result nil)
            (rest face))
        (while (and rest (null result))
          (setq result (gmacs-face-class (car rest)))
          (setq rest (cdr rest)))
        result)))
   (t nil)))

(defun gmacs--face-names (value)
  "Return, in order, the list of face symbols named by VALUE.
VALUE may be a symbol, a face-name string, an anonymous face plist,
which names nothing, or a possibly improper list mixing those."
  (cond
   ((null value) nil)
   ((symbolp value) (list value))
   ((stringp value) (let ((symbol (intern-soft value)))
                      (and symbol (list symbol))))
   ((and (consp value) (keywordp (car value))) nil)
   ((consp value)
    (let ((result nil)
          (rest value))
      (while (consp rest)
        (setq result (append result (gmacs--face-names (car rest))))
        (setq rest (cdr rest)))
      (when rest
        (setq result (append result (gmacs--face-names rest))))
      result))
   (t nil)))

(defun gmacs--overlay-inner-p (a b)
  "Return non-nil when overlay A is inside overlay B, for sorting.
Shorter overlays sort first; equal lengths are broken by higher
`priority' first."
  (let ((span-a (- (overlay-end a) (overlay-start a)))
        (span-b (- (overlay-end b) (overlay-start b)))
        (prio-a (overlay-get a 'priority))
        (prio-b (overlay-get b 'priority)))
    (if (/= span-a span-b)
        (< span-a span-b)
      (> (if (numberp prio-a) prio-a 0)
         (if (numberp prio-b) prio-b 0)))))

(defun gmacs-faces-at (pos)
  "Return the list of face symbols in effect at buffer position POS.
Merges overlay faces, innermost overlay first, then the `face' text
property, then the `font-lock-face' text property, so that the first
element is the one display would win with.  Never signals."
  (condition-case nil
      (let ((faces nil))
        (dolist (overlay (sort (overlays-at pos t) #'gmacs--overlay-inner-p))
          (setq faces (append faces (gmacs--face-names (overlay-get overlay 'face)))))
        (setq faces (append faces (gmacs--face-names (get-text-property pos 'face))))
        (setq faces (append faces (gmacs--face-names (get-text-property pos 'font-lock-face))))
        (delete-dups faces))
    (error nil)))

(defun gmacs--string-property (pos prop)
  "Return the char property PROP at POS when it is a non-empty string."
  (let ((value (get-char-property pos prop)))
    (and (stringp value) (not (string-empty-p value))
         (substring-no-properties value))))

(defun gmacs--link-at (pos)
  "Return the link target string at buffer position POS, or nil.
Recognises, in this order: `shr-url'; a goto-address overlay; the
`htmlize-link' plist Org puts on every link it fontifies, whose :uri is
the target; an `org-link' property, for the modes that set one; and a
`button' carrying a `url'.

A button with no `url' has no target string and is not a link.  Its
`help-echo' is a tooltip, not somewhere to go, and `gmacs-follow-link'
opens targets and never pushes buttons.  Never signals."
  (condition-case nil
      (or (gmacs--string-property pos 'shr-url)
          (gmacs--string-property pos 'goto-address)
          (let ((link (get-char-property pos 'htmlize-link)))
            (and (gmacs--plistp link)
                 (stringp (plist-get link :uri))
                 (not (string-empty-p (plist-get link :uri)))
                 (substring-no-properties (plist-get link :uri))))
          (let ((link (get-char-property pos 'org-link)))
            (cond
             ((and (stringp link) (not (string-empty-p link)))
              (substring-no-properties link))
             ((and (gmacs--plistp link) (stringp (plist-get link :raw-link)))
              (substring-no-properties (plist-get link :raw-link)))
             (t nil)))
          (and (get-char-property pos 'button)
               (gmacs--string-property pos 'url)))
    (error nil)))

;;;; The shared font-lock harvester

(defun gmacs-spans-in-region (beg end parent-id)
  "Return a vector of spans covering BEG to END exactly, under PARENT-ID.
There are no gaps and no overlaps: one span per maximal run of identical
face and link.  Buttonised text becomes a span whose :link is the target
string.  Each span's id is (gmacs-make-id PARENT-ID (format \"s%d\" POS)).

This is the one font-lock harvester.  gmacs-procedural.el, gmacs-code.el,
gmacs-chat.el and gmacs-vcs.el all call it and none reimplements it."
  (let* ((from (min beg end))
         (to (max beg end))
         (pos from)
         (runs nil))
    (while (< pos to)
      (let* ((raw (next-char-property-change pos to))
             (next (if (and (integerp raw) (> raw pos)) (min raw to) to))
             (face (gmacs-face-class (gmacs-faces-at pos)))
             (link (gmacs--link-at pos))
             (previous (car runs)))
        (if (and previous
                 (= (nth 1 previous) pos)
                 (equal (nth 2 previous) face)
                 (equal (nth 3 previous) link))
            (setcar (cdr previous) next)
          (push (list pos next face link) runs))
        (setq pos next)))
    (vconcat
     (mapcar (lambda (run)
               (gmacs-span :id (gmacs-make-id parent-id (format "s%d" (nth 0 run)))
                           :pos (nth 0 run)
                           :text (buffer-substring-no-properties (nth 0 run) (nth 1 run))
                           :face (nth 2 run)
                           :link (nth 3 run)))
             (nreverse runs)))))

(defun gmacs-lines-in-region (beg end parent-id)
  "Return a vector of line nodes covering BEG to END, under PARENT-ID.
One node per buffer line intersecting the range, clipped to it, each
carrying the spans of `gmacs-spans-in-region'.  The newline itself is
not part of any span; `gmacs-node-text' reinserts it between siblings."
  (let* ((from (min beg end))
         (to (max beg end))
         (nodes nil))
    (save-excursion
      (goto-char from)
      (while (< (point) to)
        (let* ((start (point))
               (finish (min to (line-end-position)))
               (id (gmacs-make-id parent-id (gmacs-pos-key start))))
          (push (gmacs-node-line :id id
                                 :pos start
                                 :spans (gmacs-spans-in-region start finish id))
                nodes)
          (goto-char (min to (1+ (line-end-position))))
          ;; Defensive: a zero-width step would loop forever.
          (when (<= (point) start)
            (goto-char to)))))
    (vconcat (nreverse nodes))))

;;;; The model envelope

(defun gmacs--daemon-name ()
  "Return this daemon's name as a string, defaulting to \"0\"."
  (let ((name (and (boundp 'server-name) (symbol-value 'server-name))))
    (if (and (stringp name) (not (string-empty-p name))) name "0")))

(cl-defun gmacs-make-model (&key buffer category extractor confidence
                                 region view actions opaque-ranges)
  "Build the model envelope for BUFFER.
CATEGORY, EXTRACTOR, CONFIDENCE, REGION, VIEW and ACTIONS describe the
extraction result; the schema version, the session block and the buffer
metadata block are filled in from BUFFER itself.  OPAQUE-RANGES defaults
to the ranges recorded during the current extraction.

EXTRACTOR is the registered extractor name as a string, CONFIDENCE a
float in [0.0, 1.0], REGION a (:start N :end N :bufferEnd N) plist and
VIEW the root document node."
  (let ((buf (or (and (bufferp buffer) buffer)
                 (and (stringp buffer) (get-buffer buffer))
                 (current-buffer)))
        (ranges (if opaque-ranges
                    (gmacs--vec opaque-ranges)
                  (gmacs--opaque-ranges-vector))))
    (with-current-buffer buf
      (list :schemaVersion gmacs-schema-version
            :session (list :daemon (gmacs--daemon-name)
                           :generatedAt (floor (float-time)))
            :buffer (list :name (substring-no-properties (buffer-name))
                          :file (if (buffer-file-name)
                                    (substring-no-properties (buffer-file-name))
                                  :null)
                          :majorMode (symbol-name major-mode)
                          :modified (gmacs--bool (buffer-modified-p))
                          :readOnly (gmacs--bool buffer-read-only)
                          :point (point)
                          :category (gmacs--req-string category "category")
                          :extractor (gmacs--req-string extractor "extractor")
                          :confidence (gmacs--confidence confidence 0.0))
            :region (or region (gmacs-region-for-buffer buf))
            :view view
            :actions (gmacs--vec actions)
            :opaqueRanges ranges))))

(defun gmacs-model-to-json (model)
  "Return MODEL serialised as a JSON string.
The single serialisation point for a model.  It exists as a named
function so that a future schema version 2 has one place to branch."
  (gmacs-json-encode model))

(defun gmacs-model-category (model)
  "Return the category string of MODEL."
  (plist-get (plist-get model :buffer) :category))

(defun gmacs-model-extractor (model)
  "Return the name, as a string, of the extractor that produced MODEL."
  (plist-get (plist-get model :buffer) :extractor))

(defun gmacs-model-confidence (model)
  "Return the confidence of MODEL as a float."
  (plist-get (plist-get model :buffer) :confidence))

(defun gmacs-model-buffer-name (model)
  "Return the name of the buffer MODEL describes."
  (plist-get (plist-get model :buffer) :name))

(defun gmacs-model-view (model)
  "Return the root document node of MODEL."
  (plist-get model :view))

(defun gmacs-model-actions (model)
  "Return the vector of actions carried by MODEL."
  (gmacs--vec (plist-get model :actions)))

(defun gmacs-model-region (model)
  "Return the (:start N :end N :bufferEnd N) region MODEL describes."
  (plist-get model :region))

(defun gmacs-model-opaque-ranges (model)
  "Return the vector of (:start N :end N) ranges covered by html nodes.
The content-loss invariant subtracts these from the region before
comparing, because `gmacs-node-text' returns the empty string for an
html node."
  (gmacs--vec (plist-get model :opaqueRanges)))

(defun gmacs-model-section-titles (model)
  "Return the titles of every section node in MODEL, in document order."
  (let ((titles nil))
    (gmacs-node-walk (gmacs-model-view model)
                     (lambda (node _depth)
                       (when (equal (gmacs-node-type node) "section")
                         (push (plist-get node :title) titles))))
    (nreverse titles)))

(defun gmacs-model-text (model)
  "Return the source text MODEL accounts for."
  (gmacs-node-text (gmacs-model-view model)))

;;;; The extractor registry

(defvar gmacs--extractors (make-hash-table :test 'eq)
  "Registry of extractors, keyed by name symbol.
Values are registration plists
\(:name SYMBOL :probe FN :extract FN :priority INT :category STRING
:label STRING).")

(defvar-local gmacs-buffer-extractor nil
  "Force a specific Gmacs extractor for this buffer, or nil for automatic.
The value is an extractor name symbol.  When it names a registered
extractor, that extractor wins unconditionally and no probe is run at
all, including its own.  When it names an unregistered extractor the
value is ignored and a warning is logged, because the user may have set
it for a package they have since uninstalled.

Priority is a number a human picked, and humans pick wrong numbers;
this and `gmacs-extractor-overrides' are the correction mechanism.")

(cl-defun gmacs-register-extractor (name &key probe extract priority
                                         category label)
  "Register the extractor NAME and return NAME.
PROBE is a function of one argument, the buffer, returning nil to
decline, a float confidence in [0.0, 1.0] to claim, or t for a
confidence of 1.0.  It must not modify the buffer, must not move point,
must not signal and must be fast.

EXTRACT is a function of two arguments, the buffer and the region plist,
returning a `gmacs-extraction' result.

PRIORITY is an integer deciding who gets to run; 0 and below are
reserved for the procedural cascade.  CATEGORY is the view-model
category this extractor normally yields, one of `gmacs-categories', and
is advisory only.  LABEL is the human-readable name shown in the
Advanced-mode override picker.

Re-registering an existing NAME replaces it, so reloading a file during
development does not duplicate entries."
  (unless (and name (symbolp name))
    (gmacs-error "Gmacs: extractor name must be a symbol, got %S" name))
  (unless (or (functionp probe) (and probe (symbolp probe)))
    (gmacs-error "Gmacs: extractor %s needs a :probe function" name))
  (unless (or (functionp extract) (and extract (symbolp extract)))
    (gmacs-error "Gmacs: extractor %s needs an :extract function" name))
  (unless (integerp priority)
    (gmacs-error "Gmacs: extractor %s needs an integer :priority" name))
  (unless (stringp label)
    (gmacs-error "Gmacs: extractor %s needs a string :label" name))
  (gmacs--req-member category "category" gmacs-categories)
  (when (and (<= priority 0) (not (eq name gmacs-procedural-extractor)))
    (gmacs-log 'warn
               "Extractor %s registered at priority %d; 0 and below are reserved for %s"
               name priority gmacs-procedural-extractor))
  (puthash name
           (list :name name
                 :probe probe
                 :extract extract
                 :priority priority
                 :category (substring-no-properties category)
                 :label (substring-no-properties label))
           gmacs--extractors)
  name)

(defun gmacs-unregister-extractor (name)
  "Remove the extractor NAME from the registry.
Return t when it was registered, nil otherwise."
  (when (gethash name gmacs--extractors)
    (remhash name gmacs--extractors)
    t))

(defun gmacs-extractors ()
  "Return the list of registration plists.
Sorted by priority descending, then by name ascending, so that
selection is deterministic and does not depend on load order."
  (sort (hash-table-values gmacs--extractors)
        (lambda (a b)
          (let ((pa (plist-get a :priority))
                (pb (plist-get b :priority)))
            (if (= pa pb)
                (string< (symbol-name (plist-get a :name))
                         (symbol-name (plist-get b :name)))
              (> pa pb))))))

(defun gmacs-extractor-get (name)
  "Return the registration plist for the extractor NAME, or nil."
  (and name (symbolp name) (gethash name gmacs--extractors)))

(cl-defun gmacs-extraction (&key view category confidence actions)
  "Build the result an extractor's :extract function returns.
VIEW is the root document node and is required.  CATEGORY is required.
CONFIDENCE defaults to the value the probe returned, which
`gmacs-extract' substitutes when it is nil.  ACTIONS defaults to the
empty vector, which makes `gmacs-extract' fill in the keymap-harvested
actions."
  (unless (gmacs--plistp view)
    (gmacs-error "Gmacs: an extraction requires a :view node, got %S" view))
  (list :view view
        :category (gmacs--req-string category "category")
        :confidence (and (numberp confidence) (gmacs--confidence confidence 0.0))
        :actions (gmacs--vec actions)))

(defun gmacs--extraction-valid-p (result)
  "Return non-nil when RESULT is a usable extraction result."
  (and (gmacs--plistp result)
       (gmacs--plistp (plist-get result :view))
       (stringp (plist-get result :category))))

;;;; Selection

(defun gmacs--run-probe (registration buffer)
  "Run REGISTRATION's probe against BUFFER and return a confidence or nil.
The probe runs with BUFFER current, inside `save-excursion' and
`save-restriction', so it does not need its own.  A signal, or any
return value other than nil, t or a number in [0.0, 1.0], is treated as
nil and logged."
  (let ((probe (plist-get registration :probe))
        (name (plist-get registration :name)))
    (condition-case err
        (let ((value (with-current-buffer buffer
                       (save-excursion
                         (save-restriction
                           (funcall probe buffer))))))
          (cond
           ((null value) nil)
           ((eq value t) 1.0)
           ((and (numberp value) (<= 0.0 value) (<= value 1.0)) (float value))
           (t (gmacs-log 'warn "Probe %s returned %S; treating it as no claim"
                         name value)
              nil)))
      (error
       (gmacs-log 'warn "Probe %s signalled: %s" name
                  (gmacs--condition-message err))
       nil))))

(defun gmacs--forced-selection (name)
  "Return a selection for the forced extractor NAME, or nil.
An unregistered NAME is ignored with a warning rather than an error."
  (cond
   ((null name) nil)
   ((not (symbolp name))
    (gmacs-log 'warn "Extractor override %S is not a symbol; ignoring" name)
    nil)
   (t (let ((registration (gmacs-extractor-get name)))
        (if registration
            (list :registration registration :confidence 1.0)
          (gmacs-log 'warn "Extractor override names %s, which is not registered; ignoring"
                     name)
          nil)))))

(defun gmacs--override-selection (buffer)
  "Return a selection forced by `gmacs-extractor-overrides' for BUFFER, or nil.
The car of each entry is either a symbol, matched with `derived-mode-p',
or a string, matched as a regexp against the buffer name.  The first
match in list order wins."
  (let ((overrides (gmacs--setting 'gmacs-extractor-overrides nil)))
    (catch 'gmacs--override
      (with-current-buffer buffer
        (dolist (entry overrides)
          (let ((key (car-safe entry))
                (value (cdr-safe entry)))
            (when (condition-case nil
                      (cond
                       ((and key (symbolp key)) (and (derived-mode-p key) t))
                       ((stringp key) (and (string-match-p key (buffer-name buffer)) t))
                       (t nil))
                    (error nil))
              (let ((selection (gmacs--forced-selection value)))
                (when selection
                  (throw 'gmacs--override selection)))))))
      nil)))

(defun gmacs--probe-selection (buffer)
  "Return the selection won by the probe round for BUFFER, or nil.
Every registered probe except the procedural one is run.  Because
`gmacs-extractors' is already sorted by priority descending and then by
name ascending, the first claimant is the winner."
  (let ((winner nil)
        (confidence 0.0))
    (dolist (registration (gmacs-extractors))
      (unless (eq (plist-get registration :name) gmacs-procedural-extractor)
        (let ((claim (gmacs--run-probe registration buffer)))
          (when (and claim (null winner))
            (setq winner registration)
            (setq confidence claim)))))
    (and winner (list :registration winner :confidence confidence))))

(defun gmacs--select (buffer)
  "Return (:registration PLIST :confidence FLOAT) for BUFFER.
REGISTRATION is nil only when nothing at all is registered, which is a
development-time state: in a loaded Gmacs the procedural extractor
always claims."
  (or (with-current-buffer buffer
        (gmacs--forced-selection gmacs-buffer-extractor))
      (gmacs--override-selection buffer)
      (gmacs--probe-selection buffer)
      (let ((procedural (gmacs-extractor-get gmacs-procedural-extractor)))
        (and procedural (list :registration procedural :confidence 0.1)))
      (list :registration nil :confidence 0.0)))

(defun gmacs-select-extractor (buffer)
  "Return the registration plist that will handle BUFFER.
Consulted in this order, the first step that yields a registered
extractor winning outright:

1. the buffer-local `gmacs-buffer-extractor',
2. the `gmacs-extractor-overrides' customize alist,
3. the probe registry, highest priority first,
4. the priority-0 procedural extractor, which always claims.

Never nil once gmacs-procedural.el is loaded, so every buffer resolves
to exactly one extractor and no buffer is ever unsupported; the worst
case is a less good UI."
  (plist-get (gmacs--select buffer) :registration))

;;;; The region

;; Two things API.org section 5.6 does not say, both needed for the rule
;; it does state to be usable from a browser:
;;
;; - A window is only believed when what it reports can be true.  The
;;   daemon's own frame is never redisplayed, so a large buffer shown there
;;   has a `window-start' that never moves and a `window-end' of point-max;
;;   a window that has not been redisplayed since a narrowing reports a
;;   range outside the accessible text altogether.  Believing the first
;;   renders the whole buffer, and the second nothing.
;;
;; - With no window to believe, the region is `gmacs-render-span'
;;   characters holding point.  While point is within the first three
;;   quarters of the first span that is exactly point-min to point-min +
;;   span, as section 5.6 has it.  Past that the region moves with point in
;;   steps of half a span, because a region pinned to the start of the
;;   buffer makes everything after it unreachable: a shell's newest output,
;;   the end of any long file.  The steps keep the region still while point
;;   moves within it, so ordinary motion does not re-extract a different
;;   stretch of text on every command.

(defun gmacs--region-around (point span)
  "Return the (START . END) of SPAN characters of this buffer holding POINT.
START is point-min plus a whole number of half spans, chosen so that
POINT lies between a quarter and three quarters of the way through; it
is point-min whenever POINT is within three quarters of a span of it.
Both ends are clamped to the accessible portion."
  (let* ((span (max 1 (if (integerp span) span 40000)))
         (step (max 1 (/ span 2)))
         (offset (- (max (point-min) (min (point-max) point)) (point-min)))
         (blocks (max 0 (floor (- offset (/ span 4)) step)))
         (start (min (point-max) (+ (point-min) (* blocks step)))))
    (cons start (min (point-max) (+ start span)))))

(defun gmacs--region-window-range (window margin span)
  "Return the (START . END) WINDOW shows widened by MARGIN, or nil.
Nil means WINDOW cannot be believed: it reports more than SPAN visible
characters, or its range is empty or inverted once clamped to the
accessible portion.  The current buffer is the one WINDOW displays."
  (condition-case nil
      (let ((raw-start (window-start window))
            (raw-end (window-end window t)))
        (and (integerp raw-start) (integerp raw-end)
             (<= raw-start raw-end)
             (<= (- raw-end raw-start) span)
             (let ((start (max (point-min) (- raw-start margin)))
                   (end (min (point-max) (+ raw-end margin))))
               (and (or (< start end)
                        (and (= start end) (= (point-min) (point-max))))
                    (cons start end)))))
    (error nil)))

(defun gmacs-region-for-buffer (buffer &optional window)
  "Return the (:start N :end N :bufferEnd N) region of BUFFER to render.
When BUFFER is displayed in WINDOW, or in any window, the region is the
visible text widened by `gmacs-render-margin' characters on each side
and clamped to the accessible portion.  When it is displayed nowhere,
or only in a window whose report cannot be true (see
`gmacs--region-window-range'), the region is `gmacs-render-span'
characters holding point: the first `gmacs-render-span' characters
while point is among them, a later stretch once it is not (see
`gmacs--region-around').  :start is never greater than :end.  :bufferEnd
is always point-max, so the browser can show how much of the buffer it
is looking at.

Only the window plus a margin is ever rendered, because forcing
fontification over a whole buffer costs real time on the single thread
the GUI shares with the editor."
  (let ((buf (or (and (bufferp buffer) buffer)
                 (and (stringp buffer) (get-buffer buffer))
                 (current-buffer))))
    (with-current-buffer buf
      (let* ((margin (let ((value (gmacs--setting 'gmacs-render-margin 4000)))
                       (if (and (integerp value) (>= value 0)) value 4000)))
             (span (let ((value (gmacs--setting 'gmacs-render-span 40000)))
                     (if (and (integerp value) (> value 0)) value 40000)))
             (win (cond
                   ((and window (window-live-p window)
                         (eq (window-buffer window) buf))
                    window)
                   (t (get-buffer-window buf t))))
             (range (or (and win (gmacs--region-window-range win margin span))
                        (gmacs--region-around
                         (if (and win (not (eq win (selected-window))))
                             (or (ignore-errors (window-point win)) (point))
                           (point))
                         span))))
        (list :start (car range)
              :end (cdr range)
              :bufferEnd (point-max))))))

;;;; Extraction

(defconst gmacs--fontify-chunk 4000
  "Characters handed to `font-lock-ensure' between two looks at the clock.")

(defconst gmacs--fontify-backoff-factor 5
  "How many times its own cost a slow fontification waits before retrying.")

(defconst gmacs--fontify-backoff-range '(2.0 . 60.0)
  "The (MIN . MAX) seconds a buffer waits after a slow fontification.")

(defvar-local gmacs--fontify-resume-at nil
  "The `float-time' before which this buffer is not fontified again, or nil.
Set when one uninterruptible step of fontification ran well past
`gmacs-fontify-timeout'.")

(defun gmacs--fontify-budget ()
  "Return `gmacs-fontify-timeout' as a positive number of seconds."
  (let ((value (gmacs--setting 'gmacs-fontify-timeout 1.0)))
    (if (and (numberp value) (> value 0)) (float value) 1.0)))

(defun gmacs--fontify-chunks (start end budget)
  "Fontify START to END a chunk at a time until BUDGET seconds have passed.
Returns the seconds the slowest single chunk took.  Chunks end on line
boundaries.  What is left when the budget runs out stays unfontified
and is picked up by a later extraction, which finds the earlier chunks
already done."
  (let ((began (float-time))
        (slowest 0.0)
        (pos start))
    (while (and (< pos end)
                (< (- (float-time) began) budget))
      (let* ((chunk-start (float-time))
             (next (save-excursion
                     (goto-char (min end (+ pos gmacs--fontify-chunk)))
                     (min end (line-beginning-position 2)))))
        (when (<= next pos) (setq next end))
        (font-lock-ensure pos next)
        (setq slowest (max slowest (- (float-time) chunk-start)))
        (setq pos next)))
    slowest))

(defun gmacs--fontify-region (region)
  "Force fontification over REGION, within `gmacs-fontify-timeout'.
Font-lock is lazy: faces do not exist until text is displayed.  Reading
them therefore requires `font-lock-ensure', which costs real time on the
single thread the GUI shares with the editor, so it is only ever run
over the region and never over the whole buffer.

The time limit is kept with a clock, not only with `with-timeout'.  A
timer fires only while Emacs waits, and fontification never waits, so
`with-timeout' alone cannot stop it.  The region is fontified in chunks
of `gmacs--fontify-chunk' characters and the work stops at the first
chunk boundary past the limit; text not reached stays unfontified, is
still extracted in full, and is fontified by a later extraction.

One chunk cannot be interrupted, and in a large buffer the first one
may have to run `syntax-propertize' over everything before it.  When a
single chunk overruns the limit, the buffer is left alone for
`gmacs--fontify-backoff-factor' times what that chunk cost, within
`gmacs--fontify-backoff-range', so that it is paid for once and not on
every render tick.

Fontification is skipped entirely when `font-lock-mode' is off.  That is
not politeness: with the mode off `font-lock-ensure-function' is
`font-lock-default-fontify-buffer', which ignores its arguments and
fontifies the whole buffer, exactly what the region exists to prevent.
Captured fixtures already carry their faces as text properties, so they
need no fontification at all.  Returns nil."
  (let ((start (plist-get region :start))
        (end (plist-get region :end)))
    (when (and (integerp start) (integerp end) (< start end)
               (bound-and-true-p font-lock-mode)
               (fboundp 'font-lock-ensure)
               (not (and gmacs--fontify-resume-at
                         (< (float-time) gmacs--fontify-resume-at))))
      (setq gmacs--fontify-resume-at nil)
      (condition-case err
          (let* ((budget (gmacs--fontify-budget))
                 (from (max (point-min) (min (point-max) start)))
                 (to (max (point-min) (min (point-max) end)))
                 (slowest (with-timeout (budget 0.0)
                            (gmacs--fontify-chunks from to budget))))
            (when (> slowest budget)
              (let ((wait (max (car gmacs--fontify-backoff-range)
                               (min (cdr gmacs--fontify-backoff-range)
                                    (* gmacs--fontify-backoff-factor slowest)))))
                (setq gmacs--fontify-resume-at (+ (float-time) wait))
                (gmacs-log 'info
                           "Fontifying %s took %.1fs for one step; pausing it for %.0fs"
                           (buffer-name) slowest wait))))
        (error (gmacs-log 'warn "Fontifying %s failed: %s"
                          (buffer-name) (gmacs--condition-message err))))))
  nil)

(defun gmacs--default-actions (buffer)
  "Return the keymap-harvested actions for BUFFER, or the empty vector.
gmacs-actions.el is layered above this file, so it is reached through
`fboundp' and its absence is not an error."
  (if (not (fboundp 'gmacs-actions-for-buffer))
      (vector)
    (let ((result (gmacs-safely "harvesting actions"
                    (gmacs-actions-for-buffer buffer))))
      (if (gmacs-result-ok-p result)
          (gmacs--vec (gmacs-result-value result))
        (vector)))))

(defvar gmacs--extract-failure nil
  "Why the most recent `gmacs-extract' fell back to a generic model, or nil.
A string when extraction failed: the extractor signalled or returned
something invalid, or the buffer died.  Nil after a successful
extraction, and nil when the fallback is the documented behaviour of an
empty extractor registry.  gmacs-protocol.el reads this straight after
each call to tell the browser, with the error code \"extract-failed\",
that what it was sent is a fallback.")

(defun gmacs--fallback-model (buffer region message &optional level)
  "Return a generic model for BUFFER and REGION reporting MESSAGE.
Used whenever extraction cannot produce a usable view.  The category is
\"generic\" and the view holds a single line node carrying the error
text, so the browser always has something well-formed to render.

LEVEL is the `gmacs-log' level to report at and defaults to `error\='.
It exists because one caller is not an error: with no extractor
registered at all, falling back is the documented behaviour of an empty
registry, and logging it at `error\=' would call `display-warning' on
every render tick for as long as the package ships without an extractor
module."
  (let* ((buf (if (buffer-live-p buffer) buffer (current-buffer)))
         (reg (or region (gmacs-region-for-buffer buf)))
         (pos (or (plist-get reg :start) 1))
         (text (if (stringp message) message "Extraction failed"))
         (line-id (gmacs-make-id gmacs-root-id (gmacs-pos-key pos)))
         (view (gmacs-node-document
                :id gmacs-root-id
                :pos pos
                :children (vector
                           (gmacs-node-line
                            :id line-id
                            :pos pos
                            :spans (vector (gmacs-span
                                            :id (gmacs-make-id line-id (format "s%d" pos))
                                            :pos pos
                                            :text text)))))))
    (gmacs-log (or level 'error) "Extraction fell back to generic for %s: %s"
               (buffer-name buf) text)
    (unless (eq level 'debug)
      (setq gmacs--extract-failure text))
    (gmacs-make-model :buffer buf
                      :category "generic"
                      :extractor "none"
                      :confidence 0.0
                      :region reg
                      :view view
                      :actions (gmacs--default-actions buf))))

(defun gmacs--extract-1 (buf region)
  "Extract the live buffer BUF over REGION and return its model.
The body of `gmacs-extract', which see.  May signal: BUF can be killed
while this runs, by an extractor, a font-lock hook or a process
sentinel, and everything after that point then meets a dead buffer."
  (with-current-buffer buf
    (save-excursion
      (save-restriction
        (let* ((gmacs--opaque-ranges nil)
               (reg (or region (gmacs-region-for-buffer buf)))
               (selection (gmacs--select buf))
               (registration (plist-get selection :registration))
               (probe-confidence (plist-get selection :confidence)))
          (if (null registration)
              (gmacs--fallback-model buf reg "No extractor is registered"
                                     'debug)
            (let ((name (plist-get registration :name)))
              (gmacs--fontify-region reg)
              (let ((result (gmacs-safely
                                (format "extracting %s with %s"
                                        (buffer-name buf) name)
                              (funcall (plist-get registration :extract)
                                       buf reg))))
                (cond
                 ((not (gmacs-result-ok-p result))
                  (gmacs--fallback-model
                   buf reg (plist-get (gmacs-result-error result) :message)))
                 ((not (gmacs--extraction-valid-p (gmacs-result-value result)))
                  (gmacs--fallback-model
                   buf reg (format "Extractor %s returned an invalid result" name)))
                 (t
                  (let* ((extraction (gmacs-result-value result))
                         (view (plist-get extraction :view))
                         (category (plist-get extraction :category))
                         (confidence (gmacs--confidence
                                      (or (plist-get extraction :confidence)
                                          probe-confidence)
                                      0.0))
                         (actions (gmacs--vec (plist-get extraction :actions))))
                    (when (zerop (length actions))
                      (setq actions (gmacs--default-actions buf)))
                    (gmacs-dedupe-ids view)
                    (gmacs-make-model :buffer buf
                                      :category category
                                      :extractor (symbol-name name)
                                      :confidence confidence
                                      :region reg
                                      :view view
                                      :actions actions))))))))))))

(defun gmacs-extract (buffer &optional region)
  "Return the complete view model for BUFFER over REGION.
REGION defaults to `gmacs-region-for-buffer'.  The winning extractor is
chosen by `gmacs-select-extractor', fontification is forced over the
region only, the extractor runs inside `gmacs-safely', keymap-harvested
actions are filled in when the extractor supplied none, ids are deduped
and the envelope is assembled.

Never signals.  On any failure it returns a generic model whose view
holds a single line node with the error text, and logs.

This is the only extraction entry point; nothing calls an extractor
directly."
  (let ((buf (or (and (bufferp buffer) buffer)
                 (and (stringp buffer) (get-buffer buffer)))))
    (setq gmacs--extract-failure nil)
    (if (not (buffer-live-p buf))
        (gmacs--fallback-model (current-buffer) nil
                               (format "No live buffer for %S" buffer))
      (condition-case err
          (gmacs--extract-1 buf region)
        (error
         ;; Outside every form that had BUF current, so a dead BUF cannot
         ;; make the fallback itself signal.
         (let ((message (gmacs--condition-message err)))
           (if (buffer-live-p buf)
               (gmacs--fallback-model buf region message)
             (gmacs--fallback-model
              (current-buffer) nil
              (format "The buffer was closed while Gmacs was reading it (%s)"
                      message)))))))))

;;;; Buffer summaries

(defun gmacs--summary-category (registered)
  "Return the category to list the current buffer under.
REGISTERED is the winning extractor's category, or nil.  An extractor
registered as \"generic\" (the procedural cascade) decides the real
category only when it extracts, so for the listing the major mode
stands in: nothing is extracted to find out."
  (cond
   ((and (stringp registered) (not (equal registered "generic"))) registered)
   ((derived-mode-p 'outline-mode 'org-mode 'markdown-mode) "outline")
   ((derived-mode-p 'tabulated-list-mode) "table")
   ((derived-mode-p 'comint-mode) "chat")
   ((derived-mode-p 'diff-mode) "diff")
   ((derived-mode-p 'prog-mode) "code")
   (t "generic")))

(defun gmacs-buffer-summary (buffer)
  "Return a cheap metadata summary of BUFFER for the buffer list.
The shape is (:name S :file S-or-:null :majorMode S :category S
:modified BOOL :readOnly BOOL :size N :current BOOL).

The category comes from the winning probe without extracting anything,
so listing a hundred buffers does not run a hundred extractions."
  (let ((buf (or (and (bufferp buffer) buffer)
                 (and (stringp buffer) (get-buffer buffer)))))
    (if (not (buffer-live-p buf))
        nil
      (let ((showing (if (window-live-p (selected-window))
                         (window-buffer (selected-window))
                       (current-buffer)))
            (registration (ignore-errors (gmacs-select-extractor buf))))
        (with-current-buffer buf
          (list :name (substring-no-properties (buffer-name))
                :file (if (buffer-file-name)
                          (substring-no-properties (buffer-file-name))
                        :null)
                :majorMode (symbol-name major-mode)
                :category (gmacs--summary-category
                           (plist-get registration :category))
                :modified (gmacs--bool (buffer-modified-p))
                :readOnly (gmacs--bool buffer-read-only)
                :size (buffer-size)
                :current (gmacs--bool (eq buf showing))))))))

(provide 'gmacs-core)

;;; gmacs-core.el ends here
