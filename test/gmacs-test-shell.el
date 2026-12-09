;;; gmacs-test-shell.el --- Tests for the Gmacs browser shell and patch order  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; TESTING.org section 7, the feat/shell row: "Asset inventory for I3;
;; patch application order (elisp-side model only)", plus the static
;; check of the API.org section 8 DOM contract.
;;
;; There is no JavaScript runner on this machine (TESTING.org 6), so the
;; three shipped assets are checked statically, against data transcribed
;; from API.org into this file:
;;
;;   index.html  every element id of 8.1 and no other, in the 8.1
;;               skeleton; the 6.4 bootstrap placeholder exactly once, as
;;               the last element of <head>; nothing the 6.2 CSP blocks.
;;   gmacs.css   every 8.7 token on :root with its light value, and dark
;;               overrides with the dark value, twice (8.2); classes only
;;               from 8.3-8.6; ids only from 8.1; data attributes only
;;               from 8.2/8.4; no colour literal outside the token
;;               declarations; prefers-reduced-motion respected (8.7).
;;   gmacs.js    ids only from 8.1 and never minted; buffer text through
;;               text nodes, innerHTML only in the html renderer; a
;;               renderer for every 4.2 node type; sends only 7.2 types,
;;               handles exactly the 7.3 types; 8.8 gestures, whose
;;               literal commands exist in the package; no colour
;;               literal and no motion that ignores reduced motion.
;;
;; The asset inventory (6.2 route table) proves that the files I3 scans
;; are exactly the files the server ships, and ships byte for byte.
;;
;; Patch order (7.4): `gmacs-protocol-apply-ops' must apply every remove,
;; then every insert in ascending index, then every replace.  Each case
;; below is built so that any other order yields a different tree.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(eval-and-compile
  (let ((dir (file-name-directory (macroexp-file-name))))
    (require 'gmacs-test-helper (expand-file-name "gmacs-test-helper" dir))
    (require 'gmacs-test-scan (expand-file-name "gmacs-test-scan" dir))))

;;;; The contract, transcribed from API.org

(defconst gmacs-test-shell--route-files '("gmacs.css" "gmacs.js" "index.html")
  "The files API.org 6.2's route table serves out of assets/, sorted.")

(defconst gmacs-test-shell--skeleton
  '(("gmacs-bootstrap"         "script"   :head)
    ("gmacs-root"              "div"      nil)
    ("gmacs-titlebar"          "header"   "gmacs-root")
    ("gmacs-brand"             "div"      "gmacs-titlebar")
    ("gmacs-daemon-switcher"   "div"      "gmacs-titlebar")
    ("gmacs-connection-status" "div"      "gmacs-titlebar")
    ("gmacs-mode-toggle"       "button"   "gmacs-titlebar")
    ("gmacs-theme-toggle"      "button"   "gmacs-titlebar")
    ("gmacs-settings-button"   "button"   "gmacs-titlebar")
    ("gmacs-sidebar"           "aside"    "gmacs-root")
    ("gmacs-sidebar-filter"    "input"    "gmacs-sidebar" "search")
    ("gmacs-sidebar-groups"    "nav"      "gmacs-sidebar")
    ("gmacs-main"              "main"     "gmacs-root")
    ("gmacs-tabbar"            "div"      "gmacs-main")
    ("gmacs-actionbar"         "div"      "gmacs-main")
    ("gmacs-view"              "div"      "gmacs-main")
    ("gmacs-view-overlay"      "div"      "gmacs-main")
    ("gmacs-inspector"         "aside"    "gmacs-root")
    ("gmacs-inspector-meta"    "div"      "gmacs-inspector")
    ("gmacs-inspector-json"    "pre"      "gmacs-inspector")
    ("gmacs-extractor-picker"  "div"      "gmacs-inspector")
    ("gmacs-statusbar"         "footer"   "gmacs-root")
    ("gmacs-status-buffer"     "span"     "gmacs-statusbar")
    ("gmacs-status-position"   "span"     "gmacs-statusbar")
    ("gmacs-status-modified"   "span"     "gmacs-statusbar")
    ("gmacs-status-confidence" "span"     "gmacs-statusbar")
    ("gmacs-save-button"       "button"   "gmacs-statusbar")
    ("gmacs-palette"           "dialog"   nil)
    ("gmacs-palette-input"     "input"    "gmacs-palette" "text")
    ("gmacs-palette-results"   "ul"       "gmacs-palette")
    ("gmacs-settings-panel"    "dialog"   nil)
    ("gmacs-settings-form"     "form"     "gmacs-settings-panel")
    ("gmacs-settings-close"    "button"   "gmacs-settings-panel")
    ("gmacs-confirm"           "dialog"   nil)
    ("gmacs-confirm-message"   "p"        "gmacs-confirm")
    ("gmacs-confirm-cancel"    "button"   "gmacs-confirm")
    ("gmacs-confirm-accept"    "button"   "gmacs-confirm")
    ("gmacs-eval"              "dialog"   nil)
    ("gmacs-eval-input"        "textarea" "gmacs-eval")
    ("gmacs-eval-output"       "pre"      "gmacs-eval")
    ("gmacs-eval-run"          "button"   "gmacs-eval")
    ("gmacs-export-panel"      "dialog"   nil)
    ("gmacs-export-formats"    "ul"       "gmacs-export-panel")
    ("gmacs-export-result"     "p"        "gmacs-export-panel")
    ("gmacs-export-reveal"     "button"   "gmacs-export-panel")
    ("gmacs-layout-picker"     "dialog"   nil)
    ("gmacs-layout-list"       "ul"       "gmacs-layout-picker")
    ("gmacs-layout-name"       "input"    "gmacs-layout-picker" "text")
    ("gmacs-layout-save"       "button"   "gmacs-layout-picker")
    ("gmacs-toast-host"        "div"      nil))
  "API.org 8.1 as data: (ID TAG PARENT [INPUT-TYPE]) for every element id.
PARENT is the nearest ancestor that carries an id, nil when there is none
\(the element sits directly in <body>), or :head for the bootstrap.  The
ids in this list are the complete id list of 8.1.")

(defconst gmacs-test-shell--ids (mapcar #'car gmacs-test-shell--skeleton)
  "The complete element id list of API.org 8.1.")

(defconst gmacs-test-shell--layout-regions
  '("gmacs-root" "gmacs-titlebar" "gmacs-sidebar" "gmacs-main"
    "gmacs-inspector" "gmacs-statusbar")
  "The ids API.org 8.1's skeleton marks \"layout region\".
8.1 says the CSS styles by class \"except for the seven layout regions
marked below\"; exactly these six carry the marker.")

(defconst gmacs-test-shell--class-spec
  '(;; 8.4 node types
    ("gmacs-doc" nil ("org"))
    ("gmacs-section" ("header" "toggle" "title" "body" "keyword" "tags" "tag")
     ("level-1" "level-2" "level-3" "level-4" "level-5" "level-6" "collapsed")
     (("keyword" "done")))
    ("gmacs-paragraph")
    ("gmacs-line" nil ("marker" "decorated" "meta" "table-next"))
    ;; 8.4 presentation passes
    ("gmacs-deco")
    ("gmacs-caret")
    ("gmacs-org" ("title"))
    ("gmacs-orgtable" ("row" "cell") nil (("row" "head") ("cell" "number")))
    ("gmacs-outline" ("tabs" "tab") ("hidden") (("tab" "active")))
    ("gmacs-code" ("gutter" "lineno" "content" "row"))
    ("gmacs-table" ("toolbar" "chart-toggle" "scroll" "grid" "head"
                    "header-cell" "sort-indicator" "body" "row" "cell")
     nil
     (("header-cell" "text" "number" "date" "sorted-asc" "sorted-desc")
      ("row" "odd")))
    ("gmacs-chat" ("turn" "turn-header" "avatar" "author" "time" "body"
                   "composer")
     nil
     (("turn" "user" "assistant" "system" "tool")))
    ("gmacs-diff" ("file" "file-header" "file-path" "file-status" "hunk"
                   "hunk-header" "row" "lineno" "marker" "text")
     nil
     (("file" "added" "removed" "modified" "renamed")
      ("row" "added" "removed" "context")))
    ("gmacs-chart" ("svg" "plot" "axis" "gridline" "tick" "tick-label"
                    "series" "bar" "line" "point" "legend" "legend-item"
                    "legend-swatch" "caption" "empty")
     ("bar" "line")
     (("series" "1" "2" "3" "4" "5" "6" "7" "8")))
    ("gmacs-button" ("label" "binding" "icon")
     ("primary" "destructive" "disabled"))
    ("gmacs-html")
    ("gmacs-span" nil ("link" "pretty"))
    ;; 8.5 chrome components
    ("gmacs-sidebar" ("group" "group-header" "group-count" "item" "item-name"
                      "item-badge" "item-indicator")
     nil
     (("item" "active" "modified") ("group" "collapsed")))
    ("gmacs-tab" ("label" "close" "modified") ("active" "modified"))
    ("gmacs-actionbar" ("group" "overflow" "palette-button"))
    ("gmacs-palette" ("input" "result" "result-label" "result-command"
                      "result-binding" "result-doc" "empty")
     nil
     (("result" "selected") ("result-command" "advanced")))
    ("gmacs-settings" ("group" "group-title" "row" "label" "control" "doc")
     nil
     (("row" "advanced")))
    ("gmacs-toast" ("message" "detail" "dismiss")
     ("error" "warning" "info" "success"))
    ("gmacs-daemon" ("item" "name" "port" "dot") nil (("item" "self" "dead")))
    ("gmacs-status" ("item" "dot") nil
     (("dot" "open" "connecting" "busy" "closed")))
    ("gmacs-dialog" ("header" "title" "body" "footer" "close"))
    ("gmacs-inspector" ("meta-row" "meta-key" "meta-value" "json"))
    ("gmacs-empty" ("icon" "title" "hint"))
    ("gmacs-spinner" nil ("small" "inline")))
  "API.org 8.4 and 8.5 as (BLOCK ELEMENTS MODIFIERS ELEMENT-MODIFIERS).
ELEMENT-MODIFIERS is a list of (ELEMENT MODIFIER...).")

(defconst gmacs-test-shell--flag-classes
  '("gmacs-advanced" "gmacs-is-missing" "gmacs-is-stale" "gmacs-is-busy")
  "The state classes at the end of API.org 8.4's modifier table.")

(defconst gmacs-test-shell--face-classes
  (append
   (mapcar (lambda (name) (concat "gmacs-face--" name))
           '("keyword" "string" "comment" "doc" "function" "variable" "type"
             "constant" "builtin" "preprocessor" "negation" "number"
             "punctuation" "property" "warning" "error" "success" "bold"
             "italic" "underline" "link" "highlight" "muted" "added"
             "removed" "diff-header" "branch" "hash"))
   (mapcar (lambda (n) (format "gmacs-face--heading-%d" n))
           (number-sequence 1 8)))
  "Every class of API.org 8.6's complete face map.")

(defconst gmacs-test-shell--class-patterns
  '("\\`gmacs-code--lang-[a-z0-9-]+\\'")
  "Open-ended class families of API.org 8.4 (=--lang-<language>=).")

(defun gmacs-test-shell--allowed-classes ()
  "Return every class name API.org 8.4-8.6 defines, as a list of strings."
  (let ((out nil))
    (dolist (spec gmacs-test-shell--class-spec)
      (pcase-let ((`(,block ,elements ,modifiers ,element-modifiers) spec))
        (push block out)
        (dolist (element elements)
          (push (format "%s__%s" block element) out))
        (dolist (modifier modifiers)
          (push (format "%s--%s" block modifier) out))
        (dolist (entry element-modifiers)
          (dolist (modifier (cdr entry))
            (push (format "%s__%s--%s" block (car entry) modifier) out)))))
    (append (nreverse out) gmacs-test-shell--flag-classes
            gmacs-test-shell--face-classes)))

(defun gmacs-test-shell--class-p (name)
  "Return non-nil when NAME is a class API.org 8.3-8.6 allows."
  (or (member name (gmacs-test-shell--allowed-classes))
      (seq-some (lambda (re) (string-match-p re name))
                gmacs-test-shell--class-patterns)))

(defun gmacs-test-shell--class-prefix-p (prefix)
  "Return non-nil when PREFIX, ending in \"-\", begins an allowed modifier.
JS builds modifiers by concatenation, as in \"gmacs-chat__turn--\" + role.
Only a modifier prefix qualifies: it must already contain the \"--\" of
API.org 8.3, so a bare \"gmacs-\" or \"gmacs-status-\" + name, which can
build an invented id or class, is not accepted."
  (and (string-suffix-p "-" prefix)
       (string-search "--" prefix)
       (seq-some (lambda (name) (string-prefix-p prefix name))
                 (cons "gmacs-code--lang-x" (gmacs-test-shell--allowed-classes)))))

(defconst gmacs-test-shell--root-attributes
  '(("data-gmacs-theme" "light" "dark" "auto")
    ("data-gmacs-mode" "beginner" "advanced")
    ("data-gmacs-state" "connecting" "open" "busy" "closed")
    ("data-gmacs-category" "none" "chat" "outline" "code" "table" "diff"
     "chart" "generic"))
  "API.org 8.2: the four root state attributes and their values.")

(defconst gmacs-test-shell--node-attributes
  '("data-gmacs-id" "data-gmacs-pos" "data-gmacs-label")
  "API.org 8.4: the attributes every rendered node carries, and the label
a presentation pass puts on a span it redraws.")

(defconst gmacs-test-shell--elisp-names
  '(;; 10.7 settings
    "gmacs-custom-file" "gmacs-advanced-mode" "gmacs-theme"
    "gmacs-export-directory" "gmacs-extractor-overrides" "gmacs-render-margin"
    "gmacs-render-span" "gmacs-render-idle" "gmacs-patch-max-ops"
    "gmacs-imenu-timeout" "gmacs-fontify-timeout" "gmacs-hello-timeout"
    "gmacs-http-max-header-bytes" "gmacs-id-max-length"
    "gmacs-palette-max-results" "gmacs-hidden-buffer-regexps"
    "gmacs-actions-exclude-regexps" "gmacs-confirm-destructive" "gmacs-debug"
    ;; 10.1 commands, and the 8.8 link command
    "gmacs-start" "gmacs-stop" "gmacs-restart" "gmacs-open" "gmacs-open-here"
    "gmacs-version" "gmacs-follow-link"
    ;; 5.4 extractor names, which the 7.2 set-extractor message carries
    "gmacs-extractor-procedural" "gmacs-extractor-diff" "gmacs-extractor-code"
    "gmacs-extractor-comint-chat" "gmacs-extractor-magit-status"
    "gmacs-extractor-eat" "gmacs-extractor-agent-shell")
  "Elisp names API.org lets the browser mention: settings, commands, extractors.")

(defconst gmacs-test-shell--node-types
  '("document" "section" "paragraph" "line" "code" "table" "chat" "diff"
    "chart" "button" "html" "span")
  "API.org 4.2's complete node type table.")

(defconst gmacs-test-shell--client-types
  '("hello" "attach" "detach" "list-buffers" "invoke" "key" "set-setting"
    "save-layout" "export"
    "list-layouts" "load-layout" "delete-layout" "list-sessions"
    "set-extractor" "eval" "ping")
  "API.org 7.2: the nine client types plus the reserved additional types.")

(defconst gmacs-test-shell--gesture-types
  '("hello" "attach" "detach" "invoke" "key" "set-setting" "eval" "export"
    "save-layout" "load-layout")
  "Message types the browser must be able to send: 6.3/6.4's hello and
every message of API.org 8.8's gesture table.")

(defconst gmacs-test-shell--server-types
  '("model" "patch" "buffers" "settings" "error" "ready" "layouts" "sessions"
    "exported" "eval-result" "pong")
  "API.org 7.3: every server-to-client message type.")

(defconst gmacs-test-shell--tokens
  '(("--gmacs-color-bg" "#fbfbfd" "#16171a")
    ("--gmacs-color-bg-raised" "#ffffff" "#1e2024")
    ("--gmacs-color-bg-sunken" "#f2f3f6" "#101113")
    ("--gmacs-color-bg-overlay" "rgba(16,17,19,.40)" "rgba(0,0,0,.60)")
    ("--gmacs-color-surface" "#ffffff" "#1e2024")
    ("--gmacs-color-surface-hover" "#f4f5f8" "#26282d")
    ("--gmacs-color-surface-active" "#e9ebf0" "#2e3137")
    ("--gmacs-color-border" "#e3e5ea" "#2c2f35")
    ("--gmacs-color-border-strong" "#c8ccd4" "#3d414a")
    ("--gmacs-color-text" "#17191d" "#e8eaee")
    ("--gmacs-color-text-muted" "#5b616b" "#a0a6b0")
    ("--gmacs-color-text-faint" "#8b919b" "#70767f")
    ("--gmacs-color-text-inverse" "#ffffff" "#16171a")
    ("--gmacs-color-accent" "#3b6ef6" "#6f95ff")
    ("--gmacs-color-accent-hover" "#2f5ae0" "#89a9ff")
    ("--gmacs-color-accent-subtle" "#e8efff" "#1d2740")
    ("--gmacs-color-accent-text" "#ffffff" "#10131b")
    ("--gmacs-color-danger" "#d7263d" "#ff6b7d")
    ("--gmacs-color-danger-hover" "#b71e32" "#ff8a98")
    ("--gmacs-color-danger-subtle" "#ffeaed" "#3a1a1f")
    ("--gmacs-color-danger-text" "#ffffff" "#1a0e10")
    ("--gmacs-color-success" "#1a7f4b" "#4cc98a")
    ("--gmacs-color-warning" "#a8690a" "#e0a53c")
    ("--gmacs-color-info" "#2a6f97" "#6cb6e3")
    ("--gmacs-color-focus-ring" "#3b6ef6" "#8fb0ff")
    ("--gmacs-color-selection" "#cfe0ff" "#2b3c66")
    ("--gmacs-color-diff-added-bg" "#e6f6ea" "#14301f")
    ("--gmacs-color-diff-added-text" "#145c32" "#8fe0b0")
    ("--gmacs-color-diff-removed-bg" "#fdeaec" "#361518")
    ("--gmacs-color-diff-removed-text" "#8e1b2b" "#ff9aa6")
    ("--gmacs-color-diff-context-text" "#5b616b" "#9aa0aa")
    ("--gmacs-color-diff-hunk-bg" "#eef1f7" "#1b1f27")
    ("--gmacs-color-diff-gutter" "#8b919b" "#6b7179")
    ("--gmacs-color-chat-user-bg" "#e8efff" "#1d2740")
    ("--gmacs-color-chat-assistant-bg" "#ffffff" "#1e2024")
    ("--gmacs-color-chat-system-bg" "#f2f3f6" "#191b1f")
    ("--gmacs-color-chat-tool-bg" "#fff7e6" "#2b2415")
    ("--gmacs-color-chat-user-accent" "#3b6ef6" "#6f95ff")
    ("--gmacs-color-chat-assistant-accent" "#1a7f4b" "#4cc98a")
    ("--gmacs-color-chat-system-accent" "#8b919b" "#70767f")
    ("--gmacs-color-chat-tool-accent" "#a8690a" "#e0a53c")
    ("--gmacs-color-syntax-keyword" "#7c3aed" "#c4a4ff")
    ("--gmacs-color-syntax-string" "#1a7f4b" "#8fe0b0")
    ("--gmacs-color-syntax-comment" "#7a818c" "#808792")
    ("--gmacs-color-syntax-doc" "#5f6c7b" "#9fb0c2")
    ("--gmacs-color-syntax-function" "#1d4ed8" "#8ab0ff")
    ("--gmacs-color-syntax-variable" "#9a3412" "#f0b48a")
    ("--gmacs-color-syntax-type" "#0e7490" "#7fd4e8")
    ("--gmacs-color-syntax-constant" "#b45309" "#f0c06a")
    ("--gmacs-color-syntax-builtin" "#6d28d9" "#b79aff")
    ("--gmacs-color-syntax-preprocessor" "#9d174d" "#f093b8")
    ("--gmacs-color-syntax-negation" "#d7263d" "#ff6b7d")
    ("--gmacs-color-syntax-number" "#b45309" "#f0c06a")
    ("--gmacs-color-syntax-punctuation" "#5b616b" "#9aa0aa")
    ("--gmacs-color-syntax-property" "#0369a1" "#7ec3f0")
    ("--gmacs-color-syntax-heading" "#17191d" "#e8eaee")
    ("--gmacs-color-syntax-branch" "#1a7f4b" "#4cc98a")
    ("--gmacs-color-syntax-hash" "#8b919b" "#9aa0aa")
    ("--gmacs-color-series-1" "#3b6ef6" "#6f95ff")
    ("--gmacs-color-series-2" "#1a7f4b" "#4cc98a")
    ("--gmacs-color-series-3" "#a8690a" "#e0a53c")
    ("--gmacs-color-series-4" "#7c3aed" "#c4a4ff")
    ("--gmacs-color-series-5" "#0e7490" "#7fd4e8")
    ("--gmacs-color-series-6" "#d7263d" "#ff6b7d")
    ("--gmacs-color-series-7" "#9d174d" "#f093b8")
    ("--gmacs-color-series-8" "#4d5560" "#a0a6b0")
    ("--gmacs-color-chart-grid" "#e3e5ea" "#2c2f35")
    ("--gmacs-color-chart-axis" "#8b919b" "#70767f")
    ("--gmacs-space-0" "0" nil)
    ("--gmacs-space-1" "2px" nil)
    ("--gmacs-space-2" "4px" nil)
    ("--gmacs-space-3" "8px" nil)
    ("--gmacs-space-4" "12px" nil)
    ("--gmacs-space-5" "16px" nil)
    ("--gmacs-space-6" "24px" nil)
    ("--gmacs-space-7" "32px" nil)
    ("--gmacs-space-8" "48px" nil)
    ("--gmacs-radius-sm" "4px" nil)
    ("--gmacs-radius-md" "8px" nil)
    ("--gmacs-radius-lg" "12px" nil)
    ("--gmacs-radius-xl" "18px" nil)
    ("--gmacs-radius-pill" "999px" nil)
    ("--gmacs-font-ui" "system-ui, -apple-system, \"Segoe UI\", sans-serif" nil)
    ("--gmacs-font-mono" "ui-monospace, SFMono-Regular, Menlo, Consolas, monospace" nil)
    ("--gmacs-text-xs" "11px" nil)
    ("--gmacs-text-sm" "12px" nil)
    ("--gmacs-text-md" "14px" nil)
    ("--gmacs-text-lg" "16px" nil)
    ("--gmacs-text-xl" "20px" nil)
    ("--gmacs-text-2xl" "26px" nil)
    ("--gmacs-leading-tight" "1.25" nil)
    ("--gmacs-leading-normal" "1.5" nil)
    ("--gmacs-leading-relaxed" "1.7" nil)
    ("--gmacs-weight-normal" "400" nil)
    ("--gmacs-weight-medium" "500" nil)
    ("--gmacs-weight-semibold" "600" nil)
    ("--gmacs-weight-bold" "700" nil)
    ("--gmacs-shadow-sm" "0 1px 2px rgba(16,17,19,.06)" "0 1px 2px rgba(0,0,0,.40)")
    ("--gmacs-shadow-md" "0 2px 8px rgba(16,17,19,.10)" "0 2px 8px rgba(0,0,0,.50)")
    ("--gmacs-shadow-lg" "0 12px 32px rgba(16,17,19,.18)" "0 12px 32px rgba(0,0,0,.60)")
    ("--gmacs-duration-fast" "90ms" nil)
    ("--gmacs-duration-base" "160ms" nil)
    ("--gmacs-duration-slow" "280ms" nil)
    ("--gmacs-ease-standard" "cubic-bezier(.2,0,0,1)" nil)
    ("--gmacs-ease-emphasized" "cubic-bezier(.2,0,0,1.2)" nil)
    ("--gmacs-sidebar-width" "264px" nil)
    ("--gmacs-inspector-width" "360px" nil)
    ("--gmacs-titlebar-height" "48px" nil)
    ("--gmacs-tabbar-height" "36px" nil)
    ("--gmacs-actionbar-height" "44px" nil)
    ("--gmacs-statusbar-height" "28px" nil)
    ("--gmacs-content-max-width" "920px" nil)
    ("--gmacs-density" "1" nil)
    ("--gmacs-focus-ring-width" "2px" nil))
  "API.org 8.7: (TOKEN LIGHT-DEFAULT DARK-OR-NIL) for every design token.
DARK is the value the two dark overrides must declare; nil for a token
that has no dark value.")

(defconst gmacs-test-shell--named-colours
  (split-string "aliceblue antiquewhite aqua aquamarine azure beige bisque
black blanchedalmond blue blueviolet brown burlywood cadetblue chartreuse
chocolate coral cornflowerblue cornsilk crimson cyan darkblue darkcyan
darkgoldenrod darkgray darkgreen darkgrey darkkhaki darkmagenta
darkolivegreen darkorange darkorchid darkred darksalmon darkseagreen
darkslateblue darkslategray darkslategrey darkturquoise darkviolet deeppink
deepskyblue dimgray dimgrey dodgerblue firebrick floralwhite forestgreen
fuchsia gainsboro ghostwhite gold goldenrod gray green greenyellow grey
honeydew hotpink indianred indigo ivory khaki lavender lavenderblush
lawngreen lemonchiffon lightblue lightcoral lightcyan lightgoldenrodyellow
lightgray lightgreen lightgrey lightpink lightsalmon lightseagreen
lightskyblue lightslategray lightslategrey lightsteelblue lightyellow lime
limegreen linen magenta maroon mediumaquamarine mediumblue mediumorchid
mediumpurple mediumseagreen mediumslateblue mediumspringgreen
mediumturquoise mediumvioletred midnightblue mintcream mistyrose moccasin
navajowhite navy oldlace olive olivedrab orange orangered orchid
palegoldenrod palegreen paleturquoise palevioletred papayawhip peachpuff
peru pink plum powderblue purple rebeccapurple red rosybrown royalblue
saddlebrown salmon sandybrown seagreen seashell sienna silver skyblue
slateblue slategray slategrey snow springgreen steelblue tan teal thistle
tomato turquoise violet wheat white whitesmoke yellow yellowgreen")
  "The CSS named colours, every one of which is a hardcoded colour.")

;;;; Reading the shipped assets

(defun gmacs-test-shell--asset-dir ()
  "Return the package's assets/ directory, with a trailing slash."
  (file-name-as-directory (gmacs-test-package-file "assets")))

(defun gmacs-test-shell--asset-file (name)
  "Return the absolute name of shipped asset NAME, failing loudly if absent."
  (let ((file (expand-file-name name (gmacs-test-shell--asset-dir))))
    (unless (file-readable-p file)
      (error "Gmacs API missing: assets/%s (API.org 6.2, 8) under %s"
             name (abbreviate-file-name (gmacs-test-shell--asset-dir))))
    file))

(defun gmacs-test-shell--asset-text (name)
  "Return shipped asset NAME's text, decoded as UTF-8."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents (gmacs-test-shell--asset-file name)))
    (buffer-string)))

(defun gmacs-test-shell--asset-bytes (name)
  "Return shipped asset NAME's raw bytes as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (gmacs-test-shell--asset-file name))
    (buffer-string)))

(defun gmacs-test-shell--count (needle haystack)
  "Return how many times the literal NEEDLE occurs in HAYSTACK."
  (let ((count 0) (start 0))
    (while (setq start (string-search needle haystack start))
      (setq count (1+ count)
            start (+ start (length needle))))
    count))

(defun gmacs-test-shell--line-of (string pos)
  "Return \"LINE: TEXT\" for POS in STRING, for failure messages.
The match data is preserved: callers report a match and then go on
scanning from its end, which `string-trim' would otherwise clobber."
  (save-match-data
    (let* ((bol (let ((p (cl-position ?\n string :end pos :from-end t)))
                  (if p (1+ p) 0)))
           (eol (or (string-search "\n" string pos) (length string)))
           (text (string-trim (substring string bol eol))))
      (format "%d: %s" (1+ (cl-count ?\n string :end pos))
              (if (> (length text) 100) (concat (substring text 0 97) "...")
                text)))))

(defun gmacs-test-shell--duplicates (list)
  "Return the members of LIST that occur more than once, each once."
  (let ((seen nil) (dups nil))
    (dolist (x list)
      (if (member x seen) (cl-pushnew x dups :test #'equal) (push x seen)))
    (nreverse dups)))

;;;; A small HTML reader

(defconst gmacs-test-shell--void-elements
  '("area" "base" "br" "col" "embed" "hr" "img" "input" "link" "meta"
    "source" "track" "wbr")
  "HTML elements that never have a closing tag.")

(defun gmacs-test-shell--html-attributes (text)
  "Parse the attribute TEXT of a start tag into an alist (NAME . VALUE)."
  (let ((pos 0) (out nil))
    (while (string-match
            (concat "\\([^][:space:]/>=\"']+\\)"
                    "\\(?:[[:space:]]*=[[:space:]]*"
                    "\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'"
                    "\\|\\([^][:space:]\"'>]+\\)\\)\\)?")
            text pos)
      (push (cons (downcase (match-string 1 text))
                  (or (match-string 2 text) (match-string 3 text)
                      (match-string 4 text) ""))
            out)
      (setq pos (match-end 0)))
    (nreverse out)))

(defun gmacs-test-shell--parse-html (src)
  "Return the elements of the HTML SRC, in document order.
Each element is a plist (:tag NAME :attrs ALIST :parent ELEMENT :text RAW
:pos START), :text being set only for <script> and <style>.  Comments
are blanked first, so a tag inside a comment is not an element."
  (let ((html (gmacs-test-strip-comments src 'html))
        (i 0) (stack nil) (elements nil) (case-fold-search t))
    (while (string-match
            (concat "<\\(/?\\)\\([a-zA-Z][a-zA-Z0-9-]*\\)"
                    "\\(\\(?:[^>\"']\\|\"[^\"]*\"\\|'[^']*'\\)*\\)>")
            html i)
      (let ((closing (equal (match-string 1 html) "/"))
            (tag (downcase (match-string 2 html)))
            (attrs (match-string 3 html))
            (start (match-beginning 0))
            (end (match-end 0)))
        (setq i end)
        (if closing
            (when (seq-find (lambda (e) (equal (plist-get e :tag) tag)) stack)
              (while (and stack
                          (not (equal (plist-get (pop stack) :tag) tag)))))
          (let ((element (list :tag tag
                               :attrs (gmacs-test-shell--html-attributes attrs)
                               :parent (car stack) :text nil :pos start)))
            (push element elements)
            (cond
             ((member tag '("script" "style"))
              (let ((close (and (string-match (concat "</" tag "\\b") html end)
                                (match-beginning 0))))
                (plist-put element :text
                           (substring src end (or close (length html))))
                (setq i (or close (length html)))))
             ((or (member tag gmacs-test-shell--void-elements)
                  (string-suffix-p "/" (string-trim-right attrs))))
             (t (push element stack)))))))
    (nreverse elements)))

(defun gmacs-test-shell--attr (element name)
  "Return attribute NAME of ELEMENT, or nil."
  (cdr (assoc name (plist-get element :attrs))))

(defun gmacs-test-shell--id-parent (element)
  "Return the id of ELEMENT's nearest ancestor that has an id, or nil."
  (let ((parent (plist-get element :parent)) (found nil))
    (while (and parent (not found))
      (setq found (gmacs-test-shell--attr parent "id")
            parent (plist-get parent :parent)))
    found))

(defun gmacs-test-shell--html ()
  "Return the parsed elements of the shipped index.html."
  (gmacs-test-shell--parse-html (gmacs-test-shell--asset-text "index.html")))

(defun gmacs-test-shell--element-by-id (elements id)
  "Return the element of ELEMENTS whose id is ID."
  (seq-find (lambda (e) (equal (gmacs-test-shell--attr e "id") id)) elements))

;;;; A small CSS reader

(defun gmacs-test-shell--css-skip-string (src i)
  "Return the index just past the CSS string opening at I in SRC."
  (let ((quote (aref src i)) (n (length src)) (j (1+ i)) (done nil))
    (while (and (< j n) (not done))
      (let ((c (aref src j)))
        (cond ((eq c ?\\) (setq j (+ j 2)))
              ((eq c quote) (setq j (1+ j) done t))
              (t (setq j (1+ j))))))
    (min j n)))

(defun gmacs-test-shell--css-scan-to (src i chars)
  "Return the first index from I in SRC holding one of CHARS at depth 0.
Strings, parentheses and brackets are skipped.  Returns (length SRC) when
there is none."
  (let ((n (length src)) (depth 0) (found nil))
    (while (and (< i n) (not found))
      (let ((c (aref src i)))
        (cond ((memq c '(?\" ?\')) (setq i (gmacs-test-shell--css-skip-string src i)))
              ((memq c '(?\( ?\[)) (setq depth (1+ depth) i (1+ i)))
              ((memq c '(?\) ?\])) (setq depth (max 0 (1- depth)) i (1+ i)))
              ((and (= depth 0) (memq c chars)) (setq found i))
              (t (setq i (1+ i))))))
    (or found n)))

(defun gmacs-test-shell--css-split (text char)
  "Split TEXT on CHAR at depth 0, outside strings; trim and drop empties."
  (let ((parts nil) (start 0) (n (length text)))
    (while (< start n)
      (let ((j (gmacs-test-shell--css-scan-to text start (list char))))
        (push (string-trim (substring text start j)) parts)
        (setq start (1+ j))))
    (seq-remove #'string-empty-p (nreverse parts))))

(defun gmacs-test-shell--css-declarations (block)
  "Return the declarations of the CSS declaration BLOCK as (PROP . VALUE)."
  (delq nil
        (mapcar (lambda (decl)
                  (let ((colon (gmacs-test-shell--css-scan-to decl 0 '(?:))))
                    (and (< colon (length decl))
                         (cons (downcase (string-trim (substring decl 0 colon)))
                               (string-trim (substring decl (1+ colon)))))))
                (gmacs-test-shell--css-split block ?\;))))

(defun gmacs-test-shell--css-parse-1 (src start context)
  "Parse CSS SRC from START under CONTEXT; return (RULES . END).
CONTEXT is the list of enclosing at-rule preludes, outermost first."
  (let ((i start) (n (length src)) (rules nil) (done nil))
    (while (and (< i n) (not done))
      (let ((j (gmacs-test-shell--css-scan-to src i '(?\{ ?\; ?\}))))
        (cond
         ((>= j n) (setq i n))
         ((eq (aref src j) ?\}) (setq i (1+ j) done t))
         ((eq (aref src j) ?\;)
          (push (list :prelude (string-trim (substring src i j))
                      :context context :decls nil)
                rules)
          (setq i (1+ j)))
         (t
          (let ((prelude (string-trim (substring src i j))))
            (if (string-match-p
                 "\\`@\\(?:-[a-z]+-\\)?\\(?:media\\|supports\\|layer\\|container\\|document\\|keyframes\\)\\b"
                 prelude)
                (let ((inner (gmacs-test-shell--css-parse-1
                              src (1+ j) (append context (list prelude)))))
                  (setq rules (append (reverse (car inner)) rules)
                        i (cdr inner)))
              (let ((close (gmacs-test-shell--css-scan-to src (1+ j) '(?\{ ?\}))))
                (when (and (< close n) (eq (aref src close) ?\{))
                  (error "Nested CSS blocks are not understood by this test, at %s"
                         (gmacs-test-shell--line-of src close)))
                (push (list :prelude prelude :context context
                            :decls (gmacs-test-shell--css-declarations
                                    (substring src (1+ j) (min close n)))
                            :pos i)
                      rules)
                (setq i (1+ close)))))))))
    (cons (nreverse rules) i)))

(defun gmacs-test-shell--css-rules ()
  "Return every rule of the shipped gmacs.css, comments removed.
Each rule is (:prelude SELECTOR-TEXT :context AT-RULES :decls ALIST)."
  (car (gmacs-test-shell--css-parse-1
        (gmacs-test-strip-comments (gmacs-test-shell--asset-text "gmacs.css") 'css)
        0 nil)))

(defun gmacs-test-shell--keyframes-p (rule)
  "Return non-nil when RULE sits inside an @keyframes block."
  (seq-some (lambda (c) (string-match-p "\\`@\\(?:-[a-z]+-\\)?keyframes" c))
            (plist-get rule :context)))

(defun gmacs-test-shell--selector-rule-p (rule)
  "Return non-nil when RULE is a style rule: a selector and a block."
  (let ((prelude (plist-get rule :prelude)))
    (and (not (string-prefix-p "@" prelude))
         (not (gmacs-test-shell--keyframes-p rule)))))

(defun gmacs-test-shell--norm-selector (selector)
  "Return SELECTOR with whitespace collapsed and quotes made double."
  (replace-regexp-in-string
   "'" "\""
   (replace-regexp-in-string "[[:space:]]+" " " (string-trim selector))))

(defun gmacs-test-shell--selectors (rule)
  "Return the normalised selectors of RULE's selector list."
  (mapcar #'gmacs-test-shell--norm-selector
          (gmacs-test-shell--css-split (plist-get rule :prelude) ?,)))

(defun gmacs-test-shell--selector-skeleton (selector)
  "Return SELECTOR with strings and attribute selectors blanked."
  (replace-regexp-in-string
   "\\[[^]]*\\]" " "
   (replace-regexp-in-string "\"[^\"]*\"\\|'[^']*'" " " selector)))

(defun gmacs-test-shell--selector-names (selector char)
  "Return the class (CHAR ?.) or id (CHAR ?#) names used in SELECTOR."
  (let ((text (gmacs-test-shell--selector-skeleton selector))
        (start 0) (out nil)
        (re (concat (regexp-quote (char-to-string char))
                    "\\(-?[_a-zA-Z][_a-zA-Z0-9-]*\\)")))
    (while (string-match re text start)
      (push (match-string 1 text) out)
      (setq start (match-end 0)))
    (nreverse out)))

(defun gmacs-test-shell--norm-value (value)
  "Normalise the CSS VALUE for comparison with API.org 8.7.
Case and whitespace are folded, spaces around commas and parentheses go,
and \"0.40\", \".40\" and \".4\" all become \".4\"."
  (let ((v (downcase (string-trim value))))
    (setq v (replace-regexp-in-string "[[:space:]]+" " " v))
    (setq v (replace-regexp-in-string " ?\\([,()]\\) ?" "\\1" v))
    (setq v (replace-regexp-in-string "\\(\\`\\|[^0-9a-z#.]\\)0\\.\\([0-9]\\)" "\\1.\\2" v))
    (setq v (replace-regexp-in-string "\\(\\.[0-9]*[1-9]\\)0+\\([^0-9]\\|\\'\\)" "\\1\\2" v))
    (setq v (replace-regexp-in-string "\\([0-9]\\)\\.0+\\([^0-9]\\|\\'\\)" "\\1\\2" v))
    v))

(defun gmacs-test-shell--theme-selector-p (selector theme)
  "Return non-nil when SELECTOR selects the document under THEME.
THEME is \"dark\" or \"auto\"; :root, html or nothing may precede the
attribute selector of API.org 8.2."
  (string-match-p (concat "\\`\\(?::root\\|html\\)?\\[data-gmacs-theme=\""
                          (regexp-quote theme) "\"\\]\\'")
                  selector))

(defun gmacs-test-shell--context-matches-p (rule regexp)
  "Return non-nil when an at-rule enclosing RULE matches REGEXP."
  (seq-some (lambda (c) (string-match-p regexp c)) (plist-get rule :context)))

(defun gmacs-test-shell--token-value (rules token pred)
  "Return the last value of TOKEN declared by a rule of RULES matching PRED."
  (let ((value nil))
    (dolist (rule rules)
      (when (funcall pred rule)
        (let ((decl (assoc token (plist-get rule :decls))))
          (when decl (setq value (cdr decl))))))
    value))

(defun gmacs-test-shell--light-rule-p (rule)
  "Return non-nil when RULE is a top-level :root rule."
  (and (null (plist-get rule :context))
       (equal (gmacs-test-shell--selectors rule) '(":root"))))

(defun gmacs-test-shell--dark-rule-p (rule)
  "Return non-nil when RULE is the explicit dark override of API.org 8.2."
  (and (null (plist-get rule :context))
       (seq-some (lambda (s) (gmacs-test-shell--theme-selector-p s "dark"))
                 (gmacs-test-shell--selectors rule))))

(defun gmacs-test-shell--auto-dark-rule-p (rule)
  "Return non-nil when RULE is the auto dark override of API.org 8.2.
That is [data-gmacs-theme=\"auto\"] inside @media (prefers-color-scheme: dark)."
  (and (gmacs-test-shell--context-matches-p
        rule "prefers-color-scheme[[:space:]]*:[[:space:]]*dark")
       (seq-some (lambda (s) (gmacs-test-shell--theme-selector-p s "auto"))
                 (gmacs-test-shell--selectors rule))))

(defconst gmacs-test-shell--colour-properties
  (concat "\\`\\(?:color\\|background\\(?:-color\\|-image\\)?\\|border\\(?:-[a-z-]+\\)?"
          "\\|outline\\(?:-color\\)?\\|fill\\|stroke\\|[a-z-]*shadow"
          "\\|caret-color\\|accent-color\\|text-decoration\\(?:-color\\)?"
          "\\|column-rule\\(?:-color\\)?\\|stop-color\\|flood-color"
          "\\|lighting-color\\|scrollbar-color\\|text-emphasis-color\\)\\'")
  "Properties whose value may name a colour keyword.")

(defun gmacs-test-shell--colour-literals (property value)
  "Return every hardcoded colour in VALUE, the value of PROPERTY.
Hex colours and colour functions are found in any property; named
colours only in properties that take a colour."
  (let* ((v (replace-regexp-in-string
             "url([^)]*)\\|\"[^\"]*\"\\|'[^']*'" " " value))
         (out nil) (start 0) (case-fold-search t))
    (while (string-match "#\\([0-9a-fA-F]+\\)\\b" v start)
      (when (memq (length (match-string 1 v)) '(3 4 6 8))
        (push (match-string 0 v) out))
      (setq start (match-end 0)))
    (setq start 0)
    (while (string-match
            "\\b\\(rgba?\\|hsla?\\|hwb\\|lab\\|lch\\|oklab\\|oklch\\|color\\)[[:space:]]*("
            v start)
      (push (match-string 0 v) out)
      (setq start (match-end 0)))
    (when (string-match-p gmacs-test-shell--colour-properties property)
      (dolist (word (split-string (downcase v) "[^a-z-]+" t))
        (when (member word gmacs-test-shell--named-colours)
          (push word out))))
    (nreverse out)))

;;;; A small JavaScript reader

(defun gmacs-test-shell--js-regex-start-p (src i)
  "Return non-nil when the slash at I in SRC opens a regex literal."
  (let ((j (1- i)))
    (while (and (>= j 0) (memq (aref src j) '(?\s ?\t ?\n ?\r)))
      (setq j (1- j)))
    (or (< j 0)
        (let ((c (aref src j)))
          (cond
           ((memq c '(?= ?\( ?, ?: ?! ?& ?| ?? ?\; ?{ ?} ?\[ ?+ ?- ?* ?% ?< ?> ?~ ?^))
            t)
           ((or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z)))
            (let ((end (1+ j)))
              (while (and (>= j 0)
                          (let ((d (aref src j)))
                            (or (and (>= d ?a) (<= d ?z)) (and (>= d ?A) (<= d ?Z)))))
                (setq j (1- j)))
              (member (substring src (1+ j) end)
                      '("return" "typeof" "case" "in" "of" "new" "delete"
                        "void" "throw" "do" "else" "yield" "await"))))
           (t nil))))))

(defun gmacs-test-shell--js-skip-literal (src i)
  "Return the index past the literal opening at I in SRC, or nil.
Recognises string, template and regex literals."
  (let ((c (aref src i)) (n (length src)))
    (cond
     ((memq c '(?\" ?\'))
      (let ((j (1+ i)) (done nil))
        (while (and (< j n) (not done))
          (let ((d (aref src j)))
            (cond ((eq d ?\\) (setq j (+ j 2)))
                  ((eq d c) (setq j (1+ j) done t))
                  ((eq d ?\n) (setq done t))
                  (t (setq j (1+ j))))))
        (min j n)))
     ((eq c ?`)
      (let ((j (1+ i)) (done nil))
        (while (and (< j n) (not done))
          (let ((d (aref src j)))
            (cond
             ((eq d ?\\) (setq j (+ j 2)))
             ((eq d ?`) (setq j (1+ j) done t))
             ((and (eq d ?$) (< (1+ j) n) (eq (aref src (1+ j)) ?{))
              (setq j (or (gmacs-test-shell--js-match-brace src (1+ j)) n))
              (setq j (1+ j)))
             (t (setq j (1+ j))))))
        (min j n)))
     ((and (eq c ?/) (gmacs-test-shell--js-regex-start-p src i))
      (let ((j (1+ i)) (in-class nil) (end nil))
        (while (and (< j n) (not end))
          (let ((d (aref src j)))
            (cond ((eq d ?\n) (setq end 'abort))
                  ((eq d ?\\) (setq j (+ j 2)))
                  ((eq d ?\[) (setq in-class t j (1+ j)))
                  ((eq d ?\]) (setq in-class nil j (1+ j)))
                  ((and (eq d ?/) (not in-class)) (setq end (1+ j)))
                  (t (setq j (1+ j))))))
        (and (integerp end) end)))
     (t nil))))

(defun gmacs-test-shell--js-match (src open close-char)
  "Return the index of the CLOSE-CHAR matching the opener at OPEN in SRC."
  (let ((open-char (aref src open)) (i (1+ open)) (n (length src))
        (depth 1) (found nil))
    (while (and (< i n) (not found))
      (let* ((c (aref src i))
             (skip (and (memq c '(?\" ?\' ?` ?/))
                        (gmacs-test-shell--js-skip-literal src i))))
        (cond (skip (setq i skip))
              ((eq c open-char) (setq depth (1+ depth) i (1+ i)))
              ((eq c close-char)
               (setq depth (1- depth))
               (if (= depth 0) (setq found i) (setq i (1+ i))))
              (t (setq i (1+ i))))))
    found))

(defun gmacs-test-shell--js-match-brace (src open)
  "Return the index of the brace closing the one at OPEN in SRC."
  (gmacs-test-shell--js-match src open ?\}))

(defun gmacs-test-shell--js-source ()
  "Return the shipped gmacs.js with its comments blanked."
  (gmacs-test-strip-comments (gmacs-test-shell--asset-text "gmacs.js") 'js))

(defun gmacs-test-shell--js-strings (src)
  "Return (POS . CONTENT) for every string and template literal in SRC."
  (let ((i 0) (n (length src)) (out nil))
    (while (< i n)
      (let* ((c (aref src i))
             (end (and (memq c '(?\" ?\' ?` ?/))
                       (gmacs-test-shell--js-skip-literal src i))))
        (cond
         ((null end) (setq i (1+ i)))
         (t (unless (eq c ?/)
              (push (cons i (substring src (1+ i) (max (1+ i) (1- end)))) out))
            (setq i end)))))
    (nreverse out)))

(defun gmacs-test-shell--js-functions (src)
  "Return (NAME OPEN CLOSE PARAMS) for every named function in SRC.
OPEN and CLOSE are the indices of its body braces."
  (let ((start 0) (out nil))
    (while (string-match
            "\\bfunction[ \t\n]+\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*("
            src start)
      (let* ((name (match-string 1 src))
             (end (match-end 0))
             (paren (1- end))
             (close-paren (gmacs-test-shell--js-match src paren ?\)))
             (open (and close-paren (string-search "{" src close-paren)))
             (close (and open (gmacs-test-shell--js-match-brace src open))))
        (when close
          (push (list name open close
                      (split-string (substring src (1+ paren) close-paren)
                                    "[ \t\n,]+" t))
                out))
        (setq start end)))
    (nreverse out)))

(defun gmacs-test-shell--js-enclosing (functions pos)
  "Return the innermost of FUNCTIONS whose body contains POS, or nil."
  (let ((best nil))
    (dolist (f functions)
      (when (and (< (nth 1 f) pos) (< pos (nth 2 f))
                 (or (null best) (> (nth 1 f) (nth 1 best))))
        (setq best f)))
    best))

(defun gmacs-test-shell--js-body (src function)
  "Return the body text of FUNCTION, a `gmacs-test-shell--js-functions' entry."
  (substring src (nth 1 function) (1+ (nth 2 function))))

(defun gmacs-test-shell--js-function (functions name)
  "Return the entry of FUNCTIONS named NAME, or nil."
  (seq-find (lambda (f) (equal (car f) name)) functions))

(defun gmacs-test-shell--js-callees (src functions function)
  "Return the FUNCTIONS that FUNCTION's body calls by name."
  (let ((body (gmacs-test-shell--js-body src function)))
    (seq-filter (lambda (f)
                  (and (not (eq f function))
                       (string-match-p
                        (concat "\\(?:\\`\\|[^.A-Za-z0-9_$]\\)"
                                (regexp-quote (car f)) "[ \t\n]*(")
                        body)))
                functions)))

(defun gmacs-test-shell--js-reaches-p (src functions function regexp depth)
  "Return non-nil when FUNCTION's body, or a callee within DEPTH, has REGEXP."
  (or (string-match-p regexp (gmacs-test-shell--js-body src function))
      (and (> depth 0)
           (seq-some (lambda (callee)
                       (gmacs-test-shell--js-reaches-p
                        src functions callee regexp (1- depth)))
                     (gmacs-test-shell--js-callees src functions function)))))

(defun gmacs-test-shell--js-dispatch (src functions)
  "Return the renderer dispatch of SRC as an alist (NODE-TYPE . FUNCTION-NAME).
The dispatch is the function whose `case' for \"document\" returns F(...)."
  (let ((re "case[ \t\n]+'\\([a-z-]+\\)'[ \t\n]*:[ \t\n]*return[ \t\n]+\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*("))
    (when (string-match
           "case[ \t\n]+'document'[ \t\n]*:[ \t\n]*return[ \t\n]+[A-Za-z_$][A-Za-z0-9_$]*[ \t\n]*("
           src)
      (let* ((dispatcher (gmacs-test-shell--js-enclosing functions (match-beginning 0)))
             (body (and dispatcher (gmacs-test-shell--js-body src dispatcher)))
             (start 0) (out nil))
        (while (and body (string-match re body start))
          (push (cons (match-string 1 body) (match-string 2 body)) out)
          (setq start (match-end 0)))
        (nreverse out)))))

;;;; Sends, as the browser composes them

(defun gmacs-test-shell--js-arg-start (src pos)
  "Return the index of the first non-blank character at or after POS in SRC."
  (let ((n (length src)))
    (while (and (< pos n) (memq (aref src pos) '(?\s ?\t ?\n ?\r)))
      (setq pos (1+ pos)))
    pos))

(defun gmacs-test-shell--looking-at (regexp string pos)
  "Return the text after POS in STRING when REGEXP matches right at POS.
The match data then refers to the returned text, not to STRING."
  (let ((window (substring string pos (min (length string) (+ pos 300)))))
    (and (string-match (concat "\\`\\(?:" regexp "\\)") window) window)))

(defun gmacs-test-shell--forwarded-param (src pos function)
  "Return non-nil when the call argument at POS in SRC is a bare parameter.
That is, an identifier that is one of FUNCTION's parameters, then `)'."
  (let ((window (gmacs-test-shell--looking-at
                 "\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*)" src pos)))
    (and window function (member (match-string 1 window) (nth 3 function)))))

(defun gmacs-test-shell--js-literal-type (src open)
  "Return the string `type' of the object literal opening at OPEN in SRC."
  (let* ((close (gmacs-test-shell--js-match-brace src open))
         (text (and close (substring src open (1+ close)))))
    (and text
         (string-match "\\btype[ \t\n]*:[ \t\n]*['\"]\\([^'\"]+\\)['\"]" text)
         (match-string 1 text))))

(defun gmacs-test-shell--js-sends (src functions)
  "Return (TYPES . VIOLATIONS) for every message SRC puts on the socket.
A wrapper is a function that hands one of its own parameters to the
socket's .send(), directly or through another wrapper.  Every call of a
wrapper, and every .send(), must carry an object literal with a string
`type', or forward the enclosing wrapper's own parameter."
  (let ((wrappers nil) (types nil) (violations nil) (changed t))
    ;; Socket sends: find the direct wrappers, record literal messages.
    (let ((start 0))
      (while (string-match "\\.send[ \t\n]*(" src start)
        (let* ((pos (match-beginning 0))
               (end (match-end 0))
               (arg (gmacs-test-shell--js-arg-start src end))
               (fn (gmacs-test-shell--js-enclosing functions pos)))
          (let ((window (gmacs-test-shell--looking-at
                         "JSON\\.stringify[ \t\n]*(" src arg)))
            (when window
              (setq arg (gmacs-test-shell--js-arg-start src (+ arg (match-end 0))))))
          (cond
           ((eq (aref src arg) ?{)
            (let ((type (gmacs-test-shell--js-literal-type src arg)))
              (if type (push type types)
                (push (cons "socket send of a literal with no type"
                            (gmacs-test-shell--line-of src pos))
                      violations))))
           ((gmacs-test-shell--forwarded-param src arg fn)
            (cl-pushnew (car fn) wrappers :test #'equal))
           (t (push (cons "socket send of a computed message"
                          (gmacs-test-shell--line-of src pos))
                    violations)))
          (setq start end))))
    ;; Wrappers of wrappers, to a fixpoint.
    (while changed
      (setq changed nil)
      (dolist (f functions)
        (unless (member (car f) wrappers)
          (let ((body (gmacs-test-shell--js-body src f)))
            (dolist (w wrappers)
              (when (string-match
                     (concat "\\(?:\\`\\|[^.A-Za-z0-9_$]\\)" (regexp-quote w)
                             "[ \t\n]*([ \t\n]*\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*)")
                     body)
                (when (member (match-string 1 body) (nth 3 f))
                  (cl-pushnew (car f) wrappers :test #'equal)
                  (setq changed t))))))))
    ;; Every call of a wrapper.
    (dolist (w wrappers)
      (let ((start 0)
            (re (concat "\\(?:\\`\\|[^.A-Za-z0-9_$]\\)\\(" (regexp-quote w)
                        "\\)[ \t\n]*(")))
        (while (string-match re src start)
          (let* ((pos (match-beginning 1))
                 (end (match-end 0))
                 (arg (gmacs-test-shell--js-arg-start src end))
                 (fn (gmacs-test-shell--js-enclosing functions pos))
                 (declaration (string-match-p
                               "function[ \t\n]+\\'"
                               (substring src (max 0 (- pos 12)) pos))))
            (unless declaration
              (cond
               ((eq (aref src arg) ?{)
                (let ((type (gmacs-test-shell--js-literal-type src arg)))
                  (if type (push type types)
                    (push (cons (format "%s() of a literal with no type" w)
                                (gmacs-test-shell--line-of src pos))
                          violations))))
               ((and fn (member (car fn) wrappers)
                     (gmacs-test-shell--forwarded-param src arg fn)))
               (t (push (cons (format "%s() of a computed message" w)
                              (gmacs-test-shell--line-of src pos))
                        violations))))
            (setq start end)))))
    (cons (seq-uniq (nreverse types)) (nreverse violations))))

;;;; Patch-order fixtures, built fresh every time

(defun gmacs-test-shell--span (parent-id pos text)
  "Return a span of TEXT at POS under PARENT-ID, per API.org 4.2."
  (list :type "span" :id (format "%s/s%d" parent-id pos) :pos pos
        :text text :face :null :link :null))

(defun gmacs-test-shell--line (parent-id pos text)
  "Return a line node at POS under PARENT-ID holding one span of TEXT."
  (let ((id (format "%s/p%d" parent-id pos)))
    (list :type "line" :id id :pos pos
          :spans (vector (gmacs-test-shell--span id pos text)))))

(defun gmacs-test-shell--section (title pos &rest children)
  "Return a level-1 section TITLE at POS, a child of the root, with CHILDREN."
  (list :type "section" :id (concat "r/" (downcase title)) :pos pos
        :level 1 :title title :collapsed :false
        :children (vconcat children)))

(defun gmacs-test-shell--model (&rest children)
  "Return a complete API.org 4.1 model whose root holds CHILDREN."
  (list :schemaVersion 1
        :session (list :daemon "gmacs-test" :generatedAt 0)
        :buffer (list :name "*gmacs-test-shell*" :file :null
                      :majorMode "fundamental-mode" :modified :false
                      :readOnly :false :point 1 :category "generic"
                      :extractor "gmacs-extractor-procedural" :confidence 0.1)
        :region (list :start 1 :end 200 :bufferEnd 200)
        :view (list :type "document" :id "r" :pos 1
                    :children (vconcat children))
        :actions (vector)))

(defun gmacs-test-shell--kids (node)
  "Return NODE's child nodes as a list, whatever field holds them."
  (append (or (plist-get node :children) (plist-get node :spans)) nil))

(defun gmacs-test-shell--find (node id)
  "Return the node with ID in NODE's tree, or nil."
  (if (equal (plist-get node :id) id)
      node
    (seq-some (lambda (child) (gmacs-test-shell--find child id))
              (gmacs-test-shell--kids node))))

(defun gmacs-test-shell--child-ids (model &optional id)
  "Return the child ids of node ID (default the root) in MODEL's view."
  (mapcar (lambda (child) (plist-get child :id))
          (gmacs-test-shell--kids
           (gmacs-test-shell--find (plist-get model :view) (or id "r")))))

(defun gmacs-test-shell--text (model id)
  "Return the span text of node ID in MODEL's view, or nil if it is absent."
  (let ((node (gmacs-test-shell--find (plist-get model :view) id)))
    (and node
         (if (plist-member node :text)
             (plist-get node :text)
           (mapconcat (lambda (child)
                        (or (gmacs-test-shell--text
                             (list :view child) (plist-get child :id))
                            ""))
                      (gmacs-test-shell--kids node) "")))))

(defun gmacs-test-shell--apply (model &rest ops)
  "Apply OPS to MODEL through `gmacs-protocol-apply-ops', as a vector."
  (gmacs-test-call 'gmacs-protocol-apply-ops model (vconcat ops)))

;;;; Asset inventory (TESTING.org 7, I3)

(ert-deftest gmacs-test-shell-asset-inventory-is-the-route-table ()
  "assets/ ships exactly the files API.org 6.2's route table serves.
I3 scans the files on disk; an extra shipped file (an image, a font, a
second script) would be shipped without ever being scanned, and a missing
one would make a route 404.  Every shipped file must also be one the I3
scanner recognises, so the scan and the shipment are the same set."
  (let* ((dir (gmacs-test-shell--asset-dir))
         (shipped (and (file-directory-p dir)
                       (sort (mapcar (lambda (f) (file-relative-name f dir))
                                     (directory-files-recursively dir "" nil))
                             #'string<)))
         (scanned (sort (mapcar (lambda (f) (file-relative-name f dir))
                                (gmacs-test-asset-files dir))
                        #'string<)))
    (unless shipped
      (error "Gmacs API missing: assets/ (API.org 6.2) under %s"
             (abbreviate-file-name dir)))
    (should (equal gmacs-test-shell--route-files shipped))
    (should (equal shipped scanned))
    (dolist (name shipped)
      (should (> (file-attribute-size
                  (file-attributes (expand-file-name name dir)))
                 0)))))

(ert-deftest gmacs-test-shell-assets-are-served-byte-for-byte ()
  "The server serves the scanned files, unchanged (API.org 6.2 binding call).
`gmacs-server-asset-directory' must be the directory I3 scanned, and the
.css and .js routes must return those files byte-identically with the 6.2
MIME types; otherwise a green I3 proves nothing about the browser."
  (gmacs-test-require-api 'gmacs-server-asset-directory 'gmacs-server-serve-asset)
  (should (file-equal-p (gmacs-test-call 'gmacs-server-asset-directory)
                        (gmacs-test-shell--asset-dir)))
  (pcase-dolist (`(,name . ,mime) '(("gmacs.css" . "text/css; charset=utf-8")
                                    ("gmacs.js" . "text/javascript; charset=utf-8")))
    (let* ((response (gmacs-test-call 'gmacs-server-serve-asset (concat "/" name)))
           (body (plist-get response :body))
           (bytes (if (multibyte-string-p body)
                      (encode-coding-string body 'utf-8 t)
                    body)))
      (should (equal (list name 200 mime)
                     (list name (plist-get response :status)
                           (plist-get response :type))))
      (should (equal (gmacs-test-shell--asset-bytes name) bytes)))))

;;;; index.html (API.org 6.2, 6.4, 8.1, 8.2)

(ert-deftest gmacs-test-shell-index-defines-exactly-the-contract-ids ()
  "index.html defines every id of API.org 8.1, each once, and no other.
8.1: index.html is the only file that may define an id, the JS looks up
these and no others, and \"nothing else is an id\"."
  (let* ((ids (delq nil (mapcar (lambda (e) (gmacs-test-shell--attr e "id"))
                                (gmacs-test-shell--html)))))
    (should-not (seq-difference gmacs-test-shell--ids ids))
    (should-not (seq-difference ids gmacs-test-shell--ids))
    (should-not (gmacs-test-shell--duplicates ids))))

(ert-deftest gmacs-test-shell-index-follows-the-skeleton ()
  "Every 8.1 id sits on the skeleton's element, under the skeleton's parent.
The CSS lays out regions by these ids and the JS calls showModal() on the
dialogs, so a <div> where 8.1 says <dialog>, or the save button moved out
of the status bar, breaks the other two agents' code."
  (let ((elements (gmacs-test-shell--html)) (problems nil))
    (pcase-dolist (`(,id ,tag ,parent ,type) gmacs-test-shell--skeleton)
      (let ((element (gmacs-test-shell--element-by-id elements id)))
        (cond
         ((null element) (push (list id 'missing) problems))
         (t
          (unless (equal (plist-get element :tag) tag)
            (push (list id 'tag (plist-get element :tag) 'expected tag) problems))
          (if (eq parent :head)
              (unless (equal (plist-get (plist-get element :parent) :tag) "head")
                (push (list id 'not-in-head) problems))
            (let ((actual (gmacs-test-shell--id-parent element)))
              (unless (equal actual parent)
                (push (list id 'parent actual 'expected parent) problems))))
          (when (and type (not (equal (gmacs-test-shell--attr element "type") type)))
            (push (list id 'type (gmacs-test-shell--attr element "type")
                        'expected type)
                  problems))))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-index-bootstrap-placeholder ()
  "The 6.4 placeholder occurs once, as the whole text of the last <head> element.
The server does one literal replacement over the whole file, comments
included, so a second occurrence anywhere would be substituted too; and
the element must be the non-executing JSON script with id gmacs-bootstrap."
  (let* ((raw (gmacs-test-shell--asset-text "index.html"))
         (elements (gmacs-test-shell--parse-html raw))
         (boot (gmacs-test-shell--element-by-id elements "gmacs-bootstrap"))
         (head (seq-find (lambda (e) (equal (plist-get e :tag) "head")) elements))
         (head-children (seq-filter (lambda (e) (eq (plist-get e :parent) head))
                                    elements)))
    (should (= 1 (gmacs-test-shell--count "__GMACS_BOOTSTRAP__" raw)))
    (should boot)
    (should (equal "script" (plist-get boot :tag)))
    (should (equal "application/json"
                   (downcase (or (gmacs-test-shell--attr boot "type") ""))))
    (should (equal "__GMACS_BOOTSTRAP__" (string-trim (or (plist-get boot :text) ""))))
    (should head)
    (should (eq boot (car (last head-children))))))

(ert-deftest gmacs-test-shell-index-root-and-head ()
  "The <html> root starts as 8.1/8.2 say, and <head> loads the two assets.
The root carries data-gmacs-theme=\"auto\" and data-gmacs-mode=\"beginner\"
before any script runs, so the first paint is Beginner and follows the
system theme; any other data-gmacs-* attribute must use an 8.2 value.
The stylesheet and the script are the relative gmacs.css and gmacs.js
of the 6.2 routes."
  (let* ((elements (gmacs-test-shell--html))
         (root (seq-find (lambda (e) (equal (plist-get e :tag) "html")) elements))
         (in-head (lambda (e)
                    (equal (plist-get (plist-get e :parent) :tag) "head"))))
    (should root)
    (should (equal "auto" (gmacs-test-shell--attr root "data-gmacs-theme")))
    (should (equal "beginner" (gmacs-test-shell--attr root "data-gmacs-mode")))
    (pcase-dolist (`(,name . ,value) (plist-get root :attrs))
      (when (string-prefix-p "data-gmacs-" name)
        (should (member value (cdr (assoc name gmacs-test-shell--root-attributes))))))
    (should (seq-find (lambda (e)
                        (and (funcall in-head e)
                             (equal (plist-get e :tag) "link")
                             (member "stylesheet"
                                     (split-string
                                      (downcase (or (gmacs-test-shell--attr e "rel") ""))))
                             (equal (gmacs-test-shell--attr e "href") "gmacs.css")))
                      elements))
    (should (seq-find (lambda (e)
                        (and (funcall in-head e)
                             (equal (plist-get e :tag) "script")
                             (equal (gmacs-test-shell--attr e "src") "gmacs.js")))
                      elements))))

(ert-deftest gmacs-test-shell-index-needs-no-unsafe-inline ()
  "index.html works under the 6.2 CSP, which has no 'unsafe-inline'.
No inline script other than the non-executing JSON bootstrap, no <style>
element, no style= attribute and no on*= event handler attribute: each
would be blocked by the browser and fail silently."
  (let ((problems nil))
    (dolist (e (gmacs-test-shell--html))
      (let ((tag (plist-get e :tag)))
        (when (and (equal tag "script")
                   (not (gmacs-test-shell--attr e "src"))
                   (not (equal (downcase (or (gmacs-test-shell--attr e "type") ""))
                               "application/json")))
          (push (list 'inline-script (plist-get e :attrs)) problems))
        (when (equal tag "style")
          (push 'style-element problems))
        (pcase-dolist (`(,name . ,_) (plist-get e :attrs))
          (when (or (equal name "style") (string-prefix-p "on" name))
            (push (list tag name) problems)))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-index-uses-only-contract-classes ()
  "Every class on an index.html element is one of API.org 8.3-8.6."
  (let ((unknown nil))
    (dolist (e (gmacs-test-shell--html))
      (dolist (class (split-string (or (gmacs-test-shell--attr e "class") "")))
        (unless (gmacs-test-shell--class-p class)
          (cl-pushnew class unknown :test #'equal))))
    (should-not (reverse unknown))))

;;;; gmacs.css (API.org 8.2-8.7)

(ert-deftest gmacs-test-shell-css-declares-every-token-light ()
  "gmacs.css declares every 8.7 token on :root with the stated light default.
A missing token leaves every var() that reads it unset, and a user's
replacement token file can only redefine names that exist."
  (let ((rules (gmacs-test-shell--css-rules)) (problems nil))
    (pcase-dolist (`(,token ,light ,_) gmacs-test-shell--tokens)
      (let ((value (gmacs-test-shell--token-value
                    rules token #'gmacs-test-shell--light-rule-p)))
        (unless (and value (equal (gmacs-test-shell--norm-value value)
                                  (gmacs-test-shell--norm-value light)))
          (push (list token value 'expected light) problems))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-css-declares-every-token-dark-twice ()
  "Every 8.7 dark value is declared in both dark overrides of 8.2.
Once under [data-gmacs-theme=\"dark\"] for the explicit toggle, and once
under [data-gmacs-theme=\"auto\"] inside @media (prefers-color-scheme:
dark) for the default theme; missing either makes one of the two
routes to dark mode show light colours."
  (let ((rules (gmacs-test-shell--css-rules)) (problems nil))
    (pcase-dolist (`(,token ,_ ,dark) gmacs-test-shell--tokens)
      (when dark
        (dolist (route (list (cons 'explicit #'gmacs-test-shell--dark-rule-p)
                             (cons 'auto #'gmacs-test-shell--auto-dark-rule-p)))
          (let ((value (gmacs-test-shell--token-value rules token (cdr route))))
            (unless (and value (equal (gmacs-test-shell--norm-value value)
                                      (gmacs-test-shell--norm-value dark)))
              (push (list (car route) token value 'expected dark) problems))))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-css-uses-only-contract-classes ()
  "Every class in a gmacs.css selector is one of API.org 8.3-8.6.
8.1: the CSS file \"invents no class names\"; a class the JS never emits
is dead styling, and a utility class breaks the BEM scheme of 8.3."
  (let ((unknown nil))
    (dolist (rule (gmacs-test-shell--css-rules))
      (when (gmacs-test-shell--selector-rule-p rule)
        (dolist (selector (gmacs-test-shell--selectors rule))
          (dolist (class (gmacs-test-shell--selector-names selector ?.))
            (unless (gmacs-test-shell--class-p class)
              (cl-pushnew class unknown :test #'equal))))))
    (should-not (reverse unknown))))

(ert-deftest gmacs-test-shell-css-selects-only-contract-ids ()
  "Every id in a gmacs.css selector is an API.org 8.1 id."
  (let ((unknown nil))
    (dolist (rule (gmacs-test-shell--css-rules))
      (when (gmacs-test-shell--selector-rule-p rule)
        (dolist (selector (gmacs-test-shell--selectors rule))
          (dolist (id (gmacs-test-shell--selector-names selector ?#))
            (unless (member id gmacs-test-shell--ids)
              (cl-pushnew id unknown :test #'equal))))))
    (should-not (reverse unknown))))

(ert-deftest gmacs-test-shell-css-styles-ids-only-for-layout-regions ()
  "gmacs.css styles by id only the layout regions 8.1 marks.
8.1: \"The CSS file styles by class, not by id, except for the seven
layout regions marked below.\"  The skeleton marks six; any other id in
a selector couples the stylesheet to the HTML agent's ids."
  (let ((offending nil))
    (dolist (rule (gmacs-test-shell--css-rules))
      (when (gmacs-test-shell--selector-rule-p rule)
        (dolist (selector (gmacs-test-shell--selectors rule))
          (dolist (id (gmacs-test-shell--selector-names selector ?#))
            (unless (member id gmacs-test-shell--layout-regions)
              (cl-pushnew id offending :test #'equal))))))
    (should-not (reverse offending))))

(ert-deftest gmacs-test-shell-css-reads-only-contract-attributes ()
  "gmacs.css reads only the data attributes and values of API.org 8.2/8.4.
8.2: \"The CSS agent may rely on exactly these four and no others\",
plus data-gmacs-id/-pos from 8.4; a value outside 8.2's list is a state
the JS never sets."
  (let ((problems nil))
    (dolist (rule (gmacs-test-shell--css-rules))
      (when (gmacs-test-shell--selector-rule-p rule)
        (dolist (selector (gmacs-test-shell--selectors rule))
          (let ((start 0))
            (while (string-match
                    (concat "\\[[[:space:]]*\\(data-[a-zA-Z0-9_-]+\\)[[:space:]]*"
                            "\\(?:[~|^$*]?=[[:space:]]*\\(?:\"\\([^\"]*\\)\"\\|\\([^]\"[:space:]]+\\)\\)\\)?")
                    selector start)
              (let* ((name (match-string 1 selector))
                     (value (or (match-string 2 selector) (match-string 3 selector)))
                     (root (assoc name gmacs-test-shell--root-attributes)))
                (cond
                 ((member name gmacs-test-shell--node-attributes))
                 ((null root) (cl-pushnew (list 'attribute name) problems :test #'equal))
                 ((and value (not (member value (cdr root))))
                  (cl-pushnew (list 'value name value) problems :test #'equal))))
              (setq start (match-end 0)))))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-css-hardcodes-no-colour ()
  "No colour literal appears outside the 8.7 token declarations.
8.7: \"No component hardcodes a value.\"  A literal colour in a
component rule ignores dark mode and any replacement token file.  Colour
literals may appear only as the value of an 8.7 token declared in a
theme rule (:root, the dark override, or the auto dark override)."
  (let* ((tokens (mapcar #'car gmacs-test-shell--tokens))
         (src (gmacs-test-strip-comments (gmacs-test-shell--asset-text "gmacs.css") 'css))
         (problems nil))
    (dolist (rule (car (gmacs-test-shell--css-parse-1 src 0 nil)))
      (let ((theme-rule (or (gmacs-test-shell--light-rule-p rule)
                            (gmacs-test-shell--dark-rule-p rule)
                            (gmacs-test-shell--auto-dark-rule-p rule))))
        (pcase-dolist (`(,prop . ,value) (plist-get rule :decls))
          (let ((literals (gmacs-test-shell--colour-literals prop value)))
            (when (and literals
                       (not (and theme-rule (member prop tokens))))
              (push (list (plist-get rule :prelude) prop literals) problems))))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-css-respects-reduced-motion ()
  "Motion in gmacs.css respects prefers-reduced-motion (API.org 8.7).
Every transition or animation either sits inside @media
\(prefers-reduced-motion: no-preference), or takes its timing only from
the --gmacs-duration-* tokens while @media (prefers-reduced-motion:
reduce) zeroes all three on :root.  No rule may re-raise a duration token
after that, and smooth scrolling is motion too."
  (let* ((rules (gmacs-test-shell--css-rules))
         (motion "\\`\\(?:transition\\|animation\\)\\(?:-duration\\|-delay\\)?\\'")
         (calm "prefers-reduced-motion[[:space:]]*:[[:space:]]*no-preference")
         (reduce "prefers-reduced-motion[[:space:]]*:[[:space:]]*reduce")
         (durations '("--gmacs-duration-fast" "--gmacs-duration-base"
                      "--gmacs-duration-slow"))
         (zero "\\`0\\(?:\\.0*\\)?\\(?:m?s\\)?\\'")
         (token-driven nil) (problems nil))
    (dolist (rule rules)
      (let ((guarded (gmacs-test-shell--context-matches-p rule calm))
            (reducing (gmacs-test-shell--context-matches-p rule reduce)))
        (pcase-dolist (`(,prop . ,value) (plist-get rule :decls))
          (cond
           ((and (string-match-p motion prop) (not guarded)
                 (not (string-match-p "\\`none\\'" value)))
            (let ((start 0) (literal nil))
              (while (string-match
                      "\\(?:\\`\\|[^-a-z0-9.]\\)\\([0-9]*\\.?[0-9]+\\)\\(m?s\\)\\b"
                      value start)
                (unless (zerop (string-to-number (match-string 1 value)))
                  (setq literal (match-string 0 value)))
                (setq start (match-end 0)))
              (if literal
                  (push (list 'literal-duration (plist-get rule :prelude) prop value)
                        problems)
                (setq token-driven t))))
           ((and (equal prop "scroll-behavior") (not guarded) (not reducing)
                 (equal (downcase value) "smooth"))
            (push (list 'smooth-scroll (plist-get rule :prelude)) problems))
           ((and (member prop durations)
                 (not (gmacs-test-shell--light-rule-p rule))
                 (not reducing)
                 (not (string-match-p zero (string-trim value))))
            (push (list 'duration-token-redeclared (plist-get rule :prelude) prop)
                  problems))))))
    (when token-driven
      (dolist (token durations)
        (let ((value (gmacs-test-shell--token-value
                      rules token
                      (lambda (rule)
                        (and (gmacs-test-shell--context-matches-p rule reduce)
                             (seq-some (lambda (s) (member s '(":root" "html")))
                                       (gmacs-test-shell--selectors rule)))))))
          (unless (and value (string-match-p zero (string-trim value)))
            (push (list 'not-zeroed-under-reduce token value) problems)))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-css-hides-advanced-in-beginner ()
  "gmacs.css hides .gmacs-advanced in Beginner mode (API.org 8.2).
\"Advanced-mode surfaces are hidden by CSS, revealed by CSS, never by JS
removing nodes\": the rule is [data-gmacs-mode=\"beginner\"]
.gmacs-advanced { display: none; }."
  (should
   (seq-some
    (lambda (rule)
      (and (null (plist-get rule :context))
           (seq-some (lambda (s)
                       (string-match-p
                        "\\`\\(?::root\\|html\\)?\\[data-gmacs-mode=\"beginner\"\\] \\.gmacs-advanced\\'"
                        s))
                     (gmacs-test-shell--selectors rule))
           (let ((display (cdr (assoc "display" (plist-get rule :decls)))))
             (and display (string-match-p "\\`none\\b" display)))))
    (gmacs-test-shell--css-rules))))

;;;; gmacs.js (API.org 4.2, 6.4, 7.2, 7.3, 8.1, 8.4, 8.8)

(ert-deftest gmacs-test-shell-js-names-only-contract-ids-and-classes ()
  "Every gmacs- name in a gmacs.js string is an 8.1 id, an 8.3-8.6 class,
an 8.2/8.4 data attribute, or an elisp name API.org gives the browser.
8.1: the JS looks up the 8.1 ids \"and no others\"; 8.4: it writes only
contract classes.  \"#x\" must be an id and \".x\" a class.  A name in
none of these sets is an invented id or class."
  (let* ((src (gmacs-test-shell--js-source)) (problems nil))
    (pcase-dolist (`(,pos . ,content) (gmacs-test-shell--js-strings src))
      (let ((start 0))
        (while (string-match
                "\\(?:\\`\\|[^A-Za-z0-9_-]\\)\\([.#]?\\)\\(\\(?:data-\\)?gmacs-[A-Za-z0-9_-]*\\)"
                content start)
          (let ((sigil (match-string 1 content))
                (name (match-string 2 content)))
            (unless
                (cond
                 ((string-prefix-p "data-" name)
                  (or (equal name "data-gmacs-")
                      (assoc name gmacs-test-shell--root-attributes)
                      (member name gmacs-test-shell--node-attributes)))
                 ((equal sigil "#") (member name gmacs-test-shell--ids))
                 ((equal sigil ".") (gmacs-test-shell--class-p name))
                 (t (or (member name gmacs-test-shell--ids)
                        (gmacs-test-shell--class-p name)
                        (gmacs-test-shell--class-prefix-p name)
                        (member name gmacs-test-shell--elisp-names))))
              (push (list (concat sigil name) (gmacs-test-shell--line-of src pos))
                    problems)))
          (setq start (match-end 0)))))
    (should-not (reverse problems))))

(defun gmacs-test-shell--js-id-lookups (src functions)
  "Return (ID . LINE) for every id SRC looks up through a literal.
Lookups are getElementById, any function that hands one of its own
parameters to it (to a fixpoint, so byId and openDialog count), and a
#id inside a literal selector given to querySelector, querySelectorAll,
closest or matches."
  (let ((lookups (list "getElementById")) (changed t) (out nil))
    (while changed
      (setq changed nil)
      (dolist (f functions)
        (unless (member (car f) lookups)
          (let ((body (gmacs-test-shell--js-body src f)))
            (when (seq-some
                   (lambda (callee)
                     (and (string-match
                           (concat "\\(?:\\`\\|[^A-Za-z0-9_$]\\)" (regexp-quote callee)
                                   "[ \t\n]*([ \t\n]*\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*)")
                           body)
                          (member (match-string 1 body) (nth 3 f))))
                   lookups)
              (push (car f) lookups)
              (setq changed t))))))
    (dolist (callee lookups)
      (let ((start 0)
            (re (concat "\\(?:\\`\\|[^A-Za-z0-9_$]\\)" (regexp-quote callee)
                        "[ \t\n]*([ \t\n]*\\(?:'\\([^'\n]*\\)'\\|\"\\([^\"\n]*\\)\"\\)")))
        (while (string-match re src start)
          (push (cons (or (match-string 1 src) (match-string 2 src))
                      (gmacs-test-shell--line-of src (match-beginning 0)))
                out)
          (setq start (match-end 0)))))
    (let ((start 0)
          (re (concat "\\(?:querySelector\\(?:All\\)?\\|closest\\|matches\\)"
                      "[ \t\n]*([ \t\n]*\\(?:'\\([^'\n]*\\)'\\|\"\\([^\"\n]*\\)\"\\)")))
      (while (string-match re src start)
        (let ((selector (gmacs-test-shell--selector-skeleton
                         (or (match-string 1 src) (match-string 2 src))))
              (line (gmacs-test-shell--line-of src (match-beginning 0))))
          (setq start (match-end 0))
          (dolist (id (gmacs-test-shell--selector-names selector ?#))
            (push (cons id line) out)))))
    (nreverse out)))

(ert-deftest gmacs-test-shell-js-looks-up-only-contract-ids ()
  "Every id gmacs.js looks up is an API.org 8.1 id.
8.1: \"The JS file looks up these ids and no others.\"  The string scan
above only sees names that start with gmacs-; this one reads the lookups
themselves, so byId(\"app\") or querySelector(\"#root\") fails too.  The
JS must look up at least the view it renders into."
  (let* ((src (gmacs-test-shell--js-source))
         (lookups (gmacs-test-shell--js-id-lookups
                   src (gmacs-test-shell--js-functions src))))
    (should (assoc "gmacs-view" lookups))
    (should-not (seq-remove (lambda (lookup)
                              (member (car lookup) gmacs-test-shell--ids))
                            lookups))))

(ert-deftest gmacs-test-shell-js-never-mints-ids ()
  "gmacs.js never gives an element an id (API.org 8.1).
\"assets/index.html is the only file that may define an id.\""
  (let ((src (gmacs-test-shell--js-source)) (problems nil) (start 0))
    (while (string-match
            (concat "\\.id[ \t\n]*=[^=]\\|setAttribute[ \t\n]*([ \t\n]*['\"]id['\"]"
                    "\\|\\[[ \t\n]*['\"]id['\"][ \t\n]*\\][ \t\n]*=[^=]")
            src start)
      (push (gmacs-test-shell--line-of src (match-beginning 0)) problems)
      (setq start (match-end 0)))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-js-boots-and-connects-as-specified ()
  "gmacs.js reads the 6.4 bootstrap as JSON text and connects to 127.0.0.1.
The bootstrap is a non-executing JSON script: the JS must JSON.parse its
textContent.  The CSP of 6.2 allows no eval, so no eval(), new Function()
or string timer.  The socket goes to ws://127.0.0.1 on the bootstrap's
wsPort, the only origin the 6.2 connect-src permits."
  (let* ((src (gmacs-test-shell--js-source))
         (functions (gmacs-test-shell--js-functions src))
         (boot-pos (string-search "'gmacs-bootstrap'" src))
         (reader (and boot-pos (gmacs-test-shell--js-enclosing functions boot-pos)))
         (body (and reader (gmacs-test-shell--js-body src reader)))
         (sockets nil) (start 0))
    (should reader)
    (should (string-match-p "JSON\\.parse[ \t\n]*(" body))
    (should (string-match-p "\\.textContent\\b" body))
    (should-not (string-match-p "\\beval[ \t\n]*(\\|\\bnew[ \t\n]+Function[ \t\n]*(" src))
    (should-not (string-match-p
                 "\\bset\\(?:Timeout\\|Interval\\)[ \t\n]*([ \t\n]*['\"`]" src))
    (while (string-match "\\bnew[ \t\n]+WebSocket[ \t\n]*(" src start)
      (push (substring src (match-end 0)
                       (min (length src) (+ (match-end 0) 120)))
            sockets)
      (setq start (match-end 0)))
    (should sockets)
    (dolist (arg sockets)
      (should (string-match-p "\\`[ \t\n]*['\"`]ws://127\\.0\\.0\\.1:" arg))
      (should (string-match-p "\\`[^;]*wsPort" arg)))))

(ert-deftest gmacs-test-shell-js-renders-every-node-type ()
  "gmacs.js has a renderer for every node type of API.org 4.2.
Static scan of the renderer dispatch: each type has a `case' that
returns a call to a function defined in the file.  A type without one
falls to the unknown-node fallback and its content is lost."
  (let* ((src (gmacs-test-shell--js-source))
         (functions (gmacs-test-shell--js-functions src))
         (dispatch (gmacs-test-shell--js-dispatch src functions)))
    (should dispatch)
    (should-not (seq-remove (lambda (type) (assoc type dispatch))
                            gmacs-test-shell--node-types))
    (should-not (seq-remove (lambda (entry)
                              (gmacs-test-shell--js-function functions (cdr entry)))
                            dispatch))))

(ert-deftest gmacs-test-shell-js-innerhtml-only-in-html-renderer ()
  "Buffer text never reaches an HTML parser in gmacs.js.
innerHTML may be assigned from data only inside the renderer the
dispatch uses for \"html\" nodes (DESIGN.org 4's escape hatch); anywhere
else only a constant string literal may be assigned, which cannot carry
buffer text.  outerHTML, insertAdjacentHTML, document.write,
createContextualFragment, DOMParser, srcdoc, setHTMLUnsafe and
parseHTMLUnsafe are not used at all, and neither is innerHTML reached
through a computed member such as el[\"innerHTML\"].
The html renderer itself must parse its node's :html."
  (let* ((src (gmacs-test-shell--js-source))
         (functions (gmacs-test-shell--js-functions src))
         (dispatch (gmacs-test-shell--js-dispatch src functions))
         (renderer (gmacs-test-shell--js-function functions
                                                  (cdr (assoc "html" dispatch))))
         (problems nil) (start 0))
    (should renderer)
    (while (string-match
            (concat "\\.innerHTML\\b\\|\\.outerHTML\\b\\|\\binsertAdjacentHTML\\b"
                    "\\|\\bdocument\\.write\\|\\bcreateContextualFragment\\b"
                    "\\|\\bDOMParser\\b\\|\\bsrcdoc\\b"
                    "\\|\\[[ \t\n]*['\"`]\\(?:inner\\|outer\\)HTML['\"`]"
                    "\\|\\b\\(?:set\\|parse\\)HTMLUnsafe\\b")
            src start)
      (let* ((pos (match-beginning 0))
             (end (match-end 0))
             (sink (match-string 0 src))
             (inside (eq (gmacs-test-shell--js-enclosing functions pos) renderer))
             (constant (and (equal sink ".innerHTML")
                            (gmacs-test-shell--looking-at
                             "[ \t\n]*=[ \t\n]*\\(?:'[^'\\\n]*'\\|\"[^\"\\\n]*\"\\)[ \t\n]*[;,)]"
                             src end))))
        (unless (or (and inside (equal sink ".innerHTML")) constant)
          (push (gmacs-test-shell--line-of src pos) problems))
        (setq start end)))
    (should-not (reverse problems))
    (should (string-match-p "\\.innerHTML[ \t\n]*=[^=;]*\\.html\\b"
                            (gmacs-test-shell--js-body src renderer)))))

(ert-deftest gmacs-test-shell-js-hardcodes-no-colour ()
  "gmacs.js puts no colour literal on the page (API.org 8.7).
\"No component hardcodes a value\" holds for the JS as much as for the
CSS: the chart renderer builds SVG, and a fill or stroke of \"#3b6ef6\"
set from JS ignores dark mode and every replacement token file exactly
as a literal in gmacs.css would.  No string or template literal may hold
a hex colour or a colour function, nor be exactly a CSS named colour."
  (let ((src (gmacs-test-shell--js-source)) (problems nil))
    (pcase-dolist (`(,pos . ,content) (gmacs-test-shell--js-strings src))
      (let ((literals (append (gmacs-test-shell--colour-literals "content" content)
                              (and (member (downcase (string-trim content))
                                           gmacs-test-shell--named-colours)
                                   (list content)))))
        (when literals
          (push (list literals (gmacs-test-shell--line-of src pos)) problems))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-js-adds-no-unguarded-motion ()
  "gmacs.js animates nothing behind prefers-reduced-motion's back (8.7).
The CSS motion guard only covers CSS motion.  Smooth scrolling and the
Web Animations API started from JS are motion too, so either gmacs.js
uses none of them, or it consults the prefers-reduced-motion media
query through matchMedia."
  (let* ((src (gmacs-test-shell--js-source))
         (motion nil) (start 0))
    (while (string-match
            (concat "\\bbehavior[ \t\n]*:[ \t\n]*['\"`]smooth['\"`]"
                    "\\|\\bscrollBehavior[ \t\n]*=[ \t\n]*['\"`]smooth"
                    "\\|\\.animate[ \t\n]*(")
            src start)
      (push (gmacs-test-shell--line-of src (match-beginning 0)) motion)
      (setq start (match-end 0)))
    (should-not (unless (string-match-p
                         "matchMedia[ \t\n]*([^)]*prefers-reduced-motion" src)
                  (reverse motion)))))

(ert-deftest gmacs-test-shell-js-text-renderers-write-text-nodes ()
  "Each renderer that shows buffer text reads its field and writes text.
For span, diff-line, row, section, diff-file, diff-hunk, turn and code,
the renderer the dispatch names must read the node's text-bearing field
and reach createTextNode, textContent or innerText (directly or through
a helper), so the text arrives as text and is not dropped."
  (let* ((src (gmacs-test-shell--js-source))
         (functions (gmacs-test-shell--js-functions src))
         (dispatch (gmacs-test-shell--js-dispatch src functions))
         (fields '(("span" . "text") ("diff-line" . "text") ("row" . "cells")
                   ("section" . "title") ("diff-file" . "path")
                   ("diff-hunk" . "header") ("turn" . "author") ("code" . "text")))
         (problems nil))
    (pcase-dolist (`(,type . ,field) fields)
      (let ((renderer (gmacs-test-shell--js-function
                       functions (cdr (assoc type dispatch)))))
        (cond
         ((null renderer) (push (list type 'no-renderer) problems))
         (t
          (unless (string-match-p (concat "\\." field "\\b")
                                  (gmacs-test-shell--js-body src renderer))
            (push (list type 'never-reads field) problems))
          (unless (gmacs-test-shell--js-reaches-p
                   src functions renderer
                   "createTextNode[ \t\n]*(\\|\\.textContent[ \t\n]*=[^=]\\|\\.innerText[ \t\n]*=[^=]"
                   2)
            (push (list type 'no-text-node) problems))))))
    (should-not (reverse problems))))

(ert-deftest gmacs-test-shell-js-sends-only-protocol-messages ()
  "gmacs.js sends only API.org 7.2 message types, and every 8.8 one.
Every message on the socket is an object literal with a literal type
\(so the set is statically known), every type is a 7.2 client type, and
hello plus each message 8.8's gesture table names is actually sent."
  (let* ((src (gmacs-test-shell--js-source))
         (result (gmacs-test-shell--js-sends src (gmacs-test-shell--js-functions src)))
         (types (car result)))
    (should-not (cdr result))
    (should-not (seq-difference types gmacs-test-shell--client-types))
    (should-not (seq-difference gmacs-test-shell--gesture-types types))))

(ert-deftest gmacs-test-shell-js-handles-exactly-server-messages ()
  "gmacs.js dispatches exactly the API.org 7.3 server-to-client types.
The inbound switch is the one with a `case' for \"model\": a 7.3 type
missing from it is silently dropped, and a type not in 7.3 is a message
the daemon never sends."
  (let* ((src (gmacs-test-shell--js-source))
         (functions (gmacs-test-shell--js-functions src))
         (pos (string-match "case[ \t\n]+'model'[ \t\n]*:" src))
         (handler (and pos (gmacs-test-shell--js-enclosing functions pos)))
         (body (and handler (gmacs-test-shell--js-body src handler)))
         (labels nil) (start 0))
    (should handler)
    (while (string-match "case[ \t\n]+'\\([^']+\\)'[ \t\n]*:" body start)
      (push (match-string 1 body) labels)
      (setq start (match-end 0)))
    (should (equal (sort (copy-sequence gmacs-test-shell--server-types) #'string<)
                   (sort (seq-uniq labels) #'string<)))))

(defun gmacs-test-shell--gesture-call (src literal)
  "Return (CALLEE . ARGS-TEXT) for the call passing LITERAL in SRC, or nil.
LITERAL is a quoted JS string, single quotes included."
  (when (string-match
         (concat "\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*([ \t\n]*"
                 (regexp-quote literal))
         src)
    (let* ((callee (match-string 1 src))
           (paren (string-search "(" src (match-beginning 1)))
           (close (gmacs-test-shell--js-match src paren ?\))))
      (cons callee (substring src (1+ paren) (or close (length src)))))))

(defun gmacs-test-shell--invoker-p (src functions name)
  "Return non-nil when the function NAME in SRC puts an invoke on the wire."
  (let ((f (gmacs-test-shell--js-function functions name)))
    (and f (gmacs-test-shell--js-reaches-p
            src functions f "type[ \t\n]*:[ \t\n]*'invoke'" 1))))

(defun gmacs-test-shell--gesture-commands (src functions literal)
  "Return the commands SRC invokes in the handlers of the element LITERAL.
LITERAL is a quoted id such as \"\\='gmacs-save-button\\='\".  For every
occurrence, the next 400 characters (cut at the next `case') are searched
for calls F(\"command\", ...) where F puts an invoke on the wire."
  (let ((start 0) (out nil))
    (while (setq start (string-search literal src start))
      (let* ((from (+ start (length literal)))
             (next-case (string-match "\\bcase[ \t\n]+['\"]" src from))
             (to (min (length src) (+ from 400) (or next-case (length src))))
             (window (substring src from to))
             (pos 0))
        (while (string-match
                "\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*([ \t\n]*'\\([^'\n]+\\)'"
                window pos)
          (let ((callee (match-string 1 window))
                (command (match-string 2 window))
                (end (match-end 0)))
            (when (gmacs-test-shell--invoker-p src functions callee)
              (cl-pushnew command out :test #'equal))
            (setq pos end)))
        (setq start from)))
    (nreverse out)))

(ert-deftest gmacs-test-shell-js-gestures-invoke-their-commands ()
  "The 8.8 command gestures send invoke with the 8.8 command.
#gmacs-save-button sends invoke \"save-buffer\", and a .gmacs-span--link
click sends invoke \"gmacs-follow-link\" with the link as its argument;
the function each is handed to must put an invoke on the wire."
  (let* ((src (gmacs-test-shell--js-source))
         (functions (gmacs-test-shell--js-functions src))
         (link (gmacs-test-shell--gesture-call src "'gmacs-follow-link'")))
    (should (equal '("save-buffer")
                   (gmacs-test-shell--gesture-commands
                    src functions "'gmacs-save-button'")))
    (should link)
    (should (gmacs-test-shell--invoker-p src functions (car link)))
    (should (string-match-p "\\blink\\b" (cdr link)))))

(defun gmacs-test-shell--literal-invocations (src functions)
  "Return (COMMAND . EMPTY-ARGS) for every invoke of a literal command in SRC.
A call F(\"command\", ARGS...) counts when F puts an invoke on the wire;
EMPTY-ARGS is non-nil when ARGS is the literal [], which API.org 7.2
defines as \"call it interactively\"."
  (let ((start 0) (out nil)
        (re (concat "\\([A-Za-z_$][A-Za-z0-9_$]*\\)[ \t\n]*([ \t\n]*"
                    "\\(?:'\\([^'\n]+\\)'\\|\"\\([^\"\n]+\\)\"\\)"
                    "[ \t\n]*\\(?:,[ \t\n]*\\(\\[[ \t\n]*\\]\\)\\)?")))
    (while (string-match re src start)
      (let ((callee (match-string 1 src))
            (command (or (match-string 2 src) (match-string 3 src)))
            (empty (and (match-beginning 4) t))
            (declaration (string-match-p
                          "function[ \t\n]+\\'"
                          (substring src (max 0 (- (match-beginning 1) 12))
                                     (match-beginning 1)))))
        (setq start (match-end 0))
        (when (and (not declaration)
                   (gmacs-test-shell--invoker-p src functions callee))
          (cl-pushnew (cons command empty) out :test #'equal))))
    (nreverse out)))

(ert-deftest gmacs-test-shell-js-invoked-commands-exist ()
  "Every command gmacs.js invokes by name exists in the loaded package.
API.org 7.2: an invoke names a command, and an empty args array means
\"call it interactively\", so such a command must satisfy `commandp';
one invoked with arguments must at least be a function.  This covers the
8.8 gestures whose command the browser hard-codes, \"save-buffer\" and
\"gmacs-follow-link\": a gesture whose command does not exist answers
every click with an unknown-command error (TESTING.org 5)."
  (gmacs-test-require-api 'gmacs-protocol-handle)
  (let* ((src (gmacs-test-shell--js-source))
         (calls (gmacs-test-shell--literal-invocations
                 src (gmacs-test-shell--js-functions src)))
         (problems nil))
    (should (assoc "save-buffer" calls))
    (should (assoc "gmacs-follow-link" calls))
    (pcase-dolist (`(,command . ,empty) calls)
      (let ((symbol (intern-soft command)))
        (unless (if empty (commandp symbol) (fboundp symbol))
          (push (list command (if empty 'not-an-interactive-command
                                'not-a-function))
                problems))))
    (should-not (reverse problems))))

;;;; Command mapping (TESTING.org 5): the save gesture

(defun gmacs-test-shell--file-buffer (file text point)
  "Return a fresh buffer visiting FILE and holding TEXT, unsaved, at POINT."
  (let ((buffer (generate-new-buffer "gmacs-test-shell-save")))
    (with-current-buffer buffer
      (insert text)
      (goto-char point)
      (setq buffer-file-name file
            buffer-file-truename (abbreviate-file-name (file-truename file)))
      (set-buffer-modified-p t))
    buffer))

(defun gmacs-test-shell--kill (buffer)
  "Kill BUFFER without queries or file hooks."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (set-buffer-modified-p nil)
      (setq buffer-file-name nil))
    (let ((kill-buffer-hook nil) (kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun gmacs-test-shell--file-text (file)
  "Return FILE's contents, or nil when it does not exist."
  (and (file-exists-p file)
       (with-temp-buffer
         (insert-file-contents file)
         (buffer-string))))

(ert-deftest gmacs-test-shell-save-gesture-matches-save-buffer ()
  "The save button's message has the effect of running save-buffer.
The command the JS sends for #gmacs-save-button is run through
`gmacs-protocol-handle' on one buffer and called interactively on an
identical one; both files must hold the text, both buffers end up
unmodified with the same text and point, and no error is sent
\(TESTING.org 5, DESIGN.org D1).  Like gmacs.js, the invoke carries the
buffer's point as its pos."
  (gmacs-test-require-api 'gmacs-protocol-handle 'gmacs-server-token)
  (let* ((src (gmacs-test-shell--js-source))
         (call (car (gmacs-test-shell--gesture-commands
                     src (gmacs-test-shell--js-functions src)
                     "'gmacs-save-button'"))))
    (should (equal "save-buffer" call))
    (gmacs-test-with-server
      (let* ((dir (make-temp-file "gmacs-test-shell-" t))
             (file-a (expand-file-name "a.txt" dir))
             (file-b (expand-file-name "b.txt" dir))
             (text "Gmacs shell save test\nsecond line\n")
             (point 9)
             (a (gmacs-test-shell--file-buffer file-a text point))
             (b (gmacs-test-shell--file-buffer file-b text point))
             (client (list :ws nil :id "gmacs-test-shell" :buffer nil :model nil
                           :advanced :false :opened (float-time)))
             (sent nil)
             (before-save-hook nil) (after-save-hook nil)
             (write-file-functions nil) (make-backup-files nil)
             (create-lockfiles nil) (require-final-newline nil))
        (unwind-protect
            (cl-letf (((symbol-function 'gmacs-server-send)
                       (lambda (_client plist) (push plist sent) t)))
              (gmacs-test-call 'gmacs-protocol-handle client
                               (list :type "hello" :token (gmacs-test-server-token)
                                     :schemaVersion 1 :client "ert" :seq 1))
              (should (equal "ready" (plist-get (car (last sent)) :type)))
              (gmacs-test-call 'gmacs-protocol-handle client
                               (list :type "invoke" :command call :args (vector)
                                     :pos point :buffer (buffer-name a) :seq 2))
              (with-current-buffer b (call-interactively #'save-buffer))
              (should-not (seq-filter (lambda (m) (equal (plist-get m :type) "error"))
                                      sent))
              (should (equal text (gmacs-test-shell--file-text file-a)))
              (should (equal (gmacs-test-shell--file-text file-b)
                             (gmacs-test-shell--file-text file-a)))
              (should (equal (with-current-buffer b (buffer-string))
                             (with-current-buffer a (buffer-string))))
              (should (= point (with-current-buffer b (point))))
              (should (= (with-current-buffer b (point))
                         (with-current-buffer a (point))))
              (should-not (buffer-modified-p a))
              (should-not (buffer-modified-p b))
              (ignore-errors
                (gmacs-test-call 'gmacs-protocol-handle client
                                 (list :type "detach" :seq 3))))
          (gmacs-test-shell--kill a)
          (gmacs-test-shell--kill b)
          (delete-directory dir t))))))

;;;; Patch application order (API.org 7.4, elisp-side model only)

(ert-deftest gmacs-test-shell-apply-ops-removes-before-inserting-same-id ()
  "A remove and an insert of the same id: the insert wins, at its index.
Listed insert-first.  Mandated order removes r/p20, then inserts the new
r/p20 at index 2 of (p10 p30).  Applying in list order would leave two
r/p20 or none."
  (let* ((model (gmacs-test-shell--model
                 (gmacs-test-shell--line "r" 10 "a")
                 (gmacs-test-shell--line "r" 20 "b")
                 (gmacs-test-shell--line "r" 30 "c")))
         (result (gmacs-test-shell--apply
                  model
                  (list :op "insert" :id "r/p20" :parent "r" :index 2
                        :node (gmacs-test-shell--line "r" 20 "B!"))
                  (list :op "remove" :id "r/p20"))))
    (should (equal '("r/p10" "r/p30" "r/p20") (gmacs-test-shell--child-ids result)))
    (should (equal "B!" (gmacs-test-shell--text result "r/p20")))))

(ert-deftest gmacs-test-shell-apply-ops-insert-index-counts-after-removes ()
  "An insert's index is a position after every remove has been applied.
Listed insert-first on (p10 p20 p30): remove r/p10, then insert r/p15 at
1 gives (p20 p15 p30); list order would give (p15 p20 p30)."
  (let* ((model (gmacs-test-shell--model
                 (gmacs-test-shell--line "r" 10 "a")
                 (gmacs-test-shell--line "r" 20 "b")
                 (gmacs-test-shell--line "r" 30 "c")))
         (result (gmacs-test-shell--apply
                  model
                  (list :op "insert" :id "r/p15" :parent "r" :index 1
                        :node (gmacs-test-shell--line "r" 15 "new"))
                  (list :op "remove" :id "r/p10"))))
    (should (equal '("r/p20" "r/p15" "r/p30") (gmacs-test-shell--child-ids result)))))

(ert-deftest gmacs-test-shell-apply-ops-inserts-in-ascending-index ()
  "Inserts apply in ascending index, whatever order they are listed in.
Index 2 listed before index 1, into (p10 p30): ascending gives
\(p10 p15 p25 p30); list order would give (p10 p15 p30 p25)."
  (let* ((model (gmacs-test-shell--model
                 (gmacs-test-shell--line "r" 10 "a")
                 (gmacs-test-shell--line "r" 30 "c")))
         (result (gmacs-test-shell--apply
                  model
                  (list :op "insert" :id "r/p25" :parent "r" :index 2
                        :node (gmacs-test-shell--line "r" 25 "y"))
                  (list :op "insert" :id "r/p15" :parent "r" :index 1
                        :node (gmacs-test-shell--line "r" 15 "x")))))
    (should (equal '("r/p10" "r/p15" "r/p25" "r/p30")
                   (gmacs-test-shell--child-ids result)))))

(ert-deftest gmacs-test-shell-apply-ops-replace-wins-over-insert-into-it ()
  "An insert into a node replaced in the same patch is overwritten.
Replace applies last, so section r/intro ends up exactly the replacement
node: its children are the replacement's (p10 \"uno\") and the inserted
r/intro/p5 is gone.  Replace-first, the listed order, would keep p5."
  (let* ((model (gmacs-test-shell--model
                 (gmacs-test-shell--section
                  "Intro" 1 (gmacs-test-shell--line "r/intro" 10 "one"))))
         (replacement (gmacs-test-shell--section
                       "Intro" 1 (gmacs-test-shell--line "r/intro" 10 "uno")))
         (result (gmacs-test-shell--apply
                  model
                  (list :op "replace" :id "r/intro" :node replacement)
                  (list :op "insert" :id "r/intro/p5" :parent "r/intro" :index 0
                        :node (gmacs-test-shell--line "r/intro" 5 "zero")))))
    (should (equal '("r/intro/p10") (gmacs-test-shell--child-ids result "r/intro")))
    (should (equal "uno" (gmacs-test-shell--text result "r/intro/p10")))
    (should-not (gmacs-test-shell--find (plist-get result :view) "r/intro/p5"))))

(ert-deftest gmacs-test-shell-apply-ops-replace-after-insert-of-same-id ()
  "A replace of a node inserted in the same patch replaces the inserted node.
Listed replace-first.  Mandated order inserts r/p20 \"v1\", then replaces
it with \"v2\"; list order would find nothing to replace and keep \"v1\"."
  (let* ((model (gmacs-test-shell--model
                 (gmacs-test-shell--line "r" 10 "a")
                 (gmacs-test-shell--line "r" 30 "c")))
         (result (gmacs-test-shell--apply
                  model
                  (list :op "replace" :id "r/p20"
                        :node (gmacs-test-shell--line "r" 20 "v2"))
                  (list :op "insert" :id "r/p20" :parent "r" :index 1
                        :node (gmacs-test-shell--line "r" 20 "v1")))))
    (should (equal '("r/p10" "r/p20" "r/p30") (gmacs-test-shell--child-ids result)))
    (should (equal "v2" (gmacs-test-shell--text result "r/p20")))))

(ert-deftest gmacs-test-shell-apply-ops-returns-a-new-model ()
  "apply-ops returns a new model and leaves its argument untouched (7.4).
The protocol keeps each client's last model to diff against; mutating it
would corrupt the next patch."
  (let* ((model (gmacs-test-shell--model
                 (gmacs-test-shell--section
                  "Intro" 1 (gmacs-test-shell--line "r/intro" 10 "one"))
                 (gmacs-test-shell--line "r" 20 "b")))
         (before (copy-tree model t))
         (result (gmacs-test-shell--apply
                  model
                  (list :op "remove" :id "r/p20")
                  (list :op "insert" :id "r/intro/p5" :parent "r/intro" :index 0
                        :node (gmacs-test-shell--line "r/intro" 5 "zero"))
                  (list :op "replace" :id "r/intro/p10"
                        :node (gmacs-test-shell--line "r/intro" 10 "uno")))))
    (should (equal before model))
    (should (equal '("r/intro") (gmacs-test-shell--child-ids result)))
    (should (equal '("r/intro/p5" "r/intro/p10")
                   (gmacs-test-shell--child-ids result "r/intro")))
    (should (equal "uno" (gmacs-test-shell--text result "r/intro/p10")))
    (should (equal (plist-get before :buffer) (plist-get result :buffer)))))

(ert-deftest gmacs-test-shell-apply-ops-reproduces-the-diffed-model ()
  "Applying diff-models' ops to OLD, in the mandated order, yields NEW.
The producer of 7.4 ops and their elisp applier must agree: a removal,
two insertions at shifting indices and a text edit, at two depths."
  (gmacs-test-require-api 'gmacs-protocol-diff-models 'gmacs-protocol-apply-ops)
  (let* ((old (gmacs-test-shell--model
               (gmacs-test-shell--line "r" 10 "a")
               (gmacs-test-shell--section
                "Body" 15
                (gmacs-test-shell--line "r/body" 16 "one")
                (gmacs-test-shell--line "r/body" 18 "two"))
               (gmacs-test-shell--line "r" 30 "c")))
         (new (gmacs-test-shell--model
               (gmacs-test-shell--line "r" 5 "zero")
               (gmacs-test-shell--section
                "Body" 15
                (gmacs-test-shell--line "r/body" 16 "ONE")
                (gmacs-test-shell--line "r/body" 17 "one and a half")
                (gmacs-test-shell--line "r/body" 18 "two"))
               (gmacs-test-shell--line "r" 30 "c")
               (gmacs-test-shell--line "r" 40 "d")))
         (ops (gmacs-test-call 'gmacs-protocol-diff-models old new)))
    (should (vectorp ops))
    (should (equal (plist-get new :view)
                   (plist-get (gmacs-test-call 'gmacs-protocol-apply-ops old ops)
                              :view)))))

(provide 'gmacs-test-shell)

;;; gmacs-test-shell.el ends here
