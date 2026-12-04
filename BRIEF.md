# Gmacs — Crew Brief

Scope: **Gmacs only.** Nothing in this brief authorizes work on any other repo.

## The product

Gmacs is an Emacs package that takes daemon shell sessions and uses localhost to
render Emacs sessions as a User Friendly GUI. Different buffers get different UIs.
Org Mode might have tabs instead of asterisks; agent-shell or claude eat might have
chat UIs. This is local and entirely uses the tools enabled in Emacs — it only acts
as sort of makeup, or a GUI, over it. It should be customizable, file savable, and
more. It should be dynamic and limitless. It should embody every possible action
possible in Emacs.

## Settled (do not re-ask)

**Q1 — answered by the user.**

- **Publishable.** "Other people should be able to use the package." Stable adapter
  API, real package headers, docstrings.
- **"Limitless / dynamic" means procedural.** The system takes data and text from any
  non-hardcoded format and auto-formats it into a user-friendly UI. The baseline is a
  generic inference layer, not a dumb raw-text fallback.
- **On top of that, specific categories are hardcoded.** The user named three:
  - agent-shell, eat, and other AI tools → grouped as **AI Chats**
  - coding buffers → **code font + saving**
  - git / magit / version control → **charts**
- Note "group": these are *categories* of buffer, not one adapter per major mode.
  Category-level vs mode-level adapters is still an open fork — grill it.

## Mandated process

1. Grill the user first. Nothing is built before the design tree is complete and the
   user confirms shared understanding.
2. Three guardrail docs: a **Design Doc**, a **Testing Doc**, a **Verification Doc**.
3. One feature per git **worktree**.
4. **Fully tested before merge.**

## Open questions — ask ONE PER MESSAGE

Recommendations included; reword freely. The user responds well to a concrete
recommendation they can say "yes" to, and explicitly asked for one question at a time.

**Q2 — Source of truth.** Emacs holds all authoritative state; the browser holds none.
Every GUI click/drag/keystroke becomes a real Emacs command in the real buffer, then
the GUI re-renders from what Emacs reports. Kill the browser, lose nothing. Two
browsers show the same thing. Cost: no optimistic local editing — a GUI drag-to-reorder
of an Org subtree must become an actual `org-move-subtree-down` call.
→ Recommend yes. It is what keeps "makeup" honest.

**Q3 — Runtime.** Pure elisp server inside the daemon (HTTP for assets + WebSocket for
the live channel), no Node/Python/Go sidecar. Matches "entirely uses the tools enabled
in Emacs"; makes `M-x gmacs-start` the whole install story. Consequence to state
plainly: front-end build output must be committed as static files, since there is no
Node at runtime.
→ Recommend yes.

**Q4 — What crosses the wire.** (a) raw text + faces, browser renders terminal-style;
(b) elisp generates HTML server-side; (c) a structured JSON view model per buffer,
browser owns rendering.
→ Recommend (c). Only option that yields Org-as-tabs and chat-as-chat from one engine,
and its output is plain JSON you can assert on in tests with no browser in the loop.

**Q5 — The procedural formatter. This is the heart of the product.** How does it
actually work? What signals does it read to infer structure from an arbitrary buffer —
major mode, font-lock faces, text properties, overlays, outline/imenu structure,
regexp heuristics on raw text? And how do the hardcoded categories (AI Chats / Code /
VCS) register so they win over the procedural guess? Get the user concrete.
"Procedurally formats anything" is not yet a testable statement.

**Q6 — Security.** Bind strictly to `127.0.0.1`, reject non-loopback peers, require a
random per-session token in the URL handed out by `M-x gmacs-open`. No login, no TLS.
Add a command-filter hook defaulting to allow-all.
→ Recommend yes — this thing executes arbitrary elisp on request.

> **Live hazard, raise it when you reach Q6.** `~/.emacs.d/init.el` around lines
> 1069–1087 sets `httpd-host "0.0.0.0"` eagerly for org-roam-ui, commented "Force the
> server to listen to Tailscale/LAN". `simple-httpd` keeps `httpd-host` as a single
> **global** variable, so a Gmacs built on simple-httpd would silently inherit
> `0.0.0.0` and bind to every interface including Tailscale. Inert right now
> (`httpd-running-p` is nil, no TCP listener on the Emacs PID). Recommend Gmacs own
> its listener via `make-network-process` rather than share simple-httpd's globals,
> and that a test **fail the build** if the listener ever binds outside loopback.

**Q7 — Process mechanics.** Crew authors all three docs from the grilling output; the
user approves the docs before any elisp exists; then each crew session takes one
feature in one worktree and works only inside it; merge to main requires green tests +
Verification Doc checklist + the user's explicit go-ahead; crew never merges its own
work.
→ Recommend yes.

**Q8 — Where the GUI appears.** This Emacs is built `--with-xwidgets`, so
`xwidget-webkit-browse-url` works. (a) external browser at `localhost:PORT` — real
devtools, easy to test; (b) an xwidget-webkit buffer inside Emacs — composes with the
user's existing 4-pane layout, but macOS xwidget input handling is fiddly and devtools
are awkward; (c) both, same server and assets, two front doors.
→ Recommend (c), but build and test exclusively against (a), with xwidget as a thin
`M-x gmacs-open-here` convenience reusing the identical URL — droppable without
touching server code.

Blocked behind the above: worktree naming, the three docs' format and division of
labour, exact adapter contract shape, v1 category list, what "file savable" means on
disk, multi-daemon addressing.

## Verified environment facts — never ask the user these

- Emacs **31.1**, emacs-plus@31, Intel `x86_64-apple-darwin25.6.0`, Cocoa, built
  `--with-xwidgets`.
- Native JSON (`json-parse-string`), dynamic modules, `make-thread`, native-comp,
  `make-network-process` — all available.
- One daemon live: `server-name` = `"0"`, socket
  `/var/folders/j3/wstsykkj02d3mdz0zz0hl08m0000gn/T/emacs501/0`. No TCP listeners on it.
- `~/.local/bin/emacs-restart` drives daemons **0–5**, so multi-daemon is the intended
  steady state. "Which daemon does a given GUI show?" is a real design question.
- Config: vanilla `~/.emacs.d/init.el`, one 2200-line file, package.el + use-package,
  `use-package-always-ensure t`. No straight.el, no elpaca, no Doom/Spacemacs.
- init.el ~253–400 builds a 4-pane "restart layout": org-roam node, an `eat` pane
  running `claude`, a Hermes agent-shell, a Claude agent-shell. Buffers are
  daemon-numbered via `my/agent-shell-buffer-name`.
- **Already installed — zero new deps for the server:** `websocket` 20260301.157,
  `simple-httpd` 20260904.1925.
- **Adapter targets, installed and loaded:** `eat` 0.9.4, `agent-shell` 0.75.2,
  `acp` 0.14.3, `shell-maker` 0.97.2, `org` 9.8.7 (built-in), `magit`.
  `jsonrpc` is built-in and already loaded. `vterm` installed, not loaded.
- **Absent:** web-server, elnode, emacs-web-server, lsp-mode.
- Repo: `/Volumes/NAS/source/web/Gmacs`, remote
  `github.com/johnliumesa-sudo/Gmacs`, `push.autoSetupRemote = true`. Zero commits,
  no branches, no source files.
- git 2.50.1, `git worktree` available. `gh` 2.103.3 on PATH, wired as credential helper.

## House rules

- Always `emacsclient`, never `emacs`.
- **Worktrees:** branch `feat/<name>` checks out to a flat sibling dir on **local**
  disk — `~/Gmacs-wt/<slug>` — never beside the repo on the NAS. Prune registrations
  when a feature lands; the Verification Doc owns teardown as well as tests.
- **Tests:** plain **ERT**, no build tool. `eask`, `cask`, `eldev`, `makem.sh` and
  `buttercup` are all absent from this machine and must not be introduced. Follow the
  existing in-house runner pattern: a `test/run-tests.el` that **returns a summary
  string rather than exiting**, driven by
  `emacsclient --eval '(progn (load ".../run-tests.el" nil t) (gmacs-run-tests))'`.
  (Reference implementation to copy the shape from:
  `/Volumes/NAS/para/01-projects/school-26-27/schoology_sync/test/`.)
- **Package layout:** `gmacs.el` entry point plus `gmacs-core.el`, `gmacs-server.el`,
  etc. Full `;;; Commentary:` / `;;; Code:` headers, `Package-Requires`,
  `-*- lexical-binding: t; -*-`.
- **Docs in Org, not Markdown** — matches the user's existing package. (This brief is
  Markdown only because it is scaffolding, not a deliverable.)

## Standing orders

1. **One question per message.** The user asked for this explicitly.
2. Grill properly — push back on vagueness, make the user defend scope, surface costs
   before they agree to them. "Procedurally formats anything" and "every possible
   action in Emacs" both still need to become testable statements.
3. When the frontier is empty, **do not start coding.** Write the three docs and get
   them approved first.
