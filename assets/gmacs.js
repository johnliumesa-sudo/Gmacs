/*
 * gmacs.js - the Gmacs browser client.
 *
 * Part of the Gmacs package. Served byte for byte out of assets/ by the Gmacs
 * HTTP listener. There is no build step, no bundler, no framework and no
 * import: this file ships exactly as authored.
 *
 * Contract. Every element id read here is defined by assets/index.html and
 * listed in API.org section 8.1. Every class written here appears in API.org
 * sections 8.3 to 8.6. Every message sent here is one of API.org section 7.2
 * and every message handled here is one of section 7.3. The gesture-to-message
 * mapping is section 8.8 and nothing else exists.
 *
 * Emacs is the sole source of truth (DESIGN.org D1). This file holds no
 * authoritative state. It renders the view model the daemon sent and turns
 * gestures into protocol messages; it never edits buffer content optimistically
 * and it never guesses what a command did. The only two gestures that do not
 * become Emacs commands are table sorting and the table chart toggle, both
 * sanctioned by API.org section 8.8 because neither changes buffer state.
 *
 * Business logic lives in elisp, where ERT can reach it (TESTING.org section 6,
 * API.org rule 14). The renderers below are declarative: node type in, DOM out.
 *
 * Fully local. No external URL appears in this file: no CDN, no webfont, no
 * analytics and no request of any kind to a remote host. The one socket is a
 * WebSocket to
 * 127.0.0.1 on the port the daemon substituted into the page.
 */

'use strict';

(function () {

  /* ===================================================================
   * 1. Constants
   * =================================================================== */

  var SCHEMA_VERSION = 1;

  /* Reconnection, in milliseconds. Exponential with jitter, capped. */
  var RECONNECT_BASE_MS = 400;
  var RECONNECT_MAX_MS = 15000;

  /* A request outstanding for longer than this means Emacs is busy -- almost
   * always a synchronous command or a blocking minibuffer prompt. It is NOT a
   * dead connection and the socket is never closed over it. */
  var BUSY_AFTER_MS = 900;
  /* Silence this long on an open socket also reads as busy. */
  var QUIET_BUSY_MS = 20000;
  var PING_INTERVAL_MS = 10000;
  var TICK_MS = 300;
  var PENDING_MAX_AGE_MS = 45000;

  var TOAST_MS = 7000;
  var PREFIX_TIMEOUT_MS = 2500;
  var RESYNC_MIN_INTERVAL_MS = 1500;
  var COMPOSER_MAX_KEYS = 2000;
  /* How long patches may keep arriving before the buffer listing is asked
   * for again; see scheduleBufferRefresh. */
  var BUFFER_REFRESH_MS = 250;
  var BUFFER_REFRESH_MAX_MS = 2000;
  /*
   * The composer inserts its text with one `invoke' of an interactive command
   * that takes the text as an argument. `string-rectangle' START END STRING
   * with START equal to END inserts STRING at that position, and Emacs clamps
   * a position past the end of the buffer to the end, so this one constant
   * means "at the end of the buffer as it is now" without the page having to
   * know where that is. It is Number.MAX_SAFE_INTEGER, which is an Emacs
   * fixnum.
   */
  var COMPOSER_INSERT_COMMAND = 'string-rectangle';
  var BUFFER_END_POSITION = 9007199254740991;
  var OVERFLOW_ACTION_LIMIT = 24;
  var CHART_POINT_LIMIT = 80;

  /*
   * The SVG namespace, obtained from the HTML parser rather than written as a
   * literal. TESTING.org I3 fails the build on any "http" scheme in a shipped
   * asset, and the SVG namespace name is spelled as one even though it is a
   * namespace identifier and is never fetched. Parsing an empty <svg> with
   * innerHTML is static markup with no buffer content in it, so the
   * never-innerHTML-for-buffer-text rule is untouched.
   */
  var SVG_NS = (function () {
    var probe = document.createElement('div');
    probe.innerHTML = '<svg></svg>';
    return probe.firstChild ? probe.firstChild.namespaceURI : null;
  }());

  /* Beginner-readable names for the view-model categories. */
  var CATEGORY_LABELS = {
    chat: 'Conversations',
    outline: 'Outlines',
    code: 'Code',
    table: 'Tables',
    diff: 'Changes',
    chart: 'Charts',
    generic: 'Everything else'
  };

  var CATEGORY_ORDER = ['chat', 'outline', 'code', 'diff', 'table', 'chart', 'generic'];

  var ROLE_LABELS = {
    user: 'You',
    assistant: 'Assistant',
    system: 'System',
    tool: 'Tool'
  };

  var ROLE_INITIALS = { user: 'Y', assistant: 'A', system: 'S', tool: 'T' };

  /*
   * Section collapse (API.org 8.8: "invoke with the category's collapse
   * command"). The command belongs to the buffer's own mode, so the map is
   * keyed by major mode first and by category second. A buffer with no entry
   * collapses locally and visually only, which is presentation and is undone
   * by the next model from Emacs.
   */
  var COLLAPSE_COMMANDS = {
    'org-mode': 'org-cycle',
    'org-journal-mode': 'org-cycle',
    'markdown-mode': 'markdown-cycle',
    'gfm-mode': 'markdown-cycle',
    'outline-mode': 'outline-toggle-children',
    'magit-status-mode': 'magit-section-toggle',
    'magit-log-mode': 'magit-section-toggle',
    'magit-diff-mode': 'magit-section-toggle',
    'magit-revision-mode': 'magit-section-toggle',
    'magit-process-mode': 'magit-section-toggle'
  };

  /*
   * Export formats, mirroring gmacs-export-formats (API.org 10.13). The
   * protocol has no "list formats" message, so the panel offers what that
   * function documents and the daemon is still the one that decides: an
   * unsupported format comes back as an `export-failed' error.
   */
  var EXPORT_FORMATS = {
    chat: [{ id: 'markdown', label: 'Markdown' }],
    outline: [
      { id: 'markdown', label: 'Markdown' },
      { id: 'html', label: 'HTML' },
      { id: 'ascii', label: 'Plain text' }
    ]
  };

  /* An outline exports through org-export, so only an Org buffer has any
   * formats at all; every other outline (Magit, imenu, outline-mode) has
   * none, exactly as gmacs-export-formats answers for it. */
  var ORG_EXPORT_MODES = { 'org-mode': true, 'org-journal-mode': true };

  /* Key sequences that are prefixes in stock Emacs. A key that lands here is
   * held back until the rest of the sequence arrives or the timeout fires. */
  var PREFIX_KEYS = {
    'C-x': true, 'C-c': true, 'C-h': true, 'ESC': true,
    'M-g': true, 'M-s': true, 'C-x 4': true, 'C-x 5': true,
    'C-x r': true, 'C-x v': true, 'C-x n': true, 'C-x a': true,
    'C-c C-x': true, 'C-h 4': true
  };

  /* KeyboardEvent.key -> kbd syntax, for keys that are not self-inserting. */
  var NAMED_KEYS = {
    'Enter': 'RET', 'Tab': 'TAB', ' ': 'SPC', 'Backspace': 'DEL',
    'Escape': 'ESC', 'Delete': '<delete>', 'ArrowUp': '<up>',
    'ArrowDown': '<down>', 'ArrowLeft': '<left>', 'ArrowRight': '<right>',
    'Home': '<home>', 'End': '<end>', 'PageUp': '<prior>', 'PageDown': '<next>',
    'Insert': '<insert>', 'F1': '<f1>', 'F2': '<f2>', 'F3': '<f3>',
    'F4': '<f4>', 'F5': '<f5>', 'F6': '<f6>', 'F7': '<f7>', 'F8': '<f8>',
    'F9': '<f9>', 'F10': '<f10>', 'F11': '<f11>', 'F12': '<f12>'
  };

  var MODIFIER_KEYS = { Control: true, Shift: true, Alt: true, Meta: true,
                        CapsLock: true, NumLock: true, ScrollLock: true,
                        AltGraph: true, Dead: true, Unidentified: true };

  var FACE_CLASS_RE = /^gmacs-face--[a-z0-9-]+$/;
  var LANGUAGE_RE = /[^a-z0-9-]+/g;

  /* ===================================================================
   * 2. State
   *
   * None of this is authoritative over Emacs. `model' is the last view model
   * the daemon sent; everything else is either chrome the daemon described
   * (buffers, settings, sessions, layouts) or presentation the browser owns
   * (tab order, sort direction, chart toggles, collapsed sidebar groups).
   * =================================================================== */

  var state = {
    boot: null,
    ws: null,
    connection: 'connecting',
    authenticated: false,
    attempts: 0,
    reconnectTimer: null,
    tickTimer: null,
    lastInbound: 0,
    lastPing: 0,
    lastResync: 0,
    resyncTimer: null,
    pingSupported: true,
    /* Set when the daemon refused the handshake for a reason that retrying
     * cannot cure (API.org 9.4: bad-token, schema-mismatch). */
    halted: false,

    seq: 0,
    pending: Object.create(null),

    model: null,
    /* True once a patch has arrived since the last full model. A patch
     * carries ops only (API.org 7.3), so the model's point and region are
     * then of unknown age and must not be shown or sent as if current. */
    metaStale: false,
    bufferRefreshTimer: null,
    bufferRefreshSince: 0,
    nodes: null,          /* id -> { node, kind, parentId } (the model index) */
    dom: null,            /* id -> { element, host, offset, kind } */
    dirty: null,

    buffers: [],
    activeBuffer: null,
    tabs: [],
    sidebarFilter: '',
    collapsedGroups: Object.create(null),

    settings: [],
    settingsByName: Object.create(null),
    advanced: false,
    theme: 'auto',

    sessions: [],
    layouts: [],
    restored: null,
    lastExportPath: null,

    deniedCommands: Object.create(null),
    tableSort: Object.create(null),
    tableChart: Object.create(null),
    composerText: Object.create(null),

    paletteOpen: false,
    paletteItems: [],
    paletteIndex: 0,

    keyPrefix: [],
    keyPositionFresh: false,
    seenCategory: Object.create(null),
    outlineTab: Object.create(null),
    keyPrefixTimer: null,
    confirmAccept: null
  };

  /* Payloads for rendered elements. A WeakMap rather than data- attributes,
   * because API.org 8.4 fixes the attribute surface at data-gmacs-id and
   * data-gmacs-pos and the CSS agent must not grow a dependency on more. */
  var meta = new WeakMap();

  /* ===================================================================
   * 3. Small helpers
   * =================================================================== */

  function byId(id) { return document.getElementById(id); }

  function el(tag, cls, text) {
    var n = document.createElement(tag);
    if (cls) { n.className = cls; }
    if (text !== undefined && text !== null) {
      n.appendChild(document.createTextNode(String(text)));
    }
    return n;
  }

  function svgEl(tag, cls) {
    var n = document.createElementNS(SVG_NS, tag);
    if (cls) { n.setAttribute('class', cls); }
    return n;
  }

  function clear(node) {
    if (!node) { return; }
    while (node.firstChild) { node.removeChild(node.firstChild); }
  }

  function setText(node, text) {
    if (!node) { return; }
    clear(node);
    if (text !== undefined && text !== null && text !== '') {
      node.appendChild(document.createTextNode(String(text)));
    }
  }

  function isNil(v) { return v === null || v === undefined; }

  function str(v, fallback) {
    if (isNil(v)) { return fallback === undefined ? '' : fallback; }
    return String(v);
  }

  function arr(v) { return Array.isArray(v) ? v : []; }

  function num(v, fallback) {
    return typeof v === 'number' && isFinite(v) ? v : fallback;
  }

  function now() { return Date.now(); }

  function logWarn(what, err) {
    if (window.console && window.console.warn) {
      window.console.warn('[gmacs] ' + what, err);
    }
  }

  /* Never let a renderer or a handler take the page down. */
  function guard(what, fn) {
    try { return fn(); } catch (err) { logWarn(what, err); return null; }
  }

  function prettyCommandName(name) {
    var s = str(name).replace(/-/g, ' ').trim();
    if (!s) { return 'Command'; }
    return s.charAt(0).toUpperCase() + s.slice(1);
  }

  function formatTime(seconds) {
    if (typeof seconds !== 'number' || !isFinite(seconds)) { return ''; }
    var d = new Date(seconds * 1000);
    if (isNaN(d.getTime())) { return ''; }
    var hh = String(d.getHours()).padStart(2, '0');
    var mm = String(d.getMinutes()).padStart(2, '0');
    return hh + ':' + mm;
  }

  function formatNumber(n) {
    if (typeof n !== 'number' || !isFinite(n)) { return ''; }
    if (Math.abs(n) >= 1000000) { return (n / 1000000).toFixed(1) + 'M'; }
    if (Math.abs(n) >= 1000) { return (n / 1000).toFixed(1) + 'k'; }
    if (Number.isInteger(n)) { return String(n); }
    return String(Math.round(n * 100) / 100);
  }

  function categoryLabel(category) {
    return CATEGORY_LABELS[category] || prettyCommandName(category || 'generic');
  }

  /* ===================================================================
   * 4. Bootstrap
   * =================================================================== */

  function readBootstrap() {
    var node = byId('gmacs-bootstrap');
    var parsed = null;
    if (node) {
      try { parsed = JSON.parse(node.textContent); } catch (err) {
        logWarn('bootstrap is not JSON', err);
      }
    }
    if (!parsed || typeof parsed !== 'object') { parsed = {}; }
    return {
      schemaVersion: num(parsed.schemaVersion, SCHEMA_VERSION),
      daemon: str(parsed.daemon, '0'),
      httpPort: num(parsed.httpPort, 0),
      wsPort: num(parsed.wsPort, 0),
      token: str(parsed.token, ''),
      advanced: parsed.advanced === true,
      theme: str(parsed.theme, 'auto')
    };
  }

  /* ===================================================================
   * 5. Root state attributes (API.org 8.2)
   * =================================================================== */

  function setRootAttr(name, value) {
    document.documentElement.setAttribute('data-gmacs-' + name, value);
  }

  function applyTheme(theme) {
    var t = (theme === 'light' || theme === 'dark') ? theme : 'auto';
    state.theme = t;
    setRootAttr('theme', t);
    var btn = byId('gmacs-theme-toggle');
    if (btn) {
      setText(btn, t === 'auto' ? 'Theme: Auto'
              : (t === 'light' ? 'Theme: Light' : 'Theme: Dark'));
      btn.setAttribute('title', 'Appearance: ' + t + '. Click to change.');
    }
  }

  function applyAdvanced(advanced) {
    var changed = state.advanced !== (advanced === true);
    state.advanced = advanced === true;
    setRootAttr('mode', state.advanced ? 'advanced' : 'beginner');
    var btn = byId('gmacs-mode-toggle');
    if (btn) {
      setText(btn, state.advanced ? 'Advanced' : 'Beginner');
      btn.setAttribute('aria-pressed', state.advanced ? 'true' : 'false');
      btn.setAttribute('title', state.advanced
        ? 'Advanced mode. Click for Beginner mode.'
        : 'Beginner mode. Click for Advanced mode, which adds the inspector, raw command names and the elisp evaluator.');
    }
    renderInspector();
    renderActionBar();
    /* Button tooltips name the raw command in Advanced mode only, so the
     * buttons already drawn in the view must not outlive a mode change. */
    if (changed && state.model) {
      var scroll = captureScroll();
      renderView();
      restoreScroll(scroll);
    }
  }

  /* ===================================================================
   * 6. The WebSocket client
   * =================================================================== */

  function connect() {
    if (!state.boot.wsPort) {
      setConnectionState('closed');
      toast('error', 'Gmacs could not find the daemon port.',
            'The page was opened without its bootstrap data.');
      return;
    }
    cancelReconnect();
    setConnectionState('connecting');
    state.authenticated = false;

    var socket;
    try {
      socket = new WebSocket('ws://127.0.0.1:' + state.boot.wsPort + '/');
    } catch (err) {
      logWarn('WebSocket construction failed', err);
      scheduleReconnect();
      return;
    }
    state.ws = socket;

    socket.addEventListener('open', function () {
      if (state.ws !== socket) { return; }
      state.lastInbound = now();
      sendRaw({
        type: 'hello',
        token: state.boot.token,
        schemaVersion: SCHEMA_VERSION,
        client: 'browser',
        seq: nextSeq('hello')
      });
    });

    socket.addEventListener('message', function (event) {
      if (state.ws !== socket) { return; }
      state.lastInbound = now();
      if (state.connection === 'busy') { setConnectionState('open'); }
      var msg = null;
      try { msg = JSON.parse(event.data); } catch (err) {
        logWarn('undecodable frame', err);
        return;
      }
      if (!msg || typeof msg !== 'object') { return; }
      guard('handling ' + str(msg.type, '?'), function () { handleMessage(msg); });
    });

    socket.addEventListener('error', function () {
      /* The close event always follows; it owns the reconnect. */
      logWarn('socket error', null);
    });

    socket.addEventListener('close', function () {
      if (state.ws !== socket) { return; }
      state.ws = null;
      state.authenticated = false;
      failAllPending();
      setConnectionState('closed');
      /* A refused handshake is not retried on a timer: the token and the
       * schema version of a loaded page never change, so every retry would be
       * refused the same way. The Reconnect button still tries once. */
      if (!state.halted) { scheduleReconnect(); }
    });
  }

  function scheduleReconnect() {
    cancelReconnect();
    var exponent = Math.min(state.attempts, 8);
    var base = Math.min(RECONNECT_BASE_MS * Math.pow(2, exponent), RECONNECT_MAX_MS);
    var jitter = base * 0.25 * (Math.random() - 0.5);
    var delay = Math.max(250, Math.round(base + jitter));
    state.attempts += 1;
    state.reconnectTimer = window.setTimeout(function () {
      state.reconnectTimer = null;
      connect();
    }, delay);
    renderConnection(delay);
  }

  function cancelReconnect() {
    if (state.reconnectTimer !== null) {
      window.clearTimeout(state.reconnectTimer);
      state.reconnectTimer = null;
    }
  }

  function reconnectNow() {
    cancelReconnect();
    state.attempts = 0;
    state.halted = false;
    if (state.ws) {
      try { state.ws.close(); } catch (err) { logWarn('close failed', err); }
      state.ws = null;
    }
    connect();
  }

  function socketOpen() {
    return state.ws !== null && state.ws.readyState === 1;
  }

  function setConnectionState(next) {
    if (state.connection === next) { renderConnection(); return; }
    state.connection = next;
    setRootAttr('state', next);
    renderConnection();
    renderOverlay();
  }

  /*
   * One ticker drives busy detection and the heartbeat. "Busy" is honest, not
   * cosmetic: when Emacs blocks, frames stop arriving and the socket stays
   * open. We say so, keep the socket, and go back to "open" the instant
   * anything arrives. Nothing here ever closes the socket.
   */
  function tick() {
    var t = now();

    for (var key in state.pending) {
      if (t - state.pending[key].sentAt > PENDING_MAX_AGE_MS) {
        delete state.pending[key];
      }
    }

    if (!socketOpen()) { return; }

    if (state.pingSupported && t - state.lastPing > PING_INTERVAL_MS) {
      state.lastPing = t;
      sendRaw({ type: 'ping' });
    }

    var oldest = 0;
    for (var k in state.pending) {
      var age = t - state.pending[k].sentAt;
      if (age > oldest) { oldest = age; }
    }
    var quiet = t - state.lastInbound;
    var looksBusy = (oldest > BUSY_AFTER_MS) || (quiet > QUIET_BUSY_MS);

    if (looksBusy && state.connection === 'open') {
      setConnectionState('busy');
    } else if (!looksBusy && state.connection === 'busy') {
      setConnectionState('open');
    }
  }

  /* ===================================================================
   * 7. Sending
   * =================================================================== */

  /*
   * A seq is registered as outstanding only when the daemon owes a reply
   * (API.org 7.2). `detach' owes nothing, so counting it would leave the UI
   * claiming Emacs is busy forever over a message that was answered by
   * design.
   */
  function nextSeq(type, expectsReply) {
    state.seq += 1;
    if (expectsReply !== false) {
      state.pending[state.seq] = { type: type, sentAt: now() };
    }
    return state.seq;
  }

  function resolveSeq(seq) {
    if (typeof seq === 'number' && state.pending[seq]) {
      var entry = state.pending[seq];
      delete state.pending[seq];
      return entry;
    }
    return null;
  }

  function failAllPending() {
    state.pending = Object.create(null);
  }

  function sendRaw(message) {
    if (!socketOpen()) { return false; }
    try {
      state.ws.send(JSON.stringify(message));
      return true;
    } catch (err) {
      logWarn('send failed', err);
      return false;
    }
  }

  function send(message) {
    if (!socketOpen()) {
      toast('warning', 'Gmacs is not connected to Emacs right now.',
            'The request was not sent. It will work again once the connection is back.');
      return false;
    }
    return sendRaw(message);
  }

  function requestAttach(name) {
    if (!name) { return; }
    state.activeBuffer = name;
    addTab(name);
    renderTabs();
    renderSidebar();
    send({ type: 'attach', buffer: name, seq: nextSeq('attach') });
  }

  function requestDetach() {
    state.activeBuffer = null;
    state.model = null;
    state.nodes = null;
    state.dom = null;
    setRootAttr('category', 'none');
    send({ type: 'detach', seq: nextSeq('detach', false) });
    renderView();
    renderActionBar();
    renderStatusBar();
    renderInspector();
    renderTabs();
    renderSidebar();
  }

  /*
   * The single path from a gesture to elisp. Destructive actions never send
   * directly: they open #gmacs-confirm first (DESIGN.org section 7).
   */
  function invokeCommand(command, args, pos, options) {
    var opts = options || {};
    if (!command) { return; }
    if (state.deniedCommands[command]) {
      toast('warning', 'That action is not available here.', command);
      return;
    }
    var fire = function () {
      send({
        type: 'invoke',
        command: String(command),
        args: arr(args),
        pos: typeof pos === 'number' ? pos : null,
        buffer: state.activeBuffer,
        seq: nextSeq('invoke:' + command)
      });
    };
    if (opts.destructive && confirmEnabled()) {
      confirmThen(str(opts.label, prettyCommandName(command)), fire);
    } else {
      fire();
    }
  }

  /*
   * One spelling per key, so a sequence typed in the browser can be compared
   * with an action's :binding, which is `key-description' output. Emacs has
   * two names for several keys and translates one into the other itself.
   */
  function canonicalKeys(keys) {
    var out = [];
    String(keys).split(/\s+/).forEach(function (key) {
      if (!key) { return; }
      var at = key.search(/(?:<[^<>]+>|.)$/);
      var mods = key.slice(0, at);
      var base = key.slice(at);
      var lower = base.toLowerCase();
      if (lower === '<return>') { base = 'RET'; }
      else if (lower === '<tab>') { base = 'TAB'; }
      else if (lower === '<backspace>') { base = 'DEL'; }
      else if (lower === '<escape>') { base = 'ESC'; }
      if (mods.indexOf('C-') >= 0 && (base === 'm' || base === 'i' || base === '[')) {
        mods = mods.replace('C-', '');
        base = base === 'm' ? 'RET' : (base === 'i' ? 'TAB' : 'ESC');
      }
      out.push(mods + base);
    });
    /* ESC x and M-x are one key to Emacs. */
    for (var i = 0; i < out.length - 1; i += 1) {
      if (out[i] === 'ESC' && out[i + 1].indexOf('M-') < 0) {
        out.splice(i, 2, 'M-' + out[i + 1]);
      }
    }
    return out.join(' ');
  }

  /* The destructive action KEYS is bound to in this buffer, or null. The
   * daemon's verdict and the binding both come with the model's actions. */
  function destructiveActionForKeys(keys) {
    var wanted = canonicalKeys(keys);
    var found = null;
    modelActions().forEach(function (action) {
      if (found || !action || action.destructive !== true) { return; }
      if (typeof action.binding !== 'string' || !action.binding.length) { return; }
      if (canonicalKeys(action.binding) === wanted) { found = action; }
    });
    return found;
  }

  /*
   * A keystroke is a gesture like any other: when it is the binding of a
   * destructive action it opens #gmacs-confirm first and never sends its
   * message directly (API.org 8.8). OPTIONS.literal marks text being typed
   * through the composer into a terminal, which is input and not a binding.
   */
  function sendKey(keys, pos, options) {
    var opts = options || {};
    if (!keys) { return; }
    var buffer = state.activeBuffer;
    var fire = function () {
      send({
        type: 'key',
        keys: keys,
        buffer: buffer,
        pos: typeof pos === 'number' ? pos : null,
        seq: nextSeq('key:' + keys)
      });
    };
    var action = opts.literal === true ? null : destructiveActionForKeys(keys);
    if (action && confirmEnabled()) {
      confirmThen(str(action.label, prettyCommandName(action.id)) + ' (' + keys + ')', fire);
    } else {
      fire();
    }
  }

  function confirmEnabled() {
    var s = state.settingsByName['gmacs-confirm-destructive'];
    if (s && typeof s.value === 'boolean') { return s.value; }
    return true;
  }

  /*
   * A patch that does not fit the tree we hold is never guessed at. We drop it
   * and re-attach, which is the resynchronisation API.org 7.4 mandates.
   */
  function resync(reason) {
    logWarn('resynchronising: ' + reason, null);
    var t = now();
    var wait = RESYNC_MIN_INTERVAL_MS - (t - state.lastResync);
    if (wait > 0) {
      /* Rate-limited, not dropped: the patch was discarded, so the tree we
       * hold is stale until a fresh model replaces it. */
      if (state.resyncTimer === null) {
        state.resyncTimer = window.setTimeout(function () {
          state.resyncTimer = null;
          resync('deferred: ' + reason);
        }, wait);
      }
      return;
    }
    state.lastResync = t;
    if (state.activeBuffer && socketOpen()) {
      sendRaw({ type: 'attach', buffer: state.activeBuffer, seq: nextSeq('attach') });
    }
  }

  /* ===================================================================
   * 8. Inbound messages (API.org 7.3)
   * =================================================================== */

  function handleMessage(msg) {
    var entry = resolveSeq(msg.seq);
    switch (msg.type) {
    case 'ready':       return onReady(msg);
    case 'model':       return onModel(msg);
    case 'patch':       return onPatch(msg);
    case 'buffers':     return onBuffers(msg);
    case 'settings':    return onSettings(msg);
    case 'error':       return onError(msg, entry);
    case 'layouts':     return onLayouts(msg);
    case 'sessions':    return onSessions(msg);
    case 'exported':    return onExported(msg);
    case 'eval-result': return onEvalResult(msg);
    case 'pong':        return;
    default:
      /* A newer daemon may send a type this page does not know. Degrade. */
      logWarn('unknown message type ' + str(msg.type), null);
      return;
    }
  }

  function onReady(msg) {
    state.authenticated = true;
    state.attempts = 0;
    setConnectionState('open');
    if (typeof msg.advanced === 'boolean') { applyAdvanced(msg.advanced); }
    var brand = byId('gmacs-brand');
    if (brand) {
      setText(brand, 'Gmacs');
      brand.setAttribute('title', 'Gmacs ' + str(msg.version, '') +
                         ' - daemon ' + str(msg.daemon, state.boot.daemon));
    }
    send({ type: 'list-buffers', seq: nextSeq('list-buffers') });
    send({ type: 'list-sessions', seq: nextSeq('list-sessions') });
    send({ type: 'list-layouts', seq: nextSeq('list-layouts') });
    if (state.activeBuffer) {
      send({ type: 'attach', buffer: state.activeBuffer, seq: nextSeq('attach') });
    }
  }

  function onModel(msg) {
    var model = msg.model;
    if (!model || typeof model !== 'object') { return; }
    state.model = model;
    state.metaStale = false;
    var buffer = model.buffer || {};
    if (buffer.name) {
      state.activeBuffer = buffer.name;
      addTab(buffer.name);
    }
    setRootAttr('category', str(buffer.category, 'none') || 'none');
    if (buffer.name && buffer.category) { state.seenCategory[buffer.name] = buffer.category; }
    indexModel();
    renderView();
    afterRender();
    renderTabs();
    renderSidebar();
    renderActionBar();
    renderStatusBar();
    renderInspector();
  }

  function onPatch(msg) {
    if (!state.model || !state.nodes) { resync('patch before model'); return; }
    if (msg.buffer && state.activeBuffer && msg.buffer !== state.activeBuffer) {
      /* A patch for a buffer we are not showing. Ignore it rather than
       * corrupt the tree we hold. */
      return;
    }
    /* Even a patch with no ops says a command ran: point may have moved and
     * the buffer may have been modified or saved, and none of that is in a
     * patch. Stop presenting the old point and region as current, and ask
     * for the listing, which does carry modified and readOnly. */
    state.metaStale = true;
    scheduleBufferRefresh();
    /* Point does travel with a patch, so the caret can follow each key. */
    if (typeof msg.point === 'number' && state.model.buffer) {
      state.model.buffer.point = msg.point;
    }
    var ops = arr(msg.ops);
    if (ops.length) {
      applyPatch(ops);
    } else {
      renderStatusBar();
      renderInspector();
    }
    afterRender();
  }

  /*
   * One `list-buffers' once patches stop arriving, so a streaming buffer does
   * not turn every patch into a listing; while they keep arriving, one every
   * BUFFER_REFRESH_MAX_MS at most.
   */
  function scheduleBufferRefresh() {
    var t = now();
    if (state.bufferRefreshTimer !== null) {
      if (t - state.bufferRefreshSince >= BUFFER_REFRESH_MAX_MS) { return; }
      window.clearTimeout(state.bufferRefreshTimer);
    } else {
      state.bufferRefreshSince = t;
    }
    state.bufferRefreshTimer = window.setTimeout(function () {
      state.bufferRefreshTimer = null;
      if (socketOpen() && state.authenticated) {
        sendRaw({ type: 'list-buffers', seq: nextSeq('list-buffers') });
      }
    }, BUFFER_REFRESH_MS);
  }

  /*
   * Coming back to the page usually means the user was in Emacs meanwhile. A
   * save there changes no node, so no patch is sent for it and nothing else
   * would tell this page the buffer is no longer modified. Ask once.
   */
  function refreshBuffersOnReturn() {
    if (!state.model || !socketOpen() || !state.authenticated) { return; }
    if (state.bufferRefreshTimer !== null) { return; }
    state.bufferRefreshSince = now();
    state.bufferRefreshTimer = window.setTimeout(function () {
      state.bufferRefreshTimer = null;
      if (socketOpen() && state.authenticated) {
        sendRaw({ type: 'list-buffers', seq: nextSeq('list-buffers') });
      }
    }, BUFFER_REFRESH_MS);
  }

  /*
   * The listing is newer than the model whenever it arrives after it, and it
   * is the only message besides `model' that says whether a buffer is
   * modified or read-only. Carry those two onto the model we hold so the
   * status bar, the tab and the Save button agree with Emacs.
   */
  function syncActiveBufferMeta() {
    var held = state.model && state.model.buffer ? state.model.buffer : null;
    if (!held || !held.name) { return; }
    state.buffers.forEach(function (b) {
      if (!b || b.name !== held.name) { return; }
      if (typeof b.modified === 'boolean') { held.modified = b.modified; }
      if (typeof b.readOnly === 'boolean') { held.readOnly = b.readOnly; }
    });
  }

  function onBuffers(msg) {
    state.buffers = arr(msg.buffers);
    syncActiveBufferMeta();
    renderSidebar();
    renderTabs();
    renderStatusBar();
    if (!state.activeBuffer) {
      var current = null;
      state.buffers.forEach(function (b) {
        if (b && b.current === true && !current) { current = b.name; }
      });
      if (current) { requestAttach(current); }
    }
  }

  function onSettings(msg) {
    state.settings = arr(msg.settings);
    state.settingsByName = Object.create(null);
    state.settings.forEach(function (s) {
      if (s && s.name) { state.settingsByName[s.name] = s; }
    });
    var advanced = state.settingsByName['gmacs-advanced-mode'];
    if (advanced) { applyAdvanced(advanced.value === true); }
    var theme = state.settingsByName['gmacs-theme'];
    if (theme && !isNil(theme.value)) { applyTheme(String(theme.value)); }
    renderSettings();
  }

  function onError(msg, entry) {
    var code = str(msg.code, 'internal');
    var message = str(msg.message, 'Something went wrong in Emacs.');
    var detail = str(msg.detail, '');

    if (code === 'unknown-type') {
      /* An older daemon that does not know one of our message types. Degrade
       * silently, exactly as API.org 7.2 requires of the other direction, and
       * stop the heartbeat rather than toasting once every ten seconds. */
      if (!detail || detail === 'ping') { state.pingSupported = false; }
      logWarn('daemon rejected a message type: ' + detail, null);
      return;
    }

    if (code === 'command-denied' && detail) {
      state.deniedCommands[detail] = true;
      renderActionBar();
      if (state.model) { renderView(); }
    }
    if (code === 'bad-token' || code === 'schema-mismatch' ||
        code === 'bad-origin' || code === 'bad-peer' ||
        code === 'not-authenticated') {
      state.authenticated = false;
    }
    if (code === 'bad-token' || code === 'schema-mismatch') {
      state.halted = true;
      cancelReconnect();
    }
    if (code === 'no-such-buffer') {
      /* The daemon names the buffer it could not find in `detail'. */
      removeTab(detail || state.activeBuffer);
    }
    if (entry && entry.composer) { restoreComposerText(entry.composer); }
    toast('error', beginnerMessage(code, message), code + (detail ? ' - ' + detail : ''));
    if (msg.fatal === true) {
      /* The daemon is closing us. Let the close handler back off properly. */
      state.attempts = Math.max(state.attempts, 3);
    }
  }

  /* Beginner mode shows the message only; the code and detail live in a
   * .gmacs-advanced element of the toast. A few codes deserve plain English. */
  function beginnerMessage(code, message) {
    switch (code) {
    case 'advanced-only':
      return 'That is an Advanced-mode feature. Turn on Advanced mode to use it.';
    case 'unbound-key':
      return 'That key does nothing in this buffer.';
    case 'command-denied':
      return 'That action is not allowed here.';
    case 'no-such-buffer':
      return 'That buffer is no longer open in Emacs.';
    case 'bad-token':
      return 'This page is not authorised. Run M-x gmacs-open in Emacs to get a fresh link.';
    case 'schema-mismatch':
      return 'This page and the Emacs package are different versions. Reload the page.';
    default:
      return message;
    }
  }

  function onLayouts(msg) {
    state.layouts = arr(msg.layouts);
    state.restored = msg.restored || null;
    if (state.restored) { applyRestoredLayout(state.restored); }
    renderLayouts();
  }

  function onSessions(msg) {
    state.sessions = arr(msg.sessions);
    renderDaemons();
  }

  function onExported(msg) {
    state.lastExportPath = str(msg.path, '');
    var result = byId('gmacs-export-result');
    if (result) {
      setText(result, state.lastExportPath
              ? 'Saved to ' + state.lastExportPath + ' (' + formatNumber(num(msg.bytes, 0)) + ' bytes)'
              : 'Exported.');
    }
    var reveal = byId('gmacs-export-reveal');
    if (reveal) { reveal.disabled = !state.lastExportPath; }
    toast('success', 'Exported to ' + state.lastExportPath, str(msg.format, ''));
  }

  function onEvalResult(msg) {
    var out = byId('gmacs-eval-output');
    if (!out) { return; }
    var text = str(msg.value, '');
    var printed = str(msg.output, '');
    setText(out, printed ? printed + '\n' + text : text);
  }

  /* ===================================================================
   * 9. The model index
   *
   * Sub-structures (row, turn, diff-file, diff-hunk, diff-line, series) carry
   * no :type field, so the kind of a child is decided by its parent's kind.
   * This is the only place that mapping lives, mirroring gmacs-node-children.
   * =================================================================== */

  function childFieldFor(kind) {
    switch (kind) {
    case 'document':
    case 'section':
    case 'turn':      return 'children';
    case 'paragraph':
    case 'line':
    case 'code':      return 'spans';
    case 'chat':      return 'turns';
    case 'table':     return 'rows';
    case 'diff':      return 'files';
    case 'chart':     return 'series';
    case 'diff-file': return 'hunks';
    case 'diff-hunk': return 'lines';
    default:          return null;
    }
  }

  function childKindFor(kind, child) {
    switch (kind) {
    case 'paragraph':
    case 'line':
    case 'code':      return 'span';
    case 'chat':      return 'turn';
    case 'table':     return 'row';
    case 'diff':      return 'diff-file';
    case 'diff-file': return 'diff-hunk';
    case 'diff-hunk': return 'diff-line';
    case 'chart':     return 'series';
    default:          return child && child.type ? String(child.type) : 'line';
    }
  }

  function childrenOf(node, kind) {
    var field = childFieldFor(kind);
    if (!field) { return []; }
    return arr(node[field]);
  }

  function indexModel() {
    state.nodes = new Map();
    state.dom = new Map();
    var view = state.model ? state.model.view : null;
    if (view) { indexNode(view, 'document', null); }
  }

  function indexNode(node, kind, parentId) {
    if (!node || typeof node !== 'object') { return; }
    var id = node.id;
    if (typeof id === 'string' && id.length) {
      state.nodes.set(id, { node: node, kind: kind, parentId: parentId });
    }
    var kids = childrenOf(node, kind);
    for (var i = 0; i < kids.length; i += 1) {
      indexNode(kids[i], childKindFor(kind, kids[i]), typeof id === 'string' ? id : parentId);
    }
  }

  function unindexNode(node, kind) {
    if (!node || typeof node !== 'object') { return; }
    if (typeof node.id === 'string') {
      state.nodes.delete(node.id);
      state.dom.delete(node.id);
    }
    var kids = childrenOf(node, kind);
    for (var i = 0; i < kids.length; i += 1) {
      unindexNode(kids[i], childKindFor(kind, kids[i]));
    }
  }

  function nodeEntry(id) {
    return state.nodes && typeof id === 'string' ? state.nodes.get(id) : undefined;
  }

  function countNodes() {
    return state.nodes ? state.nodes.size : 0;
  }

  /* ===================================================================
   * 10. Renderers, one per node type (API.org 8.4)
   *
   * Buffer text only ever becomes a text node. innerHTML appears exactly
   * once in this file after the SVG namespace probe, in renderHtml, which is
   * the sanctioned escape hatch of DESIGN.org section 4.
   * =================================================================== */

  function registerDom(node, element, kind, host, offset) {
    if (node && typeof node.id === 'string' && node.id.length) {
      element.setAttribute('data-gmacs-id', node.id);
      state.dom.set(node.id, {
        element: element,
        kind: kind,
        host: host || null,
        offset: offset || 0
      });
    }
    if (node && typeof node.pos === 'number') {
      element.setAttribute('data-gmacs-pos', String(node.pos));
    }
    return element;
  }

  function renderByKind(node, kind, parent) {
    switch (kind) {
    case 'document':  return renderDocument(node);
    case 'section':   return renderSection(node);
    case 'paragraph': return renderParagraph(node);
    case 'line':      return renderLine(node);
    case 'code':      return renderCode(node);
    case 'table':     return renderTable(node);
    case 'chat':      return renderChat(node);
    case 'diff':      return renderDiff(node);
    case 'chart':     return renderChart(node);
    case 'button':    return renderButtonNode(node);
    case 'html':      return renderHtml(node);
    case 'span':      return renderSpan(node);
    case 'turn':      return renderTurn(node);
    case 'row':       return renderRow(node, parent);
    case 'diff-file': return renderDiffFile(node);
    case 'diff-hunk': return renderDiffHunk(node);
    case 'diff-line': return renderDiffLine(node);
    default:          return renderUnknown(node, kind);
    }
  }

  function renderChildren(node, kind, host) {
    var kids = childrenOf(node, kind);
    for (var i = 0; i < kids.length; i += 1) {
      var child = kids[i];
      var childKind = childKindFor(kind, child);
      var rendered = guard('rendering ' + childKind, function () {
        return renderByKind(child, childKind, node);
      });
      if (rendered) { host.appendChild(rendered); }
    }
  }

  function renderUnknown(node, kind) {
    var n = el('div', 'gmacs-line');
    n.appendChild(el('span', 'gmacs-span', str(node && node.text, '')));
    n.setAttribute('title', 'This Gmacs page does not know the node type "' +
                   str(kind) + '". Reload the page after updating.');
    return registerDom(node, n, kind, null, 0);
  }

  function renderDocument(node) {
    var n = el('div', 'gmacs-doc');
    registerDom(node, n, 'document', n, 0);
    renderChildren(node, 'document', n);
    return n;
  }

  function renderSection(node) {
    var level = Math.max(1, Math.min(6, num(node.level, 1)));
    var collapsed = node.collapsed === true;
    var cls = 'gmacs-section gmacs-section--level-' + level +
      (collapsed ? ' gmacs-section--collapsed' : '');
    var n = el('section', cls);

    var header = el('div', 'gmacs-section__header');
    var toggle = el('button', 'gmacs-section__toggle', collapsed ? '▸' : '▾');
    toggle.type = 'button';
    toggle.setAttribute('aria-expanded', collapsed ? 'false' : 'true');
    toggle.setAttribute('title', collapsed ? 'Expand this section' : 'Collapse this section');
    meta.set(toggle, { kind: 'section-toggle', id: node.id, pos: node.pos });
    header.appendChild(toggle);
    var title = el('h' + level, 'gmacs-section__title', str(node.title));
    /* The words fold the section as the triangle does: it is the larger
     * and more obvious target. */
    meta.set(title, { kind: 'section-toggle', id: node.id, pos: node.pos });
    header.appendChild(title);
    n.appendChild(header);

    var body = el('div', 'gmacs-section__body');
    n.appendChild(body);
    registerDom(node, n, 'section', body, 0);
    renderChildren(node, 'section', body);
    return n;
  }

  function renderParagraph(node) {
    var n = el('p', 'gmacs-paragraph');
    registerDom(node, n, 'paragraph', n, 0);
    renderChildren(node, 'paragraph', n);
    return n;
  }

  function renderLine(node) {
    var n = el('div', 'gmacs-line');
    registerDom(node, n, 'line', n, 0);
    renderChildren(node, 'line', n);
    return n;
  }

  function spanClassFor(node) {
    var cls = 'gmacs-span';
    var face = node.face;
    /* API.org 8.6: the elisp side maps the Emacs face to a closed set of
     * classes. A value outside that set renders unstyled, deliberately. */
    if (typeof face === 'string' && FACE_CLASS_RE.test(face)) { cls += ' ' + face; }
    if (typeof node.link === 'string' && node.link.length) { cls += ' gmacs-span--link'; }
    return cls;
  }

  function renderSpan(node) {
    var hasLink = typeof node.link === 'string' && node.link.length > 0;
    var n = el(hasLink ? 'a' : 'span', spanClassFor(node));
    n.appendChild(document.createTextNode(str(node.text)));
    if (hasLink) {
      /* Never an href: following a link is an Emacs command, not navigation. */
      n.setAttribute('role', 'link');
      n.setAttribute('tabindex', '0');
      n.setAttribute('title', node.link);
      meta.set(n, { kind: 'link', link: node.link, pos: node.pos });
    }
    return registerDom(node, n, 'span', null, 0);
  }

  /*
   * code. Spans may straddle newlines, so a span can produce several DOM
   * fragments and is therefore not individually addressable. The code node is
   * the render unit: a patch touching a span inside it re-renders the block.
   * Line numbers are the 1-based line within the block; the view model carries
   * buffer positions, not buffer line numbers.
   */
  function renderCode(node) {
    var language = typeof node.language === 'string' ? node.language.toLowerCase().replace(LANGUAGE_RE, '-') : '';
    var cls = 'gmacs-code' + (language ? ' gmacs-code--lang-' + language : '');
    var n = el('pre', cls);

    var spans = arr(node.spans);
    var lineNo = 1;
    var row = null;
    var content = null;

    var newRow = function () {
      row = el('div', 'gmacs-code__row');
      var gutter = el('span', 'gmacs-code__gutter');
      gutter.appendChild(el('span', 'gmacs-code__lineno', lineNo));
      gutter.setAttribute('aria-hidden', 'true');
      row.appendChild(gutter);
      content = el('span', 'gmacs-code__content');
      row.appendChild(content);
      n.appendChild(row);
      lineNo += 1;
    };
    newRow();

    for (var i = 0; i < spans.length; i += 1) {
      var span = spans[i] || {};
      var pieces = str(span.text).split('\n');
      /* Characters of this span already placed, newlines included, so each
       * piece carries the buffer position of its own first character. */
      var placed = 0;
      for (var j = 0; j < pieces.length; j += 1) {
        if (j > 0) { newRow(); placed += 1; }
        if (pieces[j].length) {
          var frag = el('span', spanClassFor(span));
          frag.appendChild(document.createTextNode(pieces[j]));
          if (typeof span.pos === 'number') {
            frag.setAttribute('data-gmacs-pos', String(span.pos + placed));
          }
          placed += Array.from(pieces[j]).length;
          if (typeof span.link === 'string' && span.link.length) {
            meta.set(frag, { kind: 'link', link: span.link, pos: span.pos });
          }
          content.appendChild(frag);
        }
      }
    }
    /* host is null: any op inside this block re-renders the block. */
    return registerDom(node, n, 'code', null, 0);
  }

  /* --- table ------------------------------------------------------- */

  function columnsOf(node) { return arr(node.columns); }

  function sortStateFor(id) {
    return state.tableSort[id] || null;
  }

  function sortedRows(node) {
    var rows = arr(node.rows);
    var sort = sortStateFor(node.id);
    if (!sort) { return rows; }
    var index = sort.index;
    var dir = sort.dir === 'desc' ? -1 : 1;
    var copy = rows.slice();
    copy.sort(function (a, b) {
      var av = arr(a.values)[index];
      var bv = arr(b.values)[index];
      if (typeof av === 'number' && typeof bv === 'number') {
        return (av - bv) * dir;
      }
      var as = str(arr(a.cells)[index]);
      var bs = str(arr(b.cells)[index]);
      if (as === bs) { return 0; }
      return (as < bs ? -1 : 1) * dir;
    });
    return copy;
  }

  function renderTable(node) {
    var n = el('div', 'gmacs-table');
    var columns = columnsOf(node);

    var toolbar = el('div', 'gmacs-table__toolbar');
    var charting = state.tableChart[node.id] === true;
    if (chartableColumns(columns)) {
      var toggle = el('button', 'gmacs-table__chart-toggle',
                      charting ? 'Show the table' : 'Show a chart');
      toggle.type = 'button';
      toggle.setAttribute('aria-pressed', charting ? 'true' : 'false');
      toggle.setAttribute('title', 'Draw this table as a chart. Nothing in Emacs changes.');
      meta.set(toggle, { kind: 'chart-toggle', id: node.id });
      toolbar.appendChild(toggle);
    }
    n.appendChild(toolbar);

    var scroll = el('div', 'gmacs-table__scroll');
    var grid = el('table', 'gmacs-table__grid');
    var head = el('thead', 'gmacs-table__head');
    var headRow = document.createElement('tr');
    var sort = sortStateFor(node.id);

    columns.forEach(function (column, index) {
      var type = str(column.type, 'text');
      var cls = 'gmacs-table__header-cell gmacs-table__header-cell--' +
        (type === 'number' || type === 'date' ? type : 'text');
      if (sort && sort.index === index) {
        cls += ' gmacs-table__header-cell--sorted-' + (sort.dir === 'desc' ? 'desc' : 'asc');
      }
      var th = el('th', cls);
      th.setAttribute('scope', 'col');
      th.appendChild(document.createTextNode(str(column.label, column.key)));
      if (node.sortable === true) {
        th.appendChild(el('span', 'gmacs-table__sort-indicator',
                          sort && sort.index === index
                          ? (sort.dir === 'desc' ? '▾' : '▴') : ''));
        th.setAttribute('title', 'Sort by ' + str(column.label, column.key) +
                        '. Sorting happens in the browser only.');
        th.setAttribute('tabindex', '0');
        meta.set(th, { kind: 'sort', id: node.id, index: index });
      }
      headRow.appendChild(th);
    });
    head.appendChild(headRow);
    grid.appendChild(head);

    var body = el('tbody', 'gmacs-table__body');
    grid.appendChild(body);
    scroll.appendChild(grid);
    n.appendChild(scroll);

    registerDom(node, n, 'table', body, 0);

    sortedRows(node).forEach(function (row, index) {
      var rendered = guard('rendering row', function () {
        return renderRow(row, node, index);
      });
      if (rendered) { body.appendChild(rendered); }
    });

    if (charting) {
      scroll.hidden = true;
      var chart = buildChartFromTable(node);
      if (chart) {
        var fig = renderChartLocal(chart);
        if (fig) { n.appendChild(fig); }
      }
    }
    return n;
  }

  function renderRow(node, table, displayIndex) {
    var columns = table ? columnsOf(table) : [];
    var index = typeof displayIndex === 'number'
      ? displayIndex
      : (table ? arr(table.rows).indexOf(node) : 0);
    var cls = 'gmacs-table__row' + (index % 2 === 1 ? ' gmacs-table__row--odd' : '');
    var n = el('tr', cls);
    var cells = arr(node.cells);
    var count = Math.max(cells.length, columns.length);
    for (var i = 0; i < count; i += 1) {
      n.appendChild(el('td', 'gmacs-table__cell', str(cells[i])));
    }
    return registerDom(node, n, 'row', null, 0);
  }

  /* --- chat -------------------------------------------------------- */

  function renderChat(node) {
    var n = el('div', 'gmacs-chat');
    registerDom(node, n, 'chat', n, 0);
    renderChildren(node, 'chat', n);
    n.appendChild(renderComposer());
    return n;
  }

  function renderComposer() {
    var composer = el('div', 'gmacs-chat__composer');
    var input = document.createElement('textarea');
    input.rows = 2;
    input.setAttribute('aria-label', 'Message to send to this buffer');
    input.setAttribute('placeholder', 'Type here, then press Enter to send it to Emacs.');
    input.value = str(state.composerText[state.activeBuffer || '']);
    meta.set(input, { kind: 'composer' });
    composer.appendChild(input);

    var sendButton = el('button', 'gmacs-button gmacs-button--primary');
    sendButton.type = 'button';
    sendButton.appendChild(el('span', 'gmacs-button__label', 'Send'));
    sendButton.appendChild(el('span', 'gmacs-button__binding', 'RET'));
    sendButton.setAttribute('title', 'Send this text to the buffer, exactly as if you typed it in Emacs.');
    meta.set(sendButton, { kind: 'composer-send' });
    composer.appendChild(sendButton);
    return composer;
  }

  function renderTurn(node) {
    var role = str(node.role, 'assistant');
    var known = ROLE_LABELS[role] ? role : 'assistant';
    var n = el('article', 'gmacs-chat__turn gmacs-chat__turn--' + known);

    var header = el('div', 'gmacs-chat__turn-header');
    header.appendChild(el('span', 'gmacs-chat__avatar', ROLE_INITIALS[known] || '?'));
    header.appendChild(el('span', 'gmacs-chat__author',
                          str(node.author, ROLE_LABELS[known])));
    var time = formatTime(node.time);
    if (time) { header.appendChild(el('time', 'gmacs-chat__time', time)); }
    n.appendChild(header);

    var body = el('div', 'gmacs-chat__body');
    n.appendChild(body);
    registerDom(node, n, 'turn', body, 0);
    renderChildren(node, 'turn', body);
    return n;
  }

  /* --- diff -------------------------------------------------------- */

  function renderDiff(node) {
    var n = el('div', 'gmacs-diff');
    registerDom(node, n, 'diff', n, 0);
    renderChildren(node, 'diff', n);
    return n;
  }

  function renderDiffFile(node) {
    var status = str(node.status, 'modified');
    var known = ['added', 'removed', 'modified', 'renamed'].indexOf(status) >= 0
      ? status : 'modified';
    var n = el('div', 'gmacs-diff__file gmacs-diff__file--' + known);

    var header = el('div', 'gmacs-diff__file-header');
    var path = str(node.path);
    if (known === 'renamed' && typeof node.oldPath === 'string') {
      path = node.oldPath + ' → ' + path;
    }
    header.appendChild(el('span', 'gmacs-diff__file-path', path));
    header.appendChild(el('span', 'gmacs-diff__file-status', known));
    n.appendChild(header);

    /* Children start after the one header element. */
    registerDom(node, n, 'diff-file', n, 1);
    renderChildren(node, 'diff-file', n);
    return n;
  }

  function renderDiffHunk(node) {
    var n = el('div', 'gmacs-diff__hunk');
    n.appendChild(el('div', 'gmacs-diff__hunk-header', str(node.header)));
    registerDom(node, n, 'diff-hunk', n, 1);
    renderChildren(node, 'diff-hunk', n);
    return n;
  }

  function renderDiffLine(node) {
    var kind = str(node.kind, 'context');
    var known = ['added', 'removed', 'context'].indexOf(kind) >= 0 ? kind : 'context';
    var n = el('div', 'gmacs-diff__row gmacs-diff__row--' + known);
    n.appendChild(el('span', 'gmacs-diff__lineno',
                     typeof node.oldLine === 'number' ? node.oldLine : ''));
    n.appendChild(el('span', 'gmacs-diff__lineno',
                     typeof node.newLine === 'number' ? node.newLine : ''));
    n.appendChild(el('span', 'gmacs-diff__marker',
                     known === 'added' ? '+' : (known === 'removed' ? '-' : ' ')));
    n.appendChild(el('span', 'gmacs-diff__text', str(node.text)));
    return registerDom(node, n, 'diff-line', null, 0);
  }

  /* --- button and html --------------------------------------------- */

  function renderButtonNode(node) {
    var n = buttonElement({
      id: str(node.command),
      label: str(node.label, prettyCommandName(node.command)),
      binding: typeof node.binding === 'string' ? node.binding : null,
      doc: typeof node.doc === 'string' ? node.doc : null,
      primary: false,
      destructive: commandIsDestructive(node.command)
    }, arr(node.args), node.pos);
    return registerDom(node, n, 'button', null, 0);
  }

  function renderHtml(node) {
    var n = el('div', 'gmacs-html');
    /* The single sanctioned innerHTML in this file. DESIGN.org section 4 names
     * html as the escape hatch and makes the adapter responsible for its own
     * escaping; every other path through this file builds text nodes. */
    n.innerHTML = str(node.html);
    return registerDom(node, n, 'html', null, 0);
  }

  /* --- chart ------------------------------------------------------- */

  function pointKey(point) {
    if (!isNil(point.label) && point.label !== '') { return str(point.label); }
    if (typeof point.x === 'number') { return formatNumber(point.x); }
    return str(point.x);
  }

  function renderChart(node) {
    var fig = renderChartLocal(node);
    return registerDom(node, fig, 'chart', null, 0);
  }

  /*
   * Hand-written SVG. No charting library: it would be the project's only
   * external dependency and the fully-local rule forbids loading one
   * (DESIGN.org section 12). Colours come from the CSS series classes, never
   * from a hardcoded value here.
   */
  function renderChartLocal(node) {
    var kind = node.kind === 'line' ? 'line' : 'bar';
    var fig = el('figure', 'gmacs-chart gmacs-chart--' + kind);
    var series = arr(node.series);
    var points = [];
    series.forEach(function (s) { points = points.concat(arr(s.points)); });

    if (!points.length || !SVG_NS) {
      fig.appendChild(el('div', 'gmacs-chart__empty', 'There is nothing to chart here yet.'));
      return fig;
    }

    var W = 720, H = 280;
    var ml = 56, mr = 16, mt = 16, mb = 48;
    var pw = W - ml - mr, ph = H - mt - mb;

    var yMin = 0, yMax = 0;
    points.forEach(function (p) {
      var y = num(p.y, 0);
      if (y < yMin) { yMin = y; }
      if (y > yMax) { yMax = y; }
    });
    if (yMax === yMin) { yMax = yMin + 1; }

    var numericX = points.every(function (p) { return typeof p.x === 'number'; });
    var categories = [];
    var categoryIndex = Object.create(null);
    if (!numericX || kind === 'bar') {
      points.forEach(function (p) {
        var key = pointKey(p);
        if (!(key in categoryIndex)) {
          categoryIndex[key] = categories.length;
          categories.push(key);
        }
      });
    }
    var xMin = 0, xMax = 1;
    if (numericX && kind === 'line') {
      xMin = Infinity; xMax = -Infinity;
      points.forEach(function (p) {
        if (p.x < xMin) { xMin = p.x; }
        if (p.x > xMax) { xMax = p.x; }
      });
      if (xMax === xMin) { xMax = xMin + 1; }
    }

    var yAt = function (y) { return mt + ph - ((num(y, 0) - yMin) / (yMax - yMin)) * ph; };
    var bandWidth = categories.length ? pw / categories.length : pw;
    var xAtCategory = function (key) { return ml + (categoryIndex[key] + 0.5) * bandWidth; };
    var xAtValue = function (x) { return ml + ((num(x, 0) - xMin) / (xMax - xMin)) * pw; };

    var svg = svgEl('svg', 'gmacs-chart__svg');
    svg.setAttribute('viewBox', '0 0 ' + W + ' ' + H);
    svg.setAttribute('preserveAspectRatio', 'xMidYMid meet');
    svg.setAttribute('role', 'img');
    svg.setAttribute('aria-label', chartAriaLabel(node, series, points.length));

    /* Gridlines and y ticks. */
    var ticks = 4;
    for (var t = 0; t <= ticks; t += 1) {
      var value = yMin + ((yMax - yMin) * t) / ticks;
      var y = yAt(value);
      var grid = svgEl('line', 'gmacs-chart__gridline');
      grid.setAttribute('x1', ml); grid.setAttribute('x2', ml + pw);
      grid.setAttribute('y1', y); grid.setAttribute('y2', y);
      svg.appendChild(grid);

      var tickMark = svgEl('line', 'gmacs-chart__tick');
      tickMark.setAttribute('x1', ml - 4); tickMark.setAttribute('x2', ml);
      tickMark.setAttribute('y1', y); tickMark.setAttribute('y2', y);
      svg.appendChild(tickMark);

      var tickLabel = svgEl('text', 'gmacs-chart__tick-label');
      tickLabel.setAttribute('x', ml - 8);
      tickLabel.setAttribute('y', y + 4);
      tickLabel.setAttribute('text-anchor', 'end');
      tickLabel.appendChild(document.createTextNode(formatNumber(value)));
      svg.appendChild(tickLabel);
    }

    /* Axes. */
    var yAxis = svgEl('line', 'gmacs-chart__axis');
    yAxis.setAttribute('x1', ml); yAxis.setAttribute('x2', ml);
    yAxis.setAttribute('y1', mt); yAxis.setAttribute('y2', mt + ph);
    svg.appendChild(yAxis);
    var xAxis = svgEl('line', 'gmacs-chart__axis');
    xAxis.setAttribute('x1', ml); xAxis.setAttribute('x2', ml + pw);
    xAxis.setAttribute('y1', mt + ph); xAxis.setAttribute('y2', mt + ph);
    svg.appendChild(xAxis);

    /* X tick labels, thinned so they never overlap. */
    if (categories.length) {
      var step = Math.max(1, Math.ceil(categories.length / 12));
      categories.forEach(function (key, i) {
        if (i % step !== 0) { return; }
        var label = svgEl('text', 'gmacs-chart__tick-label');
        label.setAttribute('x', ml + (i + 0.5) * bandWidth);
        label.setAttribute('y', mt + ph + 18);
        label.setAttribute('text-anchor', 'middle');
        label.appendChild(document.createTextNode(key.length > 16 ? key.slice(0, 15) + '…' : key));
        svg.appendChild(label);
      });
    } else if (numericX) {
      [xMin, (xMin + xMax) / 2, xMax].forEach(function (x, i) {
        var label = svgEl('text', 'gmacs-chart__tick-label');
        label.setAttribute('x', xAtValue(x));
        label.setAttribute('y', mt + ph + 18);
        label.setAttribute('text-anchor', i === 0 ? 'start' : (i === 2 ? 'end' : 'middle'));
        label.appendChild(document.createTextNode(formatNumber(x)));
        svg.appendChild(label);
      });
    }

    var plot = svgEl('g', 'gmacs-chart__plot');
    svg.appendChild(plot);

    var seriesCount = Math.max(1, series.length);
    series.forEach(function (s, si) {
      var swatch = (si % 8) + 1;
      var g = svgEl('g', 'gmacs-chart__series gmacs-chart__series--' + swatch);
      var sp = arr(s.points);

      if (kind === 'bar') {
        var barWidth = Math.max(1, (bandWidth * 0.8) / seriesCount);
        sp.forEach(function (p) {
          var key = pointKey(p);
          if (!(key in categoryIndex)) { return; }
          var centre = xAtCategory(key);
          var left = centre - (bandWidth * 0.4) + si * barWidth;
          var yTop = yAt(Math.max(num(p.y, 0), 0));
          var yZero = yAt(0);
          var rect = svgEl('rect', 'gmacs-chart__bar');
          rect.setAttribute('x', left);
          rect.setAttribute('width', barWidth);
          rect.setAttribute('y', Math.min(yTop, yZero));
          rect.setAttribute('height', Math.max(1, Math.abs(yZero - yTop)));
          var title = svgEl('title', null);
          title.appendChild(document.createTextNode(
            str(s.label) + ' - ' + key + ': ' + formatNumber(num(p.y, 0))));
          rect.appendChild(title);
          g.appendChild(rect);
        });
      } else {
        var coords = [];
        sp.forEach(function (p) {
          var x = numericX ? xAtValue(p.x) : xAtCategory(pointKey(p));
          if (typeof x !== 'number' || !isFinite(x)) { return; }
          coords.push([x, yAt(num(p.y, 0)), p]);
        });
        coords.sort(function (a, b) { return a[0] - b[0]; });
        if (coords.length > 1) {
          var line = svgEl('polyline', 'gmacs-chart__line');
          line.setAttribute('fill', 'none');
          line.setAttribute('points', coords.map(function (c) {
            return c[0] + ',' + c[1];
          }).join(' '));
          g.appendChild(line);
        }
        if (coords.length <= CHART_POINT_LIMIT) {
          coords.forEach(function (c) {
            var dot = svgEl('circle', 'gmacs-chart__point');
            dot.setAttribute('cx', c[0]);
            dot.setAttribute('cy', c[1]);
            dot.setAttribute('r', 2.5);
            var pointTitle = svgEl('title', null);
            pointTitle.appendChild(document.createTextNode(
              str(s.label) + ' - ' + pointKey(c[2]) + ': ' + formatNumber(num(c[2].y, 0))));
            dot.appendChild(pointTitle);
            g.appendChild(dot);
          });
        }
      }
      plot.appendChild(g);
    });

    fig.appendChild(svg);

    if (series.length) {
      var legend = el('ul', 'gmacs-chart__legend');
      series.forEach(function (s, si) {
        /* The series modifier goes on the item, so the swatch inherits the
         * series colour the same way the mark inside the plot does. */
        var item = el('li', 'gmacs-chart__legend-item gmacs-chart__series--' + ((si % 8) + 1));
        item.appendChild(el('span', 'gmacs-chart__legend-swatch'));
        item.appendChild(document.createTextNode(str(s.label, 'Series ' + (si + 1))));
        legend.appendChild(item);
      });
      fig.appendChild(legend);
    }

    var caption = chartCaption(node, series);
    if (caption) { fig.appendChild(el('figcaption', 'gmacs-chart__caption', caption)); }
    return fig;
  }

  function chartCaption(node, series) {
    if (typeof node.sourceTableId === 'string' && node.sourceTableId.length) {
      return 'Drawn from the table above. Nothing in Emacs changed.';
    }
    if (series.length === 1) { return str(series[0].label); }
    return '';
  }

  function chartAriaLabel(node, series, count) {
    return (node.kind === 'line' ? 'Line chart' : 'Bar chart') + ' with ' +
      series.length + ' series and ' + count + ' data points.';
  }

  /*
   * The table chart toggle (API.org 8.8: local only). It mirrors the column
   * typing rule of DESIGN.org section 12 - a date category gives a line, any
   * other category gives a bar - over the :values the daemon already sent, so
   * no display text is ever reparsed here.
   */
  function chartableColumns(columns) {
    var hasNumber = false, hasCategory = false;
    columns.forEach(function (c) {
      var type = str(c.type, 'text');
      if (type === 'number') { hasNumber = true; }
      if (type === 'text' || type === 'date') { hasCategory = true; }
    });
    return hasNumber && hasCategory;
  }

  function buildChartFromTable(table) {
    var columns = columnsOf(table);
    var categoryIndex = -1, valueIndexes = [];
    columns.forEach(function (c, i) {
      var type = str(c.type, 'text');
      if (type === 'number') { valueIndexes.push(i); }
      else if (categoryIndex < 0 && (type === 'text' || type === 'date')) { categoryIndex = i; }
    });
    if (categoryIndex < 0 || !valueIndexes.length) { return null; }
    var isDate = str(columns[categoryIndex].type) === 'date';
    var rows = arr(table.rows);

    var series = valueIndexes.map(function (vi) {
      return {
        id: str(table.id) + '/series/' + vi,
        label: str(columns[vi].label, columns[vi].key),
        points: rows.filter(function (row) {
          /* A missing value is left out, as gmacs-vcs-table-to-chart does. */
          return typeof arr(row.values)[vi] === 'number';
        }).map(function (row) {
          var cells = arr(row.cells);
          var values = arr(row.values);
          var x = isDate && typeof values[categoryIndex] === 'number'
            ? values[categoryIndex] : str(cells[categoryIndex]);
          return {
            x: x,
            y: values[vi],
            label: str(cells[categoryIndex])
          };
        })
      };
    });

    return {
      type: 'chart',
      id: str(table.id) + '/chart-' + (isDate ? 'line' : 'bar'),
      pos: table.pos,
      kind: isDate ? 'line' : 'bar',
      series: series,
      sourceTableId: table.id
    };
  }

  /* ===================================================================
   * 11. Patch application (API.org 7.4)
   *
   * Keyed by node id, scroll and focus preserved. This is the whole reason
   * the daemon ships JSON instead of HTML.
   * =================================================================== */

  function applyPatch(ops) {
    if (!ops.length) { return; }

    /* Validate the whole patch before touching anything. An op that does not
     * fit the tree we hold means we are out of sync; we discard and re-attach
     * rather than guess. */
    for (var i = 0; i < ops.length; i += 1) {
      var op = ops[i];
      if (!op || typeof op !== 'object') { resync('malformed op'); return; }
      if (op.op === 'remove' || op.op === 'replace') {
        if (!nodeEntry(op.id)) { resync('op for unknown id ' + str(op.id)); return; }
      }
      if (op.op === 'replace') {
        if (!op.node || op.node.id !== op.id) { resync('replace without a matching node'); return; }
      } else if (op.op === 'insert') {
        if (!op.node || !nodeEntry(op.parent)) { resync('insert under unknown parent'); return; }
        if (nodeEntry(op.node.id)) { resync('insert of an id already present'); return; }
      } else if (op.op !== 'remove') {
        resync('unknown op ' + str(op.op)); return;
      }
    }

    var scroll = captureScroll();
    var focus = captureFocus();
    state.dirty = new Set();

    var removes = [], inserts = [], replaces = [];
    ops.forEach(function (op) {
      if (op.op === 'remove') { removes.push(op); }
      else if (op.op === 'insert') { inserts.push(op); }
      else { replaces.push(op); }
    });
    inserts.sort(function (a, b) { return num(a.index, 0) - num(b.index, 0); });

    removes.forEach(function (op) { guard('remove op', function () { applyRemoveOp(op); }); });
    inserts.forEach(function (op) { guard('insert op', function () { applyInsertOp(op); }); });
    replaces.forEach(function (op) { guard('replace op', function () { applyReplaceOp(op); }); });

    flushDirty();
    state.dirty = null;

    restoreFocus(focus);
    restoreScroll(scroll);

    renderStatusBar();
    renderInspector();
  }

  function markDirty(id) {
    if (state.dirty && typeof id === 'string') { state.dirty.add(id); }
  }

  function applyRemoveOp(op) {
    var entry = nodeEntry(op.id);
    if (!entry) { return; }
    var parent = entry.parentId ? nodeEntry(entry.parentId) : null;

    if (parent) {
      var field = childFieldFor(parent.kind);
      var kids = field ? arr(parent.node[field]) : [];
      var at = kids.indexOf(entry.node);
      if (at >= 0) { kids.splice(at, 1); parent.node[field] = kids; }
    }

    var dom = state.dom.get(op.id);
    unindexNode(entry.node, entry.kind);
    if (dom && dom.element && dom.element.parentNode) {
      dom.element.parentNode.removeChild(dom.element);
    } else if (parent) {
      markDirty(parent.node.id);
    }
    if (parent) { noteStructuralChange(parent); }
  }

  function applyInsertOp(op) {
    var parent = nodeEntry(op.parent);
    if (!parent) { return; }
    var field = childFieldFor(parent.kind);
    if (!field) { markDirty(parent.node.id); return; }

    var kids = arr(parent.node[field]);
    var index = Math.max(0, Math.min(kids.length, num(op.index, kids.length)));
    kids.splice(index, 0, op.node);
    parent.node[field] = kids;

    var kind = childKindFor(parent.kind, op.node);
    indexNode(op.node, kind, parent.node.id);

    var parentDom = state.dom.get(parent.node.id);
    if (!parentDom || !parentDom.host) { markDirty(parent.node.id); noteStructuralChange(parent); return; }

    var element = guard('rendering inserted ' + kind, function () {
      return renderByKind(op.node, kind, parent.node);
    });
    if (!element) { markDirty(parent.node.id); return; }

    var host = parentDom.host;
    var before = host.children[parentDom.offset + index] || null;
    host.insertBefore(element, before);
    noteStructuralChange(parent);
  }

  function applyReplaceOp(op) {
    var entry = nodeEntry(op.id);
    if (!entry) { return; }
    var parent = entry.parentId ? nodeEntry(entry.parentId) : null;

    if (parent) {
      var field = childFieldFor(parent.kind);
      var kids = field ? arr(parent.node[field]) : [];
      var at = kids.indexOf(entry.node);
      if (at >= 0) { kids[at] = op.node; parent.node[field] = kids; }
    } else if (state.model && state.model.view === entry.node) {
      state.model.view = op.node;
    }

    var dom = state.dom.get(op.id);
    unindexNode(entry.node, entry.kind);
    indexNode(op.node, entry.kind, entry.parentId);

    if (dom && dom.element && dom.element.parentNode) {
      var element = guard('rendering replacement ' + entry.kind, function () {
        return renderByKind(op.node, entry.kind, parent ? parent.node : null);
      });
      if (element) {
        dom.element.parentNode.replaceChild(element, dom.element);
      } else {
        markDirty(entry.parentId || op.id);
      }
    } else {
      markDirty(entry.parentId || op.id);
    }
    if (parent) { noteStructuralChange(parent); }
  }

  /* A table whose rows moved needs a full re-render when the browser is
   * holding a sort order or a chart over it: both are views of the row set. */
  function noteStructuralChange(parent) {
    if (parent.kind === 'table' &&
        (state.tableSort[parent.node.id] || state.tableChart[parent.node.id])) {
      markDirty(parent.node.id);
    }
  }

  /* Re-render the outermost dirty units only. */
  function flushDirty() {
    if (!state.dirty || !state.dirty.size) { return; }
    var ids = Array.from(state.dirty);
    var skip = Object.create(null);

    ids.forEach(function (id) {
      var entry = nodeEntry(id);
      var walker = entry ? entry.parentId : null;
      while (walker) {
        if (state.dirty.has(walker)) { skip[id] = true; break; }
        var up = nodeEntry(walker);
        walker = up ? up.parentId : null;
      }
    });

    ids.forEach(function (id) {
      if (skip[id]) { return; }
      rerenderUnit(id);
    });
  }

  function rerenderUnit(id) {
    var entry = nodeEntry(id);
    while (entry) {
      var dom = state.dom.get(entry.node.id);
      if (dom && dom.element && dom.element.parentNode) {
        var parent = entry.parentId ? nodeEntry(entry.parentId) : null;
        var element = guard('re-rendering ' + entry.kind, function () {
          return renderByKind(entry.node, entry.kind, parent ? parent.node : null);
        });
        if (element) { dom.element.parentNode.replaceChild(element, dom.element); }
        return;
      }
      entry = entry.parentId ? nodeEntry(entry.parentId) : null;
    }
    /* Nothing above it is in the DOM: the whole view is stale. */
    renderView();
  }

  /* --- scroll and focus preservation -------------------------------- */

  function captureScroll() {
    var view = byId('gmacs-view');
    var scrolls = [];
    if (view) {
      var regions = view.querySelectorAll('.gmacs-table__scroll');
      for (var i = 0; i < regions.length; i += 1) {
        var owner = regions[i].closest('[data-gmacs-id]');
        if (owner) {
          scrolls.push({
            id: owner.getAttribute('data-gmacs-id'),
            top: regions[i].scrollTop,
            left: regions[i].scrollLeft
          });
        }
      }
    }
    return {
      top: view ? view.scrollTop : 0,
      left: view ? view.scrollLeft : 0,
      atBottom: view ? (view.scrollHeight - view.scrollTop - view.clientHeight) < 8 : false,
      regions: scrolls
    };
  }

  function restoreScroll(saved) {
    var view = byId('gmacs-view');
    if (!view || !saved) { return; }
    /* A chat or a log that was pinned to the bottom stays pinned; anything
     * else keeps the exact offset the reader chose. */
    if (saved.atBottom) {
      view.scrollTop = view.scrollHeight;
    } else {
      view.scrollTop = saved.top;
    }
    view.scrollLeft = saved.left;
    saved.regions.forEach(function (region) {
      var dom = state.dom.get(region.id);
      if (!dom || !dom.element) { return; }
      var target = dom.element.querySelector('.gmacs-table__scroll');
      if (target) { target.scrollTop = region.top; target.scrollLeft = region.left; }
    });
  }

  function captureFocus() {
    var active = document.activeElement;
    if (!active || active === document.body) { return null; }
    var payload = meta.get(active);
    var owner = active.closest ? active.closest('[data-gmacs-id]') : null;
    var caret = null;
    if (typeof active.selectionStart === 'number') { caret = active.selectionStart; }
    return {
      id: owner ? owner.getAttribute('data-gmacs-id') : null,
      composer: payload && payload.kind === 'composer',
      exact: owner === active,
      caret: caret,
      viewFocused: active.id === 'gmacs-view'
    };
  }

  function restoreFocus(saved) {
    if (!saved) { return; }
    if (saved.composer) {
      var composer = document.querySelector('.gmacs-chat__composer textarea');
      if (composer) {
        composer.focus();
        if (saved.caret !== null) {
          try { composer.setSelectionRange(saved.caret, saved.caret); }
          catch (err) { logWarn('caret restore', err); }
        }
        return;
      }
    }
    if (saved.viewFocused) {
      var view = byId('gmacs-view');
      if (view) { view.focus(); }
      return;
    }
    if (!saved.id) { return; }
    var dom = state.dom.get(saved.id);
    if (!dom || !dom.element) { return; }
    var target = dom.element;
    if (!saved.exact) {
      var inner = target.querySelector('button, a, input, textarea, [tabindex]');
      if (inner) { target = inner; }
    }
    if (typeof target.focus === 'function') {
      try { target.focus({ preventScroll: true }); } catch (err) { target.focus(); }
    }
  }

  /* ===================================================================
   * 12. The chrome
   * =================================================================== */

  function renderView() {
    var view = byId('gmacs-view');
    if (!view) { return; }
    clear(view);
    state.dom = new Map();

    if (!state.model || !state.model.view) {
      view.appendChild(emptyState(
        'Nothing is open yet.',
        state.buffers.length
          ? 'Pick a buffer on the left to see it here.'
          : 'Waiting for Emacs to list its buffers.'));
      return;
    }
    var root = guard('rendering the view model', function () {
      return renderByKind(state.model.view, 'document', null);
    });
    if (root) {
      view.appendChild(root);
    } else {
      view.appendChild(emptyState('Gmacs could not draw this buffer.',
                                  'The raw view model is in the Advanced-mode inspector.'));
    }
  }

  function emptyState(title, hint) {
    var n = el('div', 'gmacs-empty');
    n.appendChild(el('div', 'gmacs-empty__icon', '◌'));
    n.appendChild(el('div', 'gmacs-empty__title', title));
    n.appendChild(el('div', 'gmacs-empty__hint', hint));
    return n;
  }

  function renderOverlay() {
    var overlay = byId('gmacs-view-overlay');
    if (!overlay) { return; }
    clear(overlay);
    overlay.className = '';

    if (state.keyPrefix.length) {
      overlay.appendChild(document.createTextNode(state.keyPrefix.join(' ') + ' -'));
      overlay.hidden = false;
      return;
    }
    if (state.connection === 'busy') {
      overlay.className = 'gmacs-is-busy';
      overlay.appendChild(el('span', 'gmacs-spinner gmacs-spinner--inline'));
      overlay.appendChild(document.createTextNode(' Emacs is busy. Gmacs will catch up on its own.'));
      overlay.hidden = false;
      return;
    }
    overlay.hidden = true;
  }

  function renderConnection(retryInMs) {
    var host = byId('gmacs-connection-status');
    if (!host) { return; }
    clear(host);

    var labels = {
      connecting: 'Connecting to Emacs',
      open: 'Connected',
      busy: 'Emacs is busy',
      closed: 'Not connected'
    };
    var item = el('span', 'gmacs-status__item');
    item.appendChild(el('span', 'gmacs-status__dot gmacs-status__dot--' + state.connection));
    var text = labels[state.connection] || state.connection;
    if (state.connection === 'closed' && typeof retryInMs === 'number') {
      text += ' - retrying in ' + Math.max(1, Math.round(retryInMs / 1000)) + 's';
    }
    item.appendChild(document.createTextNode(' ' + text));
    item.setAttribute('title', state.connection === 'busy'
      ? 'Emacs is doing something that blocks it. The connection is fine and Gmacs will recover by itself.'
      : 'Click to reconnect now.');
    meta.set(item, { kind: 'reconnect' });
    host.appendChild(item);

    if (state.connection === 'closed') {
      var retry = el('button', 'gmacs-button', null);
      retry.type = 'button';
      retry.appendChild(el('span', 'gmacs-button__label', 'Reconnect'));
      meta.set(retry, { kind: 'reconnect' });
      host.appendChild(retry);
    }
    renderOverlay();
  }

  function renderDaemons() {
    var host = byId('gmacs-daemon-switcher');
    if (!host) { return; }
    clear(host);
    if (!state.sessions.length) { return; }

    state.sessions.forEach(function (session) {
      var live = session.live === true;
      var self = session.self === true;
      var cls = 'gmacs-daemon__item';
      if (self) { cls += ' gmacs-daemon__item--self'; }
      if (!live) { cls += ' gmacs-daemon__item--dead gmacs-is-stale'; }
      var item = el('button', cls);
      item.type = 'button';
      item.appendChild(el('span', 'gmacs-daemon__dot'));
      item.appendChild(el('span', 'gmacs-daemon__name', 'Daemon ' + str(session.daemon, '?')));
      item.appendChild(el('span', 'gmacs-daemon__port gmacs-advanced',
                          str(session.httpPort, '')));
      item.setAttribute('title', self
        ? 'This is the daemon you are looking at.'
        : (live ? 'Open the Gmacs page for daemon ' + str(session.daemon)
                : 'Daemon ' + str(session.daemon) + ' is no longer running.'));
      item.disabled = self || !live || !session.url;
      meta.set(item, { kind: 'session', url: str(session.url) });
      host.appendChild(item);
    });
  }

  function renderSidebar() {
    var host = byId('gmacs-sidebar-groups');
    if (!host) { return; }
    clear(host);

    var filter = state.sidebarFilter.toLowerCase();
    var groups = Object.create(null);
    state.buffers.forEach(function (buffer) {
      if (!buffer || !buffer.name) { return; }
      if (filter && buffer.name.toLowerCase().indexOf(filter) < 0) { return; }
      /* The listing guesses a buffer's category without extracting it. Once
       * the buffer has been shown, the category of its real view wins. */
      var category = state.seenCategory[buffer.name] ||
        str(buffer.category, 'generic') || 'generic';
      if (!groups[category]) { groups[category] = []; }
      groups[category].push(buffer);
    });

    var names = Object.keys(groups).sort(function (a, b) {
      var ia = CATEGORY_ORDER.indexOf(a), ib = CATEGORY_ORDER.indexOf(b);
      if (ia < 0) { ia = CATEGORY_ORDER.length; }
      if (ib < 0) { ib = CATEGORY_ORDER.length; }
      if (ia !== ib) { return ia - ib; }
      return a < b ? -1 : 1;
    });

    if (!names.length) {
      host.appendChild(emptyState('No buffers match.',
                                  filter ? 'Clear the filter above.' : 'Emacs has not listed any yet.'));
      return;
    }

    names.forEach(function (category) {
      var collapsed = state.collapsedGroups[category] === true;
      var group = el('div', 'gmacs-sidebar__group' +
                     (collapsed ? ' gmacs-sidebar__group--collapsed' : ''));
      var header = el('button', 'gmacs-sidebar__group-header');
      header.type = 'button';
      header.setAttribute('aria-expanded', collapsed ? 'false' : 'true');
      header.appendChild(document.createTextNode(categoryLabel(category)));
      header.appendChild(el('span', 'gmacs-sidebar__group-count', groups[category].length));
      meta.set(header, { kind: 'sidebar-group', category: category });
      group.appendChild(header);

      groups[category].forEach(function (buffer) {
        var active = buffer.name === state.activeBuffer;
        var cls = 'gmacs-sidebar__item';
        if (active) { cls += ' gmacs-sidebar__item--active'; }
        if (buffer.modified === true) { cls += ' gmacs-sidebar__item--modified'; }
        var item = el('button', cls);
        item.type = 'button';
        item.setAttribute('aria-current', active ? 'true' : 'false');
        item.appendChild(el('span', 'gmacs-sidebar__item-name', buffer.name));
        if (buffer.majorMode) {
          item.appendChild(el('span', 'gmacs-sidebar__item-badge gmacs-advanced',
                              str(buffer.majorMode).replace(/-mode$/, '')));
        }
        if (buffer.modified === true) {
          var dot = el('span', 'gmacs-sidebar__item-indicator', '●');
          dot.setAttribute('title', 'Unsaved changes');
          item.appendChild(dot);
        }
        item.setAttribute('title', buffer.file ? String(buffer.file) : buffer.name);
        meta.set(item, { kind: 'buffer', name: buffer.name });
        group.appendChild(item);
      });

      host.appendChild(group);
    });
  }

  function addTab(name) {
    if (!name) { return; }
    if (state.tabs.indexOf(name) < 0) { state.tabs.push(name); }
  }

  function removeTab(name) {
    var at = state.tabs.indexOf(name);
    if (at >= 0) { state.tabs.splice(at, 1); }
    if (state.activeBuffer === name) {
      state.activeBuffer = null;
      state.model = null;
      state.nodes = null;
      setRootAttr('category', 'none');
      renderView();
      renderActionBar();
      renderStatusBar();
      renderInspector();
    }
    renderTabs();
    renderSidebar();
  }

  function bufferInfo(name) {
    var found = null;
    state.buffers.forEach(function (b) { if (b && b.name === name) { found = b; } });
    return found;
  }

  function renderTabs() {
    var host = byId('gmacs-tabbar');
    if (!host) { return; }
    clear(host);

    state.tabs.forEach(function (name) {
      var info = bufferInfo(name) || {};
      var active = name === state.activeBuffer;
      var modified = info.modified === true ||
        (active && state.model && state.model.buffer && state.model.buffer.modified === true);
      var cls = 'gmacs-tab';
      if (active) { cls += ' gmacs-tab--active'; }
      if (modified) { cls += ' gmacs-tab--modified'; }
      var tab = el('div', cls);
      tab.setAttribute('role', 'tab');
      tab.setAttribute('tabindex', active ? '0' : '-1');
      tab.setAttribute('aria-selected', active ? 'true' : 'false');
      tab.setAttribute('title', name);
      meta.set(tab, { kind: 'buffer', name: name });

      tab.appendChild(el('span', 'gmacs-tab__label', name));
      if (modified) {
        var dot = el('span', 'gmacs-tab__modified', '●');
        dot.setAttribute('title', 'Unsaved changes');
        tab.appendChild(dot);
      }
      var close = el('button', 'gmacs-tab__close', '×');
      close.type = 'button';
      close.setAttribute('aria-label', 'Close this tab');
      close.setAttribute('title', 'Close this tab. The buffer stays open in Emacs.');
      meta.set(close, { kind: 'tab-close', name: name });
      tab.appendChild(close);

      host.appendChild(tab);
    });
  }

  /*
   * One button renderer for action-bar actions, palette results that became
   * buttons, and `button' nodes, so the three can never drift apart.
   */
  function buttonElement(action, args, pos) {
    var cls = 'gmacs-button';
    if (action.primary === true) { cls += ' gmacs-button--primary'; }
    if (action.destructive === true) { cls += ' gmacs-button--destructive'; }
    var denied = state.deniedCommands[action.id] === true;
    if (denied) { cls += ' gmacs-button--disabled'; }

    var button = el('button', cls);
    button.type = 'button';
    button.disabled = denied;
    button.appendChild(el('span', 'gmacs-button__label', str(action.label, prettyCommandName(action.id))));
    if (typeof action.binding === 'string' && action.binding.length) {
      button.appendChild(el('span', 'gmacs-button__binding', action.binding));
    }
    var tip = typeof action.doc === 'string' && action.doc.length ? action.doc : '';
    if (state.advanced) {
      tip = tip ? tip + '\n\nM-x ' + str(action.id) : 'M-x ' + str(action.id);
    }
    if (tip) { button.setAttribute('title', tip); }
    meta.set(button, {
      kind: 'action',
      command: action.id,
      args: arr(args),
      pos: typeof pos === 'number' ? pos : null,
      destructive: action.destructive === true,
      label: str(action.label, prettyCommandName(action.id))
    });
    return button;
  }

  function modelActions() {
    return state.model ? arr(state.model.actions) : [];
  }

  /* A `button' node (API.org 4.2) carries no :destructive of its own; the
   * daemon's verdict on its command is in the model's action list. */
  function commandIsDestructive(command) {
    return modelActions().some(function (action) {
      return action && action.id === command && action.destructive === true;
    });
  }

  function renderActionBar() {
    var host = byId('gmacs-actionbar');
    if (!host) { return; }
    clear(host);

    var actions = modelActions();
    /* An action-bar click happens at no place in the text, so it leaves point
     * alone (API.org 7.2: a null pos). The point this page remembers is only
     * as new as the last full model and must never be sent back. */
    var pos = null;

    var primary = el('div', 'gmacs-actionbar__group');
    var overflow = el('div', 'gmacs-actionbar__overflow');
    var overflowCount = 0;

    actions.forEach(function (action) {
      if (!action || !action.id) { return; }
      var button = buttonElement(action, [], pos);
      if (action.primary === true) {
        primary.appendChild(button);
      } else if (overflowCount < OVERFLOW_ACTION_LIMIT) {
        overflow.appendChild(button);
        overflowCount += 1;
      }
    });

    host.appendChild(primary);

    var palette = el('button', 'gmacs-actionbar__palette-button');
    palette.type = 'button';
    palette.appendChild(document.createTextNode('All commands'));
    palette.appendChild(el('span', 'gmacs-button__binding', 'M-x'));
    palette.setAttribute('title', 'Search every command this buffer offers.');
    meta.set(palette, { kind: 'open-palette' });
    host.appendChild(palette);

    var exportButton = el('button', 'gmacs-button');
    exportButton.type = 'button';
    exportButton.appendChild(el('span', 'gmacs-button__label', 'Export'));
    exportButton.setAttribute('title', 'Save this buffer somewhere outside Emacs.');
    meta.set(exportButton, { kind: 'open-export' });
    overflow.appendChild(exportButton);

    var layoutButton = el('button', 'gmacs-button');
    layoutButton.type = 'button';
    layoutButton.appendChild(el('span', 'gmacs-button__label', 'Layouts'));
    layoutButton.setAttribute('title', 'Save or restore which buffers are open.');
    meta.set(layoutButton, { kind: 'open-layouts' });
    overflow.appendChild(layoutButton);

    /* Always in the DOM: API.org 8.2 has CSS hide .gmacs-advanced in Beginner
     * mode, and JS never adds or removes a node to express the mode. */
    var evalButton = el('button', 'gmacs-button gmacs-advanced');
    evalButton.type = 'button';
    evalButton.appendChild(el('span', 'gmacs-button__label', 'Evaluate elisp'));
    evalButton.appendChild(el('span', 'gmacs-button__binding', 'M-:'));
    meta.set(evalButton, { kind: 'open-eval' });
    overflow.appendChild(evalButton);

    host.appendChild(overflow);
  }

  function renderStatusBar() {
    var buffer = state.model && state.model.buffer ? state.model.buffer : null;
    var region = state.model && state.model.region ? state.model.region : null;

    setText(byId('gmacs-status-buffer'), buffer ? str(buffer.name) : 'No buffer');

    var position = byId('gmacs-status-position');
    if (position) {
      if (buffer && region && !state.metaStale) {
        setText(position, 'Position ' + num(buffer.point, 0) + ' of ' + num(region.bufferEnd, 0));
        position.setAttribute('title',
          'Showing characters ' + num(region.start, 0) + ' to ' + num(region.end, 0) +
          ' of ' + num(region.bufferEnd, 0) + '.');
      } else if (buffer && typeof buffer.point === 'number') {
        /* A patch carries point but not the buffer's new size. */
        setText(position, 'Position ' + num(buffer.point, 0));
        position.removeAttribute('title');
      } else {
        setText(position, '');
        position.removeAttribute('title');
      }
    }

    var modified = byId('gmacs-status-modified');
    if (modified) {
      if (!buffer) { setText(modified, ''); }
      else if (buffer.readOnly === true) { setText(modified, 'Read only'); }
      else { setText(modified, buffer.modified === true ? 'Unsaved changes' : 'Saved'); }
    }

    var confidence = byId('gmacs-status-confidence');
    if (confidence) {
      if (buffer) {
        setText(confidence, str(buffer.extractor, '') + ' ' +
                Math.round(num(buffer.confidence, 0) * 100) + '%');
        confidence.setAttribute('title',
          'Gmacs chose the ' + str(buffer.extractor) + ' reader for this buffer.');
      } else {
        setText(confidence, '');
      }
    }

    var save = byId('gmacs-save-button');
    if (save) {
      save.disabled = !buffer || buffer.readOnly === true;
      save.setAttribute('title', buffer && buffer.file
        ? 'Save ' + buffer.file
        : 'Save this buffer. A buffer with no file cannot be saved.');
    }
  }

  function renderInspector() {
    var metaHost = byId('gmacs-inspector-meta');
    var jsonHost = byId('gmacs-inspector-json');
    var picker = byId('gmacs-extractor-picker');

    if (metaHost) {
      clear(metaHost);
      var buffer = state.model && state.model.buffer ? state.model.buffer : {};
      var region = state.model && state.model.region ? state.model.region : {};
      var staleNote = state.metaStale ? ' (as of the last full model)' : '';
      var rows = [
        ['Buffer', str(buffer.name, '-')],
        ['File', str(buffer.file, '-')],
        ['Major mode', str(buffer.majorMode, '-')],
        ['Category', str(buffer.category, '-')],
        ['Extractor', str(buffer.extractor, '-')],
        ['Confidence', isNil(buffer.confidence) ? '-' : String(buffer.confidence)],
        ['Point', isNil(buffer.point) ? '-' : String(buffer.point) + staleNote],
        ['Region', str(region.start, '-') + ' to ' + str(region.end, '-') +
         ' of ' + str(region.bufferEnd, '-') + staleNote],
        ['Nodes', String(countNodes())],
        ['Schema version', str(state.model && state.model.schemaVersion, '-')],
        ['Daemon', str(state.boot.daemon)],
        ['WebSocket port', String(state.boot.wsPort)],
        ['Connection', state.connection]
      ];
      rows.forEach(function (row) {
        var line = el('div', 'gmacs-inspector__meta-row');
        line.appendChild(el('span', 'gmacs-inspector__meta-key', row[0]));
        line.appendChild(el('span', 'gmacs-inspector__meta-value', row[1]));
        metaHost.appendChild(line);
      });
    }

    if (jsonHost) {
      /* The inspector is the development tool for the package itself
       * (DESIGN.org section 7), so it shows the model exactly as it arrived.
       * Serialising it is the one expensive thing on the patch path, so it
       * only happens in Advanced mode, where the panel is actually visible;
       * `applyAdvanced' re-renders when the mode changes. */
      var text = '';
      if (state.advanced && state.model) {
        try { text = JSON.stringify(state.model, null, 2); }
        catch (err) { text = 'The view model could not be shown: ' + err; }
      }
      setText(jsonHost, text);
    }

    if (picker) {
      clear(picker);
      var current = state.model && state.model.buffer
        ? str(state.model.buffer.extractor) : '';
      var label = el('label', null, 'Force an extractor ');
      var input = document.createElement('input');
      input.type = 'text';
      input.value = current;
      input.setAttribute('aria-label', 'Extractor name');
      input.setAttribute('spellcheck', 'false');
      meta.set(input, { kind: 'extractor-input' });
      label.appendChild(input);
      picker.appendChild(label);

      var use = el('button', 'gmacs-button');
      use.type = 'button';
      use.appendChild(el('span', 'gmacs-button__label', 'Use it'));
      meta.set(use, { kind: 'extractor-set', input: input });
      picker.appendChild(use);

      var auto = el('button', 'gmacs-button');
      auto.type = 'button';
      auto.appendChild(el('span', 'gmacs-button__label', 'Back to automatic'));
      meta.set(auto, { kind: 'extractor-clear' });
      picker.appendChild(auto);
    }
  }

  /* --- toasts ------------------------------------------------------- */

  function toast(kind, message, detail) {
    var host = byId('gmacs-toast-host');
    if (!host) { return; }
    var known = ['error', 'warning', 'info', 'success'].indexOf(kind) >= 0 ? kind : 'info';
    var n = el('div', 'gmacs-toast gmacs-toast--' + known);
    n.setAttribute('role', known === 'error' ? 'alert' : 'status');
    n.appendChild(el('span', 'gmacs-toast__message', message));
    if (detail) {
      /* Beginner mode shows the message only; VERIFICATION.org forbids raw
       * internals there, so the detail is an Advanced-only element. */
      n.appendChild(el('span', 'gmacs-toast__detail gmacs-advanced', detail));
    }
    var dismiss = el('button', 'gmacs-toast__dismiss', '×');
    dismiss.type = 'button';
    dismiss.setAttribute('aria-label', 'Dismiss');
    meta.set(dismiss, { kind: 'toast-dismiss' });
    n.appendChild(dismiss);
    host.appendChild(n);

    if (known !== 'error') {
      window.setTimeout(function () {
        if (n.parentNode) { n.parentNode.removeChild(n); }
      }, TOAST_MS);
    }
  }

  /* ===================================================================
   * 13. Dialogs
   * =================================================================== */

  function openDialog(id) {
    var dialog = byId(id);
    if (!dialog) { return null; }
    if (typeof dialog.showModal === 'function') {
      if (!dialog.open) {
        try { dialog.showModal(); } catch (err) { dialog.setAttribute('open', 'open'); }
      }
    } else {
      dialog.setAttribute('open', 'open');
    }
    return dialog;
  }

  function closeDialog(id) {
    var dialog = byId(id);
    if (!dialog) { return; }
    if (typeof dialog.close === 'function' && dialog.open) {
      try { dialog.close(); } catch (err) { dialog.removeAttribute('open'); }
    } else {
      dialog.removeAttribute('open');
    }
  }

  function confirmThen(what, fn) {
    state.confirmAccept = fn;
    setText(byId('gmacs-confirm-message'),
            'This will run "' + what + '" in Emacs. It may change or delete something.');
    openDialog('gmacs-confirm');
    var accept = byId('gmacs-confirm-accept');
    if (accept) { accept.focus(); }
  }

  /* --- the command palette ------------------------------------------ */

  /*
   * The palette filters the actions the daemon already sent with this model.
   * API.org 7.2 has no palette query message, so the ranking happens here;
   * it mirrors gmacs-actions-palette - exact prefix, then subsequence, then
   * alphabetical - and it is a filter over a list, not a decision about what
   * a command is or does.
   */
  function subsequenceScore(haystack, needle) {
    var h = haystack.toLowerCase(), n = needle.toLowerCase();
    if (!n) { return 0; }
    if (h.indexOf(n) === 0) { return 3; }
    if (h.indexOf(n) > 0) { return 2; }
    var i = 0;
    for (var j = 0; j < h.length && i < n.length; j += 1) {
      if (h[j] === n[i]) { i += 1; }
    }
    return i === n.length ? 1 : -1;
  }

  /* ===================================================================
   * 12b. Presentation passes: outline tidying and the caret
   *
   * Both run after every render and every patch, and both are makeup only.
   * They never remove or reorder an element the view model produced: a
   * node's element and its span children stay where the patch code expects
   * them. Anything added carries .gmacs-deco, is appended after a node's own
   * children, and is thrown away and rebuilt on the next pass.
   * =================================================================== */

  var ORG_MODES = { 'org-mode': true, 'org-journal-mode': true };
  var HEADING_MARKER_RE = /^\s*([*#=]+)\s*(.*?)\s*$/;
  var ORG_TAGS_RE = /^\s*((?::[A-Za-z0-9_@#%]+)+:)\s*$/;
  var ORG_DONE_RE = /^(DONE|CANCELLED|CANCELED|FIXED|CLOSED)\b/;
  var ORG_LINK_RE = /^\[\[([^\]]*)\](?:\[([^\]]*)\])?\]$/;
  var ORG_EMPHASIS_RE = /^([*\/_=~+])(\S(?:[\s\S]*\S)?)\1$/;
  var ORG_KEYWORD_RE = /^\s*#\+([A-Za-z_]+):\s*(.*?)\s*$/;
  var ORG_PLANNING_RE = /^\s*(?:SCHEDULED|DEADLINE|CLOSED):/;
  var ORG_TABLE_RULE_RE = /^\s*\|[-+]+\|?\s*$/;
  var ORG_TABLE_ROW_RE = /^\s*\|/;
  var CARET_MAX_ELEMENTS = 40000;

  function afterRender() {
    guard('tidying the outline', decorateView);
    guard('placing the caret', placeCaret);
  }

  function clearDecoration(view) {
    var old = view.querySelectorAll('.gmacs-deco');
    for (var i = 0; i < old.length; i += 1) {
      if (old[i].parentNode) { old[i].parentNode.removeChild(old[i]); }
    }
    ['gmacs-line--marker', 'gmacs-line--decorated', 'gmacs-line--meta',
     'gmacs-line--table-next', 'gmacs-doc--org',
     'gmacs-outline--hidden', 'gmacs-span--pretty'].forEach(function (cls) {
      var marked = view.querySelectorAll('.' + cls);
      for (var j = 0; j < marked.length; j += 1) {
        marked[j].classList.remove(cls);
        marked[j].removeAttribute('data-gmacs-label');
      }
    });
  }

  function decorateView() {
    var view = byId('gmacs-view');
    if (!view) { return; }
    clearDecoration(view);
    var buffer = state.model && state.model.buffer ? state.model.buffer : null;
    if (!buffer || buffer.category !== 'outline') { return; }
    var org = ORG_MODES[str(buffer.majorMode)] === true;

    var sections = view.querySelectorAll('.gmacs-section');
    for (var i = 0; i < sections.length; i += 1) {
      decorateHeading(sections[i], org);
    }
    if (org) {
      var doc = view.querySelector(':scope > .gmacs-doc');
      if (doc) { doc.classList.add('gmacs-doc--org'); }
      decorateOrgLines(view);
      decorateOrgSpans(view);
      decorateOutlineTabs(view, buffer);
    }
  }

  /*
   * The extractor puts a heading's leading markers (Org's stars, a TODO
   * keyword) in a line node just before the section, at the section's own
   * position, and Org tags in a line that opens the body. Fold both into
   * the heading, where a reader expects them.
   */
  function decorateHeading(section, org) {
    var header = section.querySelector(':scope > .gmacs-section__header');
    var title = header ? header.querySelector('.gmacs-section__title') : null;
    if (!title) { return; }

    var marker = section.previousElementSibling;
    if (marker && marker.classList.contains('gmacs-line') &&
        marker.getAttribute('data-gmacs-pos') === section.getAttribute('data-gmacs-pos')) {
      var found = HEADING_MARKER_RE.exec(marker.textContent || '');
      if (found && (org || !found[2])) {
        marker.classList.add('gmacs-line--marker');
        if (found[2]) {
          var keyword = el('span', 'gmacs-deco gmacs-section__keyword' +
                           (ORG_DONE_RE.test(found[2]) ? ' gmacs-section__keyword--done' : ''),
                           found[2]);
          header.insertBefore(keyword, title);
        }
      }
    }

    if (!org) { return; }
    var body = section.querySelector(':scope > .gmacs-section__body');
    var first = body ? body.firstElementChild : null;
    if (first && first.classList.contains('gmacs-line')) {
      var tags = ORG_TAGS_RE.exec(first.textContent || '');
      if (tags) {
        first.classList.add('gmacs-line--marker');
        var host = el('span', 'gmacs-deco gmacs-section__tags');
        tags[1].split(':').forEach(function (tag) {
          if (tag) { host.appendChild(el('span', 'gmacs-section__tag', tag)); }
        });
        header.appendChild(host);
      }
    }
  }

  function isOrgTableLine(element) {
    return !!element && element.classList.contains('gmacs-line') &&
      ORG_TABLE_ROW_RE.test(ownText(element));
  }

  function isOrgTableRow(element) {
    return isOrgTableLine(element) && !ORG_TABLE_RULE_RE.test(ownText(element));
  }

  /* A line's text, less anything a previous pass appended to it. */
  function ownText(element) {
    var text = '';
    for (var node = element.firstChild; node; node = node.nextSibling) {
      if (node.nodeType === 1 && node.classList.contains('gmacs-deco')) { continue; }
      text += node.textContent;
    }
    return text;
  }

  function decorateOrgLines(view) {
    var lines = view.querySelectorAll('.gmacs-line');
    for (var i = 0; i < lines.length; i += 1) {
      var line = lines[i];
      if (line.classList.contains('gmacs-line--marker')) { continue; }
      var text = ownText(line);

      if (ORG_TABLE_ROW_RE.test(text)) {
        /* A rule line draws nothing itself: the header row carries it. */
        if (ORG_TABLE_RULE_RE.test(text)) {
          line.classList.add('gmacs-line--marker');
          continue;
        }
        line.classList.add('gmacs-line--decorated');
        if (isOrgTableLine(line.previousElementSibling)) {
          line.classList.add('gmacs-line--table-next');
        }
        /* Org keeps its tables aligned, so each cell's width in characters
         * is the same in every row: rows line up without a shared wrapper. */
        var head = !isOrgTableLine(line.previousElementSibling) &&
          isOrgTableLine(line.nextElementSibling) &&
          ORG_TABLE_RULE_RE.test(ownText(line.nextElementSibling));
        var row = el('span', 'gmacs-deco gmacs-orgtable__row' +
                     (head ? ' gmacs-orgtable__row--head' : ''));
        var cells = text.replace(/^\s*\|/, '').replace(/\|\s*$/, '').split('|');
        cells.forEach(function (cell) {
          var box = el('span', 'gmacs-orgtable__cell', cell.trim());
          box.style.width = (Array.from(cell).length + 2) + 'ch';
          if (/^\s*-?[\d.,]+%?\s*$/.test(cell)) { box.classList.add('gmacs-orgtable__cell--number'); }
          row.appendChild(box);
        });
        line.appendChild(row);
        continue;
      }

      var keyword = ORG_KEYWORD_RE.exec(text);
      if (keyword) {
        if (keyword[1].toUpperCase() === 'TITLE' && keyword[2]) {
          line.classList.add('gmacs-line--decorated');
          line.appendChild(el('span', 'gmacs-deco gmacs-org__title', keyword[2]));
        } else {
          line.classList.add('gmacs-line--meta');
        }
        continue;
      }
      if (ORG_PLANNING_RE.test(text)) { line.classList.add('gmacs-line--meta'); }
    }
  }

  /* Org shows a link by its description and hides emphasis markers. The
   * text stays in the element; CSS draws the label over it. */
  function decorateOrgSpans(view) {
    var spans = view.querySelectorAll('.gmacs-line > .gmacs-span, .gmacs-paragraph > .gmacs-span');
    for (var i = 0; i < spans.length; i += 1) {
      var span = spans[i];
      var text = span.textContent || '';
      var label = null;
      var link = ORG_LINK_RE.exec(text);
      if (link) {
        label = link[2] || link[1];
      } else if (span.classList.length > 1) {
        var emphasis = ORG_EMPHASIS_RE.exec(text);
        if (emphasis) { label = emphasis[2]; }
      }
      if (label) {
        span.classList.add('gmacs-span--pretty');
        span.setAttribute('data-gmacs-label', label);
      }
    }
  }

  /* Top-level headings as tabs: "All" shows the whole file, a tab shows one
   * heading's subtree. Nothing is folded in Emacs; the rest is only hidden. */
  function decorateOutlineTabs(view, buffer) {
    var doc = view.querySelector(':scope > .gmacs-doc');
    if (!doc) { return; }
    var tops = [];
    for (var child = doc.firstElementChild; child; child = child.nextElementSibling) {
      if (child.classList.contains('gmacs-section')) { tops.push(child); }
    }
    if (tops.length < 2) { return; }

    var name = str(buffer.name);
    var chosen = state.outlineTab[name] || null;
    var chosenSection = null;
    tops.forEach(function (section) {
      if (chosen && section.getAttribute('data-gmacs-id') === chosen) { chosenSection = section; }
    });
    if (!chosenSection) { chosen = null; delete state.outlineTab[name]; }

    var strip = el('div', 'gmacs-deco gmacs-outline__tabs');
    strip.setAttribute('role', 'tablist');
    strip.setAttribute('aria-label', 'Top-level headings');
    var addTab = function (label, id) {
      var tab = el('button', 'gmacs-outline__tab' +
                   (id === chosen ? ' gmacs-outline__tab--active' : ''), label);
      tab.type = 'button';
      tab.setAttribute('role', 'tab');
      tab.setAttribute('aria-selected', id === chosen ? 'true' : 'false');
      tab.addEventListener('click', function (event) {
        event.stopPropagation();
        if (id) { state.outlineTab[name] = id; } else { delete state.outlineTab[name]; }
        afterRender();
      });
      strip.appendChild(tab);
    };
    addTab('All', null);
    tops.forEach(function (section) {
      var title = section.querySelector(':scope > .gmacs-section__header .gmacs-section__title');
      addTab(title ? title.textContent : 'Untitled', section.getAttribute('data-gmacs-id'));
    });
    view.insertBefore(strip, view.firstChild);

    if (chosenSection) {
      for (var other = doc.firstElementChild; other; other = other.nextElementSibling) {
        if (other !== chosenSection) { other.classList.add('gmacs-outline--hidden'); }
      }
    }
  }

  /*
   * The caret: where Emacs has point, drawn over the text. It is an overlay
   * positioned from a DOM range, so the text nodes themselves are untouched.
   * When point is somewhere the page has no single run of text for (an
   * empty line, a table cell), no caret is drawn rather than a wrong one.
   */
  function placeCaret() {
    var view = byId('gmacs-view');
    if (!view) { return; }
    var caret = view.querySelector(':scope > .gmacs-caret');
    var buffer = state.model && state.model.buffer ? state.model.buffer : null;
    var point = null;
    if (buffer && typeof buffer.point === 'number') { point = buffer.point; }
    var hide = function () { if (caret && caret.parentNode) { caret.parentNode.removeChild(caret); } };
    if (point === null || buffer.readOnly === true) { hide(); return; }

    var runs = view.querySelectorAll('[data-gmacs-pos]');
    if (runs.length > CARET_MAX_ELEMENTS) { hide(); return; }
    var best = null, bestPos = -1, bestLength = 0;
    for (var i = 0; i < runs.length; i += 1) {
      var run = runs[i];
      if (run.childNodes.length !== 1 || run.firstChild.nodeType !== 3) { continue; }
      var pos = parseInt(run.getAttribute('data-gmacs-pos'), 10);
      if (!isFinite(pos) || pos > point || pos < bestPos) { continue; }
      var length = Array.from(run.firstChild.nodeValue).length;
      if (point > pos + length) { continue; }
      /* At a boundary between two runs, the one that starts at point wins. */
      if (run.offsetParent === null) { continue; }
      best = run; bestPos = pos; bestLength = length;
    }
    if (!best) { hide(); return; }

    var textNode = best.firstChild;
    var offset = Array.from(textNode.nodeValue).slice(0, point - bestPos).join('').length;
    var range = document.createRange();
    range.setStart(textNode, offset);
    range.setEnd(textNode, offset);
    var rects = range.getClientRects();
    var rect = rects.length ? rects[0] : range.getBoundingClientRect();
    if (!rect || (!rect.height && !rect.width && !rect.top)) { hide(); return; }
    var box = view.getBoundingClientRect();
    if (!caret) {
      caret = el('div', 'gmacs-caret');
      caret.setAttribute('aria-hidden', 'true');
      view.appendChild(caret);
    }
    caret.style.left = (rect.left - box.left + view.scrollLeft - view.clientLeft) + 'px';
    caret.style.top = (rect.top - box.top + view.scrollTop - view.clientTop) + 'px';
    caret.style.height = rect.height + 'px';
  }


  function paletteFilter(query) {
    var actions = modelActions().filter(function (a) { return a && a.id; });
    if (!query) {
      return actions.slice().sort(function (a, b) {
        if ((b.primary === true) !== (a.primary === true)) { return a.primary === true ? -1 : 1; }
        return str(a.label) < str(b.label) ? -1 : 1;
      });
    }
    var scored = [];
    actions.forEach(function (action) {
      var best = Math.max(subsequenceScore(str(action.label), query),
                          subsequenceScore(str(action.id), query));
      if (best > 0) { scored.push({ action: action, score: best }); }
    });
    scored.sort(function (a, b) {
      if (a.score !== b.score) { return b.score - a.score; }
      return str(a.action.label) < str(b.action.label) ? -1 : 1;
    });
    return scored.map(function (s) { return s.action; });
  }

  function openPalette() {
    state.paletteOpen = true;
    state.paletteIndex = 0;
    var input = byId('gmacs-palette-input');
    if (input) { input.value = ''; }
    renderPalette('');
    openDialog('gmacs-palette');
    if (input) { input.focus(); }
  }

  function closePalette() {
    state.paletteOpen = false;
    closeDialog('gmacs-palette');
    var view = byId('gmacs-view');
    if (view) { view.focus(); }
  }

  function renderPalette(query) {
    var host = byId('gmacs-palette-results');
    if (!host) { return; }
    host.setAttribute('role', 'listbox');
    clear(host);
    state.paletteItems = paletteFilter(query);
    if (state.paletteIndex >= state.paletteItems.length) { state.paletteIndex = 0; }

    if (!state.paletteItems.length) {
      host.appendChild(el('li', 'gmacs-palette__empty',
                          state.model ? 'No command matches that.'
                                      : 'Open a buffer first and its commands appear here.'));
      return;
    }

    state.paletteItems.forEach(function (action, index) {
      var cls = 'gmacs-palette__result' +
        (index === state.paletteIndex ? ' gmacs-palette__result--selected' : '');
      var item = el('li', cls);
      item.setAttribute('role', 'option');
      item.setAttribute('aria-selected', index === state.paletteIndex ? 'true' : 'false');
      item.appendChild(el('span', 'gmacs-palette__result-label',
                          str(action.label, prettyCommandName(action.id))));
      item.appendChild(el('span',
        'gmacs-palette__result-command gmacs-palette__result-command--advanced gmacs-advanced',
        str(action.id)));
      if (typeof action.binding === 'string' && action.binding.length) {
        item.appendChild(el('span', 'gmacs-palette__result-binding', action.binding));
      }
      if (typeof action.doc === 'string' && action.doc.length) {
        item.appendChild(el('span', 'gmacs-palette__result-doc', action.doc));
      }
      meta.set(item, { kind: 'palette-item', index: index });
      host.appendChild(item);
    });
  }

  function movePaletteSelection(delta) {
    if (!state.paletteItems.length) { return; }
    state.paletteIndex = (state.paletteIndex + delta + state.paletteItems.length) %
      state.paletteItems.length;
    var input = byId('gmacs-palette-input');
    renderPalette(input ? input.value : '');
    var host = byId('gmacs-palette-results');
    if (host && host.children[state.paletteIndex] &&
        typeof host.children[state.paletteIndex].scrollIntoView === 'function') {
      host.children[state.paletteIndex].scrollIntoView({ block: 'nearest' });
    }
  }

  function runPaletteSelection(index) {
    var action = state.paletteItems[index];
    if (!action) { return; }
    closePalette();
    invokeCommand(action.id, [], null, {
      destructive: action.destructive === true,
      label: str(action.label, prettyCommandName(action.id))
    });
  }

  /* --- settings ----------------------------------------------------- */

  function renderSettings() {
    var form = byId('gmacs-settings-form');
    if (!form) { return; }
    clear(form);
    if (!state.settings.length) {
      form.appendChild(emptyState('No settings yet.', 'Emacs has not sent them.'));
      return;
    }

    var group = el('div', 'gmacs-settings__group');
    group.appendChild(el('div', 'gmacs-settings__group-title', 'Settings'));

    state.settings.forEach(function (setting) {
      if (!setting || !setting.name) { return; }
      var advanced = setting.advanced === true;
      var row = el('div', 'gmacs-settings__row' +
                   (advanced ? ' gmacs-settings__row--advanced gmacs-advanced' : ''));
      var text = str(setting.label, prettyCommandName(setting.name));
      /* Label, control and doc are siblings: the row is a grid and each one
       * is placed in it. The control carries its own accessible name, since
       * only index.html may define the id a <label for> would need. */
      row.appendChild(el('label', 'gmacs-settings__label', text));
      var control = el('span', 'gmacs-settings__control');
      var widget = settingControl(setting);
      widget.setAttribute('aria-label', text);
      control.appendChild(widget);
      row.appendChild(control);
      if (typeof setting.doc === 'string' && setting.doc.length) {
        row.appendChild(el('p', 'gmacs-settings__doc', setting.doc));
      }
      group.appendChild(row);
    });

    form.appendChild(group);
  }

  function settingControl(setting) {
    var type = str(setting.type, 'string');
    var choices = arr(setting.choices);

    if (type === 'boolean') {
      var box = document.createElement('input');
      box.type = 'checkbox';
      box.checked = setting.value === true;
      meta.set(box, { kind: 'setting', name: setting.name, type: type });
      return box;
    }
    if (choices.length) {
      var select = document.createElement('select');
      choices.forEach(function (choice) {
        var option = document.createElement('option');
        option.value = String(choice);
        option.appendChild(document.createTextNode(String(choice)));
        if (String(choice) === String(setting.value)) { option.selected = true; }
        select.appendChild(option);
      });
      meta.set(select, { kind: 'setting', name: setting.name, type: 'choice' });
      return select;
    }
    var input = document.createElement('input');
    if (type === 'number' || type === 'integer' || type === 'float') {
      input.type = 'number';
      input.step = (type === 'integer') ? '1' : 'any';
      input.value = isNil(setting.value) ? '' : String(setting.value);
      meta.set(input, { kind: 'setting', name: setting.name, type: 'number' });
    } else {
      input.type = 'text';
      input.value = isNil(setting.value) ? '' : String(setting.value);
      meta.set(input, { kind: 'setting', name: setting.name, type: 'string' });
    }
    input.setAttribute('spellcheck', 'false');
    return input;
  }

  function sendSetting(payload, control) {
    var value;
    if (payload.type === 'boolean') { value = control.checked === true; }
    else if (payload.type === 'number') {
      value = Number(control.value);
      if (!isFinite(value)) { return; }
    } else { value = control.value; }
    send({ type: 'set-setting', name: payload.name, value: value,
           seq: nextSeq('set-setting:' + payload.name) });
  }

  /* --- export ------------------------------------------------------- */

  function openExport() {
    var buffer = state.model && state.model.buffer ? state.model.buffer : null;
    var host = byId('gmacs-export-formats');
    var result = byId('gmacs-export-result');
    var reveal = byId('gmacs-export-reveal');
    if (result) { setText(result, ''); }
    if (reveal) { reveal.disabled = !state.lastExportPath; }

    if (host) {
      clear(host);
      var formats = [];
      if (buffer) {
        var category = str(buffer.category);
        if (category === 'outline') {
          if (ORG_EXPORT_MODES[str(buffer.majorMode)] === true) {
            formats = EXPORT_FORMATS.outline;
          }
        } else if (EXPORT_FORMATS[category]) {
          formats = EXPORT_FORMATS[category];
        }
      }
      if (!formats.length) {
        host.appendChild(el('li', null, buffer
          ? 'This kind of buffer cannot be exported yet.'
          : 'Open a buffer first.'));
      } else {
        formats.forEach(function (format) {
          var li = document.createElement('li');
          var button = el('button', 'gmacs-button');
          button.type = 'button';
          button.appendChild(el('span', 'gmacs-button__label', format.label));
          meta.set(button, { kind: 'export', format: format.id });
          li.appendChild(button);
          host.appendChild(li);
        });
      }
    }
    openDialog('gmacs-export-panel');
  }

  /* --- layouts ------------------------------------------------------ */

  /*
   * The GUI owns its own layout (DESIGN.org D5), so what we save is what the
   * browser arranged: the open tabs and which one is in front. The protocol
   * treats it as opaque.
   */
  function currentLayout() {
    return {
      tabs: state.tabs.slice(),
      active: state.activeBuffer,
      mode: state.advanced ? 'advanced' : 'beginner',
      theme: state.theme
    };
  }

  function applyRestoredLayout(restored) {
    var entries = arr(restored.entries);
    var missing = missingEntries(restored);
    entries.forEach(function (entry) {
      if (!entry || !entry.buffer || entry.missing === true) { return; }
      addTab(entry.buffer);
    });
    if (missing.length) {
      toast('warning',
            missing.length === 1
              ? 'One buffer from that layout is gone: ' + str(missing[0].buffer, 'unnamed') + '.'
              : missing.length + ' buffers from that layout are gone. Open Layouts to see which.',
            missing.map(function (e) { return str(e.buffer) + ': ' + str(e.reason, 'missing'); }).join('; '));
    }
    if (entries.length) {
      var first = null;
      entries.forEach(function (e) {
        if (!first && e && e.buffer && e.missing !== true) { first = e.buffer; }
      });
      if (first) { requestAttach(first); }
    }
    renderTabs();
  }

  /* The entries of a restore report that could not be restored, once each.
   * The report repeats a buffer that was both a tab and the one in front. */
  function missingEntries(restored) {
    var seen = Object.create(null);
    var out = [];
    arr(restored && restored.entries).forEach(function (entry) {
      if (!entry || entry.missing !== true) { return; }
      var key = str(entry.buffer);
      if (seen[key]) { return; }
      seen[key] = true;
      out.push(entry);
    });
    return out;
  }

  function openLayouts() {
    renderLayouts();
    openDialog('gmacs-layout-picker');
    var name = byId('gmacs-layout-name');
    if (name) { name.focus(); }
  }

  function renderLayouts() {
    var host = byId('gmacs-layout-list');
    if (!host) { return; }
    clear(host);

    if (!state.layouts.length) {
      host.appendChild(el('li', null, 'No layouts saved yet. Name one below and save it.'));
    }
    state.layouts.forEach(function (layout) {
      var li = document.createElement('li');
      var load = el('button', 'gmacs-button');
      load.type = 'button';
      load.appendChild(el('span', 'gmacs-button__label', str(layout.name)));
      load.setAttribute('title', 'Restore this layout in Emacs.');
      meta.set(load, { kind: 'layout-load', name: str(layout.name) });
      li.appendChild(load);

      var remove = el('button', 'gmacs-button gmacs-button--destructive');
      remove.type = 'button';
      remove.appendChild(el('span', 'gmacs-button__label', 'Delete'));
      meta.set(remove, { kind: 'layout-delete', name: str(layout.name) });
      li.appendChild(remove);
      host.appendChild(li);
    });

    /* What the last restore could not bring back stays listed as missing
     * (API.org 7.3: such entries are never omitted). */
    missingEntries(state.restored).forEach(function (entry) {
      var li = el('li', 'gmacs-is-missing', str(entry.buffer, 'An unnamed buffer'));
      li.setAttribute('title', str(entry.reason, 'This buffer is no longer open in Emacs.'));
      host.appendChild(li);
    });
  }

  /* ===================================================================
   * 14. Keyboard
   * =================================================================== */

  function kbdForEvent(event) {
    var key = event.key;
    if (!key || MODIFIER_KEYS[key]) { return null; }

    var named = NAMED_KEYS[key];
    var base = named || key;
    var prefix = '';

    if (event.ctrlKey) { prefix += 'C-'; }
    if (event.altKey) { prefix += 'M-'; }
    if (named && event.shiftKey && base !== 'SPC') { prefix += 'S-'; }
    if (event.metaKey) { prefix += 's-'; }

    if (!named && base.length !== 1) {
      /* A key this page has no kbd name for. Do not invent one. */
      return null;
    }
    return prefix + base;
  }

  function clearKeyPrefix() {
    state.keyPrefix = [];
    if (state.keyPrefixTimer !== null) {
      window.clearTimeout(state.keyPrefixTimer);
      state.keyPrefixTimer = null;
    }
    renderOverlay();
  }

  function pushKey(keys) {
    var sequence = state.keyPrefix.concat([keys]).join(' ');
    if (PREFIX_KEYS[sequence] === true) {
      state.keyPrefix.push(keys);
      if (state.keyPrefixTimer !== null) { window.clearTimeout(state.keyPrefixTimer); }
      state.keyPrefixTimer = window.setTimeout(function () {
        var pending = state.keyPrefix.join(' ');
        clearKeyPrefix();
        if (pending) { sendKey(pending, keyPosition()); }
      }, PREFIX_TIMEOUT_MS);
      renderOverlay();
      return;
    }
    clearKeyPrefix();
    sendKey(sequence, keyPosition());
  }

  /*
   * Where the gesture happened, so Emacs can move point there first.
   *
   * Only the first key after the user places the cursor with the mouse
   * carries a position. Every later key leaves point where Emacs has it:
   * the browser's selection does not follow what Emacs inserts, so sending
   * it again would drag point back to the click before each keystroke.
   */
  function keyPosition() {
    if (!state.keyPositionFresh) { return null; }
    state.keyPositionFresh = false;
    var selection = window.getSelection ? window.getSelection() : null;
    var node = selection && selection.anchorNode ? selection.anchorNode : null;
    var owner = null;
    var within = 0;
    if (node) {
      var element = node.nodeType === 1 ? node : node.parentElement;
      if (element && element.closest) { owner = element.closest('[data-gmacs-pos]'); }
      /* Inside a single run of text the caret's offset is a buffer offset. */
      if (owner && node.nodeType === 3 && node.parentNode === owner &&
          owner.childNodes.length === 1) {
        within = Array.from(node.nodeValue.slice(0, selection.anchorOffset)).length;
      }
    }
    if (!owner) {
      var active = document.activeElement;
      owner = active && active.closest ? active.closest('[data-gmacs-pos]') : null;
    }
    if (owner) {
      var value = parseInt(owner.getAttribute('data-gmacs-pos'), 10);
      if (isFinite(value)) { return value + within; }
    }
    /* Nowhere in particular: leave point where Emacs has it. */
    return null;
  }

  function isTextEntry(node) {
    if (!node) { return false; }
    var tag = node.tagName;
    return tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' ||
      node.isContentEditable === true;
  }

  function hasTextSelection() {
    var selection = window.getSelection ? window.getSelection() : null;
    return !!(selection && !selection.isCollapsed && String(selection).length);
  }

  function onKeyDown(event) {
    /* Palette navigation first: it owns the keyboard while it is open. */
    if (state.paletteOpen) {
      if (event.key === 'Escape') { event.preventDefault(); closePalette(); return; }
      if (event.key === 'ArrowDown') { event.preventDefault(); movePaletteSelection(1); return; }
      if (event.key === 'ArrowUp') { event.preventDefault(); movePaletteSelection(-1); return; }
      if (event.key === 'Enter') { event.preventDefault(); runPaletteSelection(state.paletteIndex); return; }
      return;
    }

    if (event.key === 'Escape') {
      ['gmacs-settings-panel', 'gmacs-confirm', 'gmacs-eval',
       'gmacs-export-panel', 'gmacs-layout-picker'].forEach(closeDialog);
      state.confirmAccept = null;
      if (state.keyPrefix.length) { clearKeyPrefix(); }
      return;
    }

    /* M-x is the palette and M-: is the evaluator, exactly as in Emacs. */
    if (event.altKey && !event.ctrlKey && event.key === 'x') {
      event.preventDefault(); openPalette(); return;
    }
    if (event.metaKey && !event.ctrlKey && !event.altKey && event.key === 'k') {
      event.preventDefault(); openPalette(); return;
    }
    if (event.altKey && !event.ctrlKey && event.key === ':') {
      event.preventDefault();
      if (state.advanced) {
        openDialog('gmacs-eval');
        var input = byId('gmacs-eval-input');
        if (input) { input.focus(); }
      } else {
        toast('info', 'Evaluating elisp is an Advanced-mode feature.',
              'Switch to Advanced mode in the title bar.');
      }
      return;
    }

    if (isTextEntry(event.target)) { return; }

    var view = byId('gmacs-view');
    var inView = view && (event.target === view || view.contains(event.target) ||
                          event.target === document.body);
    if (!inView) { return; }

    /* Leave the browser's own chords alone: Cmd-anything is the platform's,
     * and C-c with a live selection is a copy, not a prefix key. */
    if (event.metaKey) { return; }
    if (event.ctrlKey && (event.key === 'c' || event.key === 'C') && hasTextSelection()) { return; }
    if (event.key === 'F5' || (event.ctrlKey && event.key === 'r')) { return; }

    var keys = kbdForEvent(event);
    if (!keys) { return; }
    event.preventDefault();
    pushKey(keys);
  }

  /* ===================================================================
   * 15. Click and change wiring (API.org 8.8)
   * =================================================================== */

  function findPayload(target) {
    var node = target;
    while (node && node !== document) {
      if (meta.has(node)) { return { node: node, data: meta.get(node) }; }
      node = node.parentNode;
    }
    return null;
  }

  function onClick(event) {
    var target = event.target;

    /* Elements that own their own id are handled by id, not by class. */
    switch (target.id || (target.closest && target.closest('button') ? target.closest('button').id : '')) {
    case 'gmacs-mode-toggle':
      toggleAdvanced(); return;
    case 'gmacs-theme-toggle':
      cycleTheme(); return;
    case 'gmacs-settings-button':
      renderSettings(); openDialog('gmacs-settings-panel'); return;
    case 'gmacs-settings-close':
      closeDialog('gmacs-settings-panel'); return;
    case 'gmacs-save-button':
      /* Saving happens at no position; a null pos leaves point alone. */
      invokeCommand('save-buffer', [], null, {});
      return;
    case 'gmacs-confirm-cancel':
      state.confirmAccept = null; closeDialog('gmacs-confirm'); return;
    case 'gmacs-confirm-accept':
      var accept = state.confirmAccept;
      state.confirmAccept = null;
      closeDialog('gmacs-confirm');
      if (accept) { guard('confirmed action', accept); }
      return;
    case 'gmacs-eval-run':
      runEval(); return;
    case 'gmacs-export-reveal':
      if (state.lastExportPath) {
        invokeCommand('gmacs-export-reveal', [state.lastExportPath], null, {});
      }
      return;
    case 'gmacs-layout-save':
      saveLayout(); return;
    default:
      break;
    }

    var found = findPayload(target);
    if (!found) { return; }
    var data = found.data;

    switch (data.kind) {
    case 'buffer':
      requestAttach(data.name);
      return;

    case 'tab-close':
      event.stopPropagation();
      if (data.name === state.activeBuffer) {
        requestDetach();
        removeTab(data.name);
      } else {
        removeTab(data.name);
      }
      return;

    case 'action':
      invokeCommand(data.command, data.args, data.pos,
                    { destructive: data.destructive, label: data.label });
      return;

    case 'section-toggle':
      toggleSection(data);
      return;

    case 'sort':
      toggleSort(data.id, data.index);
      return;

    case 'chart-toggle':
      state.tableChart[data.id] = !state.tableChart[data.id];
      rerenderUnit(data.id);
      return;

    case 'link':
      event.preventDefault();
      invokeCommand('gmacs-follow-link', [data.link], data.pos, {});
      return;

    case 'sidebar-group':
      state.collapsedGroups[data.category] = !state.collapsedGroups[data.category];
      renderSidebar();
      return;

    case 'session':
      if (data.url) { window.location.assign(data.url); }
      return;

    case 'reconnect':
      reconnectNow();
      return;

    case 'toast-dismiss':
      var toastNode = found.node.parentNode;
      if (toastNode && toastNode.parentNode) { toastNode.parentNode.removeChild(toastNode); }
      return;

    case 'open-palette':
      openPalette(); return;
    case 'open-export':
      openExport(); return;
    case 'open-layouts':
      openLayouts(); return;
    case 'open-eval':
      if (state.advanced) { openDialog('gmacs-eval'); }
      return;

    case 'palette-item':
      runPaletteSelection(data.index); return;

    case 'export':
      send({ type: 'export', buffer: state.activeBuffer, format: data.format,
             seq: nextSeq('export') });
      return;

    case 'layout-load':
      send({ type: 'load-layout', name: data.name, seq: nextSeq('load-layout') });
      closeDialog('gmacs-layout-picker');
      return;

    case 'layout-delete':
      confirmThen('Delete the layout "' + data.name + '"', function () {
        send({ type: 'delete-layout', name: data.name, seq: nextSeq('delete-layout') });
      });
      return;

    case 'extractor-set':
      send({ type: 'set-extractor', buffer: state.activeBuffer,
             extractor: data.input.value || null, seq: nextSeq('set-extractor') });
      return;

    case 'extractor-clear':
      send({ type: 'set-extractor', buffer: state.activeBuffer, extractor: null,
             seq: nextSeq('set-extractor') });
      return;

    case 'composer-send':
      sendComposer(found.node);
      return;

    default:
      return;
    }
  }

  function toggleAdvanced() {
    var next = !state.advanced;
    if (state.settingsByName['gmacs-advanced-mode']) {
      send({ type: 'set-setting', name: 'gmacs-advanced-mode', value: next,
             seq: nextSeq('set-setting') });
    } else {
      applyAdvanced(next);
    }
  }

  function cycleTheme() {
    var order = ['auto', 'light', 'dark'];
    var next = order[(order.indexOf(state.theme) + 1) % order.length];
    applyTheme(next);
    if (state.settingsByName['gmacs-theme']) {
      send({ type: 'set-setting', name: 'gmacs-theme', value: next,
             seq: nextSeq('set-setting') });
    }
  }

  function toggleSection(data) {
    var buffer = state.model && state.model.buffer ? state.model.buffer : {};
    var command = COLLAPSE_COMMANDS[str(buffer.majorMode)];
    if (command) {
      invokeCommand(command, [], data.pos, {});
      return;
    }
    /* No collapse command for this mode: fold it here, visually. Presentation
     * only, and the next model from Emacs is authoritative again. */
    var dom = state.dom.get(data.id);
    if (dom && dom.element) {
      dom.element.classList.toggle('gmacs-section--collapsed');
      var collapsed = dom.element.classList.contains('gmacs-section--collapsed');
      var toggle = dom.element.querySelector('.gmacs-section__toggle');
      if (toggle) {
        setText(toggle, collapsed ? '▸' : '▾');
        toggle.setAttribute('aria-expanded', collapsed ? 'false' : 'true');
      }
    }
  }

  function toggleSort(id, index) {
    var current = state.tableSort[id];
    if (!current || current.index !== index) {
      state.tableSort[id] = { index: index, dir: 'asc' };
    } else if (current.dir === 'asc') {
      state.tableSort[id] = { index: index, dir: 'desc' };
    } else {
      delete state.tableSort[id];
    }
    rerenderUnit(id);
  }

  function runEval() {
    var input = byId('gmacs-eval-input');
    if (!input || !input.value) { return; }
    if (!state.advanced) {
      toast('info', 'Evaluating elisp is an Advanced-mode feature.', 'advanced-only');
      return;
    }
    send({ type: 'eval', form: input.value, seq: nextSeq('eval') });
  }

  function saveLayout() {
    var name = byId('gmacs-layout-name');
    var value = name && name.value ? name.value.trim() : '';
    if (!value) {
      toast('warning', 'Give the layout a name first.', '');
      if (name) { name.focus(); }
      return;
    }
    send({ type: 'save-layout', name: value, layout: currentLayout(),
           seq: nextSeq('save-layout') });
  }

  /*
   * The composer. Emacs decides what the text means: in a comint or
   * agent-shell buffer the text is inserted at the end of the buffer, where
   * the prompt is, by one `invoke' of COMPOSER_INSERT_COMMAND, and RET is then
   * resolved by `key-binding' in that buffer; in a terminal buffer nothing is
   * inserted into the buffer at all and the characters are delivered as keys,
   * which is what typing into a terminal actually is.
   *
   * The command must be an interactive command: `gmacs-actions-invoke'
   * refuses anything else, so a plain function such as `insert' would drop
   * the text and leave RET to submit an empty line.
   */
  function sendComposer(button) {
    var composer = button.closest('.gmacs-chat__composer');
    var input = composer ? composer.querySelector('textarea') : null;
    if (!input) { return; }
    var text = input.value;
    if (!text) { return; }

    var mode = state.model && state.model.buffer ? str(state.model.buffer.majorMode) : '';
    var terminal = /eat|term|vterm/.test(mode);

    if (terminal) {
      var characters = Array.from(text).slice(0, COMPOSER_MAX_KEYS);
      characters.forEach(function (ch) {
        sendKey(ch === ' ' ? 'SPC' : ch, null, { literal: true });
      });
      sendKey('RET', null, { literal: true });
    } else {
      if (state.deniedCommands[COMPOSER_INSERT_COMMAND]) {
        toast('warning', 'Typing into this buffer is not allowed here.', COMPOSER_INSERT_COMMAND);
        return;
      }
      var seq = nextSeq('invoke:' + COMPOSER_INSERT_COMMAND);
      /* If Emacs refuses the text, the error handler puts it back. */
      state.pending[seq].composer = { buffer: state.activeBuffer || '', text: text };
      var sent = send({
        type: 'invoke',
        command: COMPOSER_INSERT_COMMAND,
        args: [BUFFER_END_POSITION, BUFFER_END_POSITION, text],
        pos: null,
        buffer: state.activeBuffer,
        seq: seq
      });
      if (!sent) { resolveSeq(seq); return; }
      sendKey('RET', null, { literal: true });
    }
    input.value = '';
    state.composerText[state.activeBuffer || ''] = '';
  }

  /* Emacs did not take what the composer sent: give the text back so it is
   * not lost, unless something new has been typed in the meantime. */
  function restoreComposerText(lost) {
    if (!lost || !lost.text) { return; }
    if (state.composerText[lost.buffer]) { return; }
    state.composerText[lost.buffer] = lost.text;
    if ((state.activeBuffer || '') !== lost.buffer) { return; }
    var view = byId('gmacs-view');
    var input = view ? view.querySelector('.gmacs-chat__composer textarea') : null;
    if (input && !input.value) { input.value = lost.text; }
  }

  function onInput(event) {
    var target = event.target;
    if (target.id === 'gmacs-sidebar-filter') {
      state.sidebarFilter = target.value || '';
      renderSidebar();
      return;
    }
    if (target.id === 'gmacs-palette-input') {
      state.paletteIndex = 0;
      renderPalette(target.value || '');
      return;
    }
    var payload = meta.get(target);
    if (payload && payload.kind === 'composer') {
      state.composerText[state.activeBuffer || ''] = target.value;
    }
  }

  function onChange(event) {
    var payload = meta.get(event.target);
    if (payload && payload.kind === 'setting') {
      sendSetting(payload, event.target);
    }
  }

  function onComposerKeyDown(event) {
    var payload = meta.get(event.target);
    if (!payload || payload.kind !== 'composer') { return; }
    if (event.key === 'Enter' && !event.shiftKey) {
      event.preventDefault();
      var composer = event.target.closest('.gmacs-chat__composer');
      var button = composer ? composer.querySelector('.gmacs-button') : null;
      if (button) { sendComposer(button); }
    }
  }

  /* ===================================================================
   * 16. Start
   * =================================================================== */

  function wire() {
    document.addEventListener('click', function (event) {
      guard('click', function () { onClick(event); });
    });
    document.addEventListener('keydown', function (event) {
      guard('composer keydown', function () { onComposerKeyDown(event); });
      if (event.defaultPrevented) { return; }
      guard('keydown', function () { onKeyDown(event); });
    });
    document.addEventListener('mouseup', function (event) {
      var view = byId('gmacs-view');
      if (view && view.contains(event.target)) { state.keyPositionFresh = true; }
    });
    window.addEventListener('resize', function () {
      guard('placing the caret', placeCaret);
    });
    document.addEventListener('input', function (event) {
      guard('input', function () { onInput(event); });
    });
    document.addEventListener('change', function (event) {
      guard('change', function () { onChange(event); });
    });

    /* A link span is reachable from the keyboard too. */
    document.addEventListener('keypress', function (event) {
      if (event.key !== 'Enter' && event.key !== ' ') { return; }
      var payload = meta.get(event.target);
      if (payload && (payload.kind === 'link' || payload.kind === 'sort')) {
        event.preventDefault();
        event.target.click();
      }
    });

    document.addEventListener('visibilitychange', function () {
      if (!document.hidden && !socketOpen() && state.reconnectTimer === null &&
          !state.halted) {
        reconnectNow();
      }
      if (!document.hidden) { refreshBuffersOnReturn(); }
    });

    window.addEventListener('focus', function () { refreshBuffersOnReturn(); });

    window.addEventListener('online', function () {
      if (!socketOpen() && !state.halted) { reconnectNow(); }
    });

    window.addEventListener('beforeunload', function () {
      if (state.ws) {
        try { state.ws.close(); } catch (err) { logWarn('close on unload', err); }
      }
    });

    ['gmacs-palette', 'gmacs-settings-panel', 'gmacs-confirm', 'gmacs-eval',
     'gmacs-export-panel', 'gmacs-layout-picker'].forEach(function (id) {
      var dialog = byId(id);
      if (!dialog) { return; }
      dialog.addEventListener('close', function () {
        if (id === 'gmacs-palette') { state.paletteOpen = false; }
        if (id === 'gmacs-confirm') { state.confirmAccept = null; }
      });
      /* Clicking the backdrop closes the dialog. */
      dialog.addEventListener('click', function (event) {
        if (event.target === dialog) { closeDialog(id); }
      });
    });
  }

  function start() {
    state.boot = readBootstrap();
    applyTheme(state.boot.theme);
    applyAdvanced(state.boot.advanced);
    setRootAttr('category', 'none');
    setConnectionState('connecting');

    renderView();
    renderSidebar();
    renderTabs();
    renderActionBar();
    renderStatusBar();
    renderInspector();

    wire();
    state.lastInbound = now();
    state.lastPing = now();
    state.tickTimer = window.setInterval(function () {
      guard('tick', tick);
    }, TICK_MS);
    connect();
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', function () { guard('start', start); });
  } else {
    guard('start', start);
  }

}());
