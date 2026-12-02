/* session.js — the browser half of Load session.
 *
 * R/session_server.R sends `pma-session-apply` with a list of {id, value} for
 * one step. This file puts each value into its widget THROUGH THE WIDGET'S OWN
 * SHINY BINDING (binding.receiveMessage, the path updateXxxInput() takes), so
 * the widget, the server's input$ and every observer agree, exactly as if the
 * reviewer had clicked.
 *
 * It works in rounds rather than once, because the widgets of a step do not
 * all exist at the same moment: the step body arrives after the message, the
 * arm-value selects are rebuilt from the treatment column, the threshold boxes
 * from the clinical question, and the publication-bias wizard shows one
 * question at a time. Each round applies every value whose widget exists and
 * does not hold it yet, waits for the server to settle, and checks again.
 * Rounds stop when everything holds or nothing changes. Then, if asked, it
 * presses one button (Run analysis), applies the `after` values (Step 2's
 * auto-rerun switch, held off until the button) and replies with
 * `input$pma_session_phase_done = {token, phase, unresolved}`.
 *
 * A value counts as restored if its widget holds it OR the server received it
 * (a `shiny:inputchanged` event carrying it): a wizard question that took
 * effect and was then replaced by the next question did its job.
 *
 * Loaded with the session controls (pma_session_controls_ui()); bound once,
 * behind a flag on `window`, because a rebuilt Step 4 re-executes it.
 */
(function () {
  'use strict';
  if (window.pmaSessionBound) return;
  window.pmaSessionBound = true;

  var MAX_ROUNDS = 8;

  function binding(el) {
    return window.jQuery ? window.jQuery(el).data('shiny-input-binding') : null;
  }

  function inputEl(id) {
    var el = document.getElementById(id);
    return el && binding(el) ? el : null;
  }

  function asText(v) {
    if (v === null || v === undefined) return '';
    if (typeof v === 'boolean') return v ? 'true' : 'false';
    return String(v);
  }

  // Widget values come back typed by the binding (numbers, booleans, arrays,
  // null), saved values come back typed by JSON; compare by meaning.
  function same(current, wanted) {
    if (Array.isArray(wanted) || Array.isArray(current)) {
      var a = Array.isArray(current) ? current : (current == null ? [] : [current]);
      var b = Array.isArray(wanted) ? wanted : [wanted];
      return JSON.stringify(a.map(asText)) === JSON.stringify(b.map(asText));
    }
    if (typeof wanted === 'number' || typeof current === 'number') {
      var x = parseFloat(current), y = parseFloat(wanted);
      if (isFinite(x) && isFinite(y)) return Math.abs(x - y) < 1e-9;
    }
    return asText(current) === asText(wanted);
  }

  function sleep(ms) {
    return new Promise(function (resolve) { setTimeout(resolve, ms); });
  }

  function busy() {
    return document.documentElement.classList.contains('shiny-busy');
  }

  // Long enough for text inputs' rate policy and Step 2's 500 ms debounce to
  // fire, then until the server reports idle twice in a row.
  async function settle() {
    await sleep(800);
    var start = Date.now();
    var quiet = 0;
    while (quiet < 2 && Date.now() - start < 20000) {
      await sleep(150);
      quiet = busy() ? 0 : quiet + 1;
    }
  }

  async function waitForAny(items, ms) {
    var start = Date.now();
    while (Date.now() - start < ms) {
      for (var i = 0; i < items.length; i++) {
        if (inputEl(items[i].id)) return;
      }
      await sleep(150);
    }
  }

  // id -> last value Shiny sent to the server during the current apply().
  var received = null;
  if (window.jQuery) {
    window.jQuery(document).on('shiny:inputchanged', function (event) {
      if (received && event.name) received[event.name] = event.value;
    });
  }

  function holds(it) {
    var el = inputEl(it.id);
    if (el && same(binding(el).getValue(el), it.value)) return true;
    return !!received && Object.prototype.hasOwnProperty.call(received, it.id) &&
      same(received[it.id], it.value);
  }

  async function applyItems(items) {
    items.forEach(function (it) {
      var el = inputEl(it.id);
      if (el) binding(el).receiveMessage(el, { value: it.value });
    });
    if (items.length) await settle();
  }

  async function apply(msg) {
    var items = (msg.inputs || []).slice();
    var reasons = {};
    received = {};
    await waitForAny(items, 8000);

    var pending = items;
    var idleRounds = 0;
    for (var round = 0; round < MAX_ROUNDS && pending.length; round++) {
      var changed = false;
      pending.forEach(function (it) {
        var el = inputEl(it.id);
        if (!el) { reasons[it.id] = 'not on screen'; return; }
        var b = binding(el);
        if (same(b.getValue(el), it.value)) return;
        b.receiveMessage(el, { value: it.value });
        reasons[it.id] = 'did not keep the saved value';
        changed = true;
      });
      await settle();
      pending = pending.filter(function (it) {
        if (holds(it)) {
          delete reasons[it.id];
          return false;
        }
        return true;
      });
      // Widgets that are absent may still be on their way (the wizard's
      // next question); give them two quiet rounds before giving up.
      idleRounds = changed ? 0 : idleRounds + 1;
      if (idleRounds >= 2) break;
    }

    if (msg.click) {
      var btn = document.getElementById(msg.click);
      if (btn) { btn.click(); await settle(); }
    }
    await applyItems(msg.after || []);
    received = null;

    var unresolved = pending.map(function (it) {
      return it.id + ' (' + (reasons[it.id] || 'not restored') + ')';
    });
    window.Shiny.setInputValue('pma_session_phase_done', {
      token: msg.token, phase: msg.phase, unresolved: unresolved
    }, { priority: 'event' });
  }

  function register() {
    window.Shiny.addCustomMessageHandler('pma-session-apply', function (msg) {
      apply(msg);
    });
  }

  if (window.Shiny && window.Shiny.addCustomMessageHandler) {
    register();
  } else if (window.jQuery) {
    // Shiny raises its lifecycle events through jQuery, not natively.
    window.jQuery(document).one('shiny:connected', register);
  }
})();
