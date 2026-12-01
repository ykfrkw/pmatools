/* step3-ui.js — the certainty summary panel's row clicks, and the open state
 * of each domain tab's "Why? Show the reasoning" <details>.
 *
 * Reads: `.pma-sum-row[data-key]` buttons rendered by
 * step3_summary_rows_ui() (R/step3_summary_panel.R), and
 * `details[data-pma-persist]` shells placed by step3_why_details()
 * (R/step3_verdict.R). Produces: input$grade_summary_jump (the domain key,
 * as an event) for step3_server() to switch tabs on, and a sessionStorage
 * record of which Why? panels the reviewer opened.
 *
 * The <details> shells are STATIC in step3_ui(), so a re-rating, which only
 * refills the outputs inside them, never closes one. What does throw them away
 * is app.R's step_body renderUI rebuilding the whole Step 3 body on a step
 * change; the stored state is what brings an open panel back after that.
 *
 * Same shape as flowchart.js: loaded with the Step 3 body, so it re-executes
 * on every rebuild. Document-level listeners are bound once, behind a flag on
 * `window`; the restore pass runs every time and is idempotent.
 */
(function () {
  'use strict';

  var KEY = 'pma-step3-open';

  function readStore() {
    try {
      return JSON.parse(window.sessionStorage.getItem(KEY) || '{}') || {};
    } catch (e) {
      return {};
    }
  }

  function writeStore(map) {
    try {
      window.sessionStorage.setItem(KEY, JSON.stringify(map));
    } catch (e) { /* storage blocked: the panel still works, unremembered */ }
  }

  function restore() {
    var map = readStore();
    var all = document.querySelectorAll('details[data-pma-persist]');
    for (var i = 0; i < all.length; i++) {
      var id = all[i].getAttribute('data-pma-persist');
      if (map[id] === true) all[i].open = true;
    }
  }

  if (!window.__pmaStep3UiBound) {
    window.__pmaStep3UiBound = true;

    // `toggle` does not bubble, so listen in the capture phase.
    document.addEventListener('toggle', function (ev) {
      var el = ev.target;
      if (!el || !el.getAttribute) return;
      var id = el.getAttribute('data-pma-persist');
      if (!id) return;
      var map = readStore();
      map[id] = el.open;
      writeStore(map);
      // Shiny treats outputs inside a closed <details> as hidden and only
      // re-checks on a `shown` event; send one so images and tables size to
      // the width they now have.
      if (el.open && window.jQuery) window.jQuery(el).trigger('shown');
    }, true);

    document.addEventListener('click', function (ev) {
      var btn = ev.target && ev.target.closest &&
        ev.target.closest('.pma-sum-row[data-key]');
      if (!btn || !window.Shiny || !window.Shiny.setInputValue) return;
      window.Shiny.setInputValue('grade_summary_jump',
        btn.getAttribute('data-key'), { priority: 'event' });
    });
  }

  restore();
  // Also after this tick: the script can run before the rest of the
  // rebuilt body has been inserted.
  window.setTimeout(restore, 0);
})();
