/* step3-ui.js — the certainty summary panel's row clicks, and the open state
 * of each domain page's remembered <details> (plots, flowchart, notes).
 *
 * Reads: `.pma-sum-row[data-key]` buttons rendered by
 * step3_summary_rows_ui() (R/step3_summary_panel.R), and
 * `details[data-pma-persist]` shells placed by step3_collapsible()
 * (R/step3_domain_page.R). Produces: input$grade_summary_jump (the domain key,
 * as an event) for step3_server() to switch tabs on, a sessionStorage
 * record of which of those the reviewer opened, aria-current on the row
 * of the selected tab (moved here, not by a server re-render, so keyboard
 * focus survives a row click), and the open/closed state of the panel's
 * one-line form below 768px (`.pma-sum-toggle`).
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
      // Both ways: a panel that starts open (the Inconsistency forest) must
      // stay shut after a rebuild if the reviewer shut it.
      if (map[id] === true) all[i].open = true;
      else if (map[id] === false) all[i].open = false;
    }
  }

  // The value of the selected #grade_tabs tab (Bootstrap 3 marks the <li>,
  // Bootstrap 5 the link itself).
  function activeTab() {
    var link = document.querySelector(
      '#grade_tabs a.active[data-value], #grade_tabs li.active > a[data-value]');
    return link ? link.getAttribute('data-value') : null;
  }

  // Moves aria-current between the summary rows without re-rendering them,
  // so a row the keyboard just activated keeps its focus.
  function markCurrent(tab) {
    if (tab === undefined) tab = activeTab();
    var rows = document.querySelectorAll('.pma-sum-row[data-tab]');
    for (var i = 0; i < rows.length; i++) {
      if (rows[i].getAttribute('data-tab') === tab) {
        rows[i].setAttribute('aria-current', 'page');
      } else {
        rows[i].removeAttribute('aria-current');
      }
    }
  }

  if (!window.__pmaStep3UiBound) {
    window.__pmaStep3UiBound = true;

    if (window.jQuery) {
      window.jQuery(document).on('shown.bs.tab', '#grade_tabs a', function () {
        markCurrent(this.getAttribute('data-value'));
      });
      // shiny:value fires before the new rows are inserted.
      window.jQuery(document).on('shiny:value', function (ev) {
        if (ev.name === 'cert_summary_rows') window.setTimeout(markCurrent, 0);
      });
    }

    // Below 768px the panel is one line; the toggle opens its body.
    document.addEventListener('click', function (ev) {
      var toggle = ev.target && ev.target.closest &&
        ev.target.closest('.pma-sum-toggle');
      if (!toggle) return;
      var panel = toggle.closest('.pma-cert-summary');
      if (!panel) return;
      var open = !panel.classList.contains('is-expanded');
      panel.classList.toggle('is-expanded', open);
      toggle.setAttribute('aria-expanded', open ? 'true' : 'false');
      toggle.textContent = open ? 'Hide' : 'Details';
    });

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
  window.setTimeout(function () { restore(); markCurrent(); }, 0);
})();
