/* flowchart-dialog.js — "Open full size": a copy of a domain's flowchart
 * in a native <dialog> the size of the viewport.
 *
 * Section 3 of every Step 3 domain page (R/step3_domain_page.R) puts an
 * "Open full size" button (`[data-pma-fc-open]`) over the chart's scroll
 * box. This file shows a copy of that chart, chips and route included, in
 * one shared <dialog>; Esc or Close shuts it and focus returns to the
 * button. Inside the WordPress iframe the dialog is anchored at the chart
 * rather than the iframe's top. The copy is inert to the page: it carries
 * the class `pma-fc-copy` and no `data-pma-path`, so www/flowchart.js never
 * repaints it, and every `id` in it is stripped, so no id exists twice. A
 * node clicked in it is handed to www/flowchart-panels.js, which closes the
 * dialog through close(after) and opens that node's panel on the page.
 * Where the browser has no <dialog>, the button is hidden (class
 * `pma-no-dialog` on <html>, www/node-panels.css).
 *
 * Reads only the page's chart; writes nothing Shiny sees. Loaded once, in
 * <head>, with www/flowchart-panels.js (pma_ux_dependency(),
 * R/flowchart_nodes.R).
 *
 * THE ADMISSION RULE: what the full-size view shows or how it opens and
 * closes belongs here; anything about the panels, in flowchart-panels.js.
 */
(function () {
  'use strict';
  if (window.pmaFlowchartDialogBound) return;
  window.pmaFlowchartDialogBound = true;

  var CHART = '.pma-flowchart:not(.pma-fc-copy)';
  var supported = typeof HTMLDialogElement !== 'undefined';
  var embedded = window.parent !== window;
  var dialog = null;
  var dialogOpener = null;

  if (!supported) document.documentElement.classList.add('pma-no-dialog');

  function focusQuietly(el) {
    if (!el) return;
    try { el.focus({ preventScroll: true }); } catch (e) { el.focus(); }
  }

  function ensureDialog() {
    if (dialog) return dialog;
    dialog = document.createElement('dialog');
    dialog.className = 'pma-fc-dialog';
    dialog.setAttribute('aria-labelledby', 'pma-fc-dialog-title');
    dialog.innerHTML =
      '<div class="pma-fc-dialog-head"><h2 id="pma-fc-dialog-title">' +
      'Decision flowchart</h2><button type="button" ' +
      'class="btn btn-sm btn-secondary" data-pma-fc-close="true">Close</button>' +
      '</div><div class="pma-fc-dialog-body"></div>';
    dialog.addEventListener('close', function () {
      dialog.querySelector('.pma-fc-dialog-body').innerHTML = '';
      if (dialogOpener && document.contains(dialogOpener)) focusQuietly(dialogOpener);
      dialogOpener = null;
    });
    document.body.appendChild(dialog);
    return dialog;
  }

  // The copy: no data-pma-path (flowchart.js skips it) and no ids, which
  // the page's own chart already uses (svg ids, aria-describedby targets).
  function copyOf(chart) {
    var copy = chart.cloneNode(true);
    copy.classList.add('pma-fc-copy');
    copy.removeAttribute('data-pma-path');
    var withId = copy.querySelectorAll('[id]');
    for (var i = 0; i < withId.length; i++) withId[i].removeAttribute('id');
    var refs = copy.querySelectorAll('[aria-describedby], [aria-labelledby]');
    for (var j = 0; j < refs.length; j++) {
      refs[j].removeAttribute('aria-describedby');
      refs[j].removeAttribute('aria-labelledby');
    }
    return copy;
  }

  function openFull(btn) {
    var col = btn.closest('.pma-dp-col-chart');
    var chart = col && col.querySelector(CHART);
    if (!chart || !supported) return;
    if (window.pmaFlowchartPanels) window.pmaFlowchartPanels.close(false);
    var d = ensureDialog();
    d.querySelector('.pma-fc-dialog-body').replaceChildren(copyOf(chart));
    dialogOpener = btn;
    d.classList.toggle('is-embedded', embedded);
    var colTop = col.getBoundingClientRect().top + window.pageYOffset;
    d.style.top = embedded ? Math.max(0, colTop) + 'px' : '';
    d.showModal();
    focusQuietly(d.querySelector('[data-pma-fc-close]'));
  }

  window.pmaFlowchartDialog = {
    isOpen: function () { return !!(dialog && dialog.open); },
    contains: function (el) { return !!(dialog && dialog.open && dialog.contains(el)); },
    // Close without handing focus back to the button, then run `after`
    // (the panel that takes focus instead).
    close: function (after) {
      if (!dialog || !dialog.open) return;
      dialogOpener = null;
      dialog.close();
      if (after) window.setTimeout(after, 0);
    }
  };

  document.addEventListener('click', function (ev) {
    var t = ev.target;
    if (!t || !t.closest) return;
    var btn = t.closest('[data-pma-fc-open]');
    if (btn) { openFull(btn); return; }
    if (t.closest('[data-pma-fc-close]') && dialog) dialog.close();
  });
})();
