/* flowchart-panels.js — the flowchart is the answering surface: each
 * numbered decision node opens its detail panel.
 *
 * Section 3 of every Step 3 domain page (R/step3_domain_page.R) draws the
 * chart (`.pma-flowchart`, painted by www/flowchart.js, whose helpers this
 * file reads from window.pmaFlowchart) above a hidden set of panels, one
 * per node (`.pma-node-card[data-pma-node]`, R/step3_node_cards.R), each
 * holding that node's real input. This file opens one panel at a time (a
 * node's click / Enter / Space, or its button in "All questions as a
 * list"): beside the node on a section >= POPOVER_MIN_PX, flipped and
 * clamped inside the section (so inside the WordPress iframe), else under
 * the chart. Esc, the close button or a click outside closes it. It NEVER
 * copies or re-creates an input: a closed panel is only hidden, and the one
 * shared input (RoB's rationale, step3_movable()) is MOVED. sync(wrap),
 * called by flowchart.js after every repaint, writes route state, the
 * list's answers and the "Click Q2 on the chart to answer it." prompt, and
 * re-opens a panel the wizard re-rendered. "Open full size" shows a copy
 * of the chart in a native <dialog>. Loaded once, in <head>, through
 * pma_ux_dependency("flowchart-panels.js") (R/flowchart_nodes.R).
 *
 * THE ADMISSION RULE: painting the chart belongs in www/flowchart.js; what
 * opens, places or fills a node's panel belongs here.
 */
(function () {
  'use strict';
  if (window.pmaFlowchartPanelsBound) return;
  window.pmaFlowchartPanelsBound = true;

  var OPEN = 'is-open';
  var SELECTED = 'pma-fc-selected';
  var POPOVER_MIN_PX = 900;
  var POPOVER_MAX_PX = 420;
  var GAP_PX = 12;
  var CHART = '.pma-flowchart:not(.pma-fc-copy)';
  var embedded = window.parent !== window;
  var openId = null;
  var opener = null;

  function F() { return window.pmaFlowchart; }
  function cardOf(id) {
    return document.querySelector('.pma-node-card[data-pma-node="' + id + '"]');
  }
  function nodeOf(id) {
    return document.querySelector(CHART + ' g[data-pma-node="' + id + '"]');
  }
  function focusQuietly(el) {
    if (!el) return;
    try { el.focus({ preventScroll: true }); } catch (e) { el.focus(); }
  }
  function setText(el, text) {
    if (el && el.textContent !== text) el.textContent = text;
  }

  /* ---- Route state, list and prompt (after every repaint) -------------- */
  function sync(wrap) {
    var fc = F();
    if (!fc || wrap.classList.contains('pma-fc-copy')) return;
    var steps = fc.parsed(wrap, 'data-pma-steps');
    var routed = fc.hasPath(wrap);
    var prompt = '';
    for (var id in steps) {
      if (!Object.prototype.hasOwnProperty.call(steps, id)) continue;
      var s = fc.nodeState(wrap, id, steps[id]);
      var r = fc.routeAt(wrap, id);
      if (s.kind === 'pending' && !prompt) {
        prompt = 'Click ' + steps[id].badge + ' on the chart to answer it.';
      }
      var row = document.querySelector('[data-pma-list-node="' + id + '"]');
      setText(row, s.kind === 'none' ? 'not rated yet'
        : s.kind === 'off' ? 'not reached' : (s.text || 'on the route'));
      var card = cardOf(id);
      if (!card) continue;
      var off = s.kind === 'off';
      card.classList.toggle('is-unreached', off);
      card.classList.toggle('is-pending', s.kind === 'pending');
      card.classList.toggle('is-on-route', s.kind === 'on');
      setText(card.querySelector('.pma-node-status'),
        !routed ? 'No route yet: the flowchart lights up once the domain is rated.'
          : s.kind === 'pending' ? 'Your answer needed'
          : off ? 'Not reached on this route'
          : (r.answer ? 'On the route: ' + r.answer : 'On the route'));
      setText(card.querySelector('.pma-node-answer-value'),
        !routed ? 'not rated yet' : (r.answer || 'not recorded'));
      var ifr = card.querySelector('.pma-node-ifreached');
      if (ifr) {
        // The server writes ">=" in ASCII (R locales); print the symbol.
        var text = off && r.ifReached
          ? 'If reached: ' + r.ifReached.replace(/>=/g, '≥') : '';
        setText(ifr, text);
        ifr.hidden = !text;
      }
    }
    var col = wrap.closest('.pma-dp-col-chart');
    setText(col && col.querySelector('.pma-fc-prompt'), prompt);
    restore();
  }
  window.pmaFlowchartPanels = { sync: sync, open: openPanel, close: closePanel };

  function clamp(v, lo, hi) { return Math.max(lo, Math.min(v, hi)); }
  function unplace(card) { card.style.left = card.style.top = card.style.width = ''; }
  function place() {
    var card = openId && cardOf(openId);
    var pair = card && card.closest('.pma-dp-pair');
    if (!pair) return;
    var wide = pair.clientWidth >= POPOVER_MIN_PX;
    pair.classList.toggle('is-popover', wide);
    unplace(card);
    var g = nodeOf(openId);
    if (!wide || !g) return;
    var p = pair.getBoundingClientRect(), n = g.getBoundingClientRect();
    var pw = pair.clientWidth;
    var cw = Math.min(POPOVER_MAX_PX, pw - 2 * GAP_PX);
    card.style.width = cw + 'px';
    var ch = card.offsetHeight;
    var nl = n.left - p.left, nr = n.right - p.left;
    var nt = n.top - p.top, nb = n.bottom - p.top;
    var left, top;
    if (nr + GAP_PX + cw <= pw) {            // beside, to the right
      left = nr + GAP_PX; top = nt;
    } else if (nl - GAP_PX - cw >= 0) {      // beside, to the left
      left = nl - GAP_PX - cw; top = nt;
    } else {                                 // under the node
      left = clamp(nl, GAP_PX, pw - cw - GAP_PX); top = nb + GAP_PX;
    }
    top = clamp(top, 0, Math.max(0, pair.scrollHeight - ch));
    card.style.left = Math.round(left) + 'px';
    card.style.top = Math.round(top) + 'px';
  }

  function moveInto(card) {
    var slots = card.querySelectorAll('[data-pma-slot]');
    for (var i = 0; i < slots.length; i++) {
      var key = slots[i].getAttribute('data-pma-slot');
      var el = document.querySelector('[data-pma-movable="' + key + '"]');
      if (el && el.parentNode !== slots[i]) slots[i].appendChild(el);
    }
  }
  function moveHome() {
    var els = document.querySelectorAll('[data-pma-movable]');
    for (var i = 0; i < els.length; i++) {
      var home = document.querySelector(
        '[data-pma-home="' + els[i].getAttribute('data-pma-movable') + '"]');
      if (home && els[i].parentNode !== home) home.appendChild(els[i]);
    }
  }

  /* ---- Open and close ---------------------------------------------------- */
  function markSelected() {
    var old = document.querySelectorAll('.' + SELECTED);
    for (var i = 0; i < old.length; i++) old[i].classList.remove(SELECTED);
    var g = openId && nodeOf(openId);
    if (g) g.classList.add(SELECTED);
  }

  function openPanel(id, from) {
    var card = cardOf(id);
    if (!card) return;
    if (openId && openId !== id) closePanel(false);
    openId = id;
    opener = from || nodeOf(id);
    card.classList.add(OPEN);
    moveInto(card);
    markSelected();
    place();
    var behavior = window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches ? 'auto' : 'smooth';
    card.scrollIntoView({ block: 'nearest', behavior: behavior });
    focusQuietly(card);
  }

  function closePanel(returnFocus) {
    var card = openId && cardOf(openId);
    if (card) { card.classList.remove(OPEN); unplace(card); }
    var back = opener;
    openId = opener = null;
    moveHome();
    markSelected();
    if (returnFocus && back && document.contains(back)) focusQuietly(back);
  }

  // After a re-render (the wizard's panels, a repainted chart) the open
  // panel is a new element: open it again, in place, and keep focus in it.
  function restore() {
    if (!openId) return;
    var card = cardOf(openId);
    if (!card) { closePanel(false); return; }
    var lost = !document.activeElement || document.activeElement === document.body;
    if (!card.classList.contains(OPEN)) { card.classList.add(OPEN); moveInto(card); }
    if (opener && !document.contains(opener)) opener = nodeOf(openId);
    markSelected();
    place();
    if (lost) focusQuietly(card);
  }

  /* ---- Open full size ---------------------------------------------------- */
  var dialog = null;
  var dialogOpener = null;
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

  function openFull(btn) {
    var col = btn.closest('.pma-dp-col-chart');
    var chart = col && col.querySelector(CHART);
    if (!chart || typeof HTMLDialogElement === 'undefined') return;
    closePanel(false);
    var d = ensureDialog();
    // A copy, chips and route included: no data-pma-path, so flowchart.js
    // never repaints it, and the class keeps every lookup on the page chart.
    var copy = chart.cloneNode(true);
    copy.classList.add('pma-fc-copy');
    copy.removeAttribute('data-pma-path');
    d.querySelector('.pma-fc-dialog-body').replaceChildren(copy);
    dialogOpener = btn;
    d.classList.toggle('is-embedded', embedded);
    var colTop = col.getBoundingClientRect().top + window.pageYOffset;
    d.style.top = embedded ? Math.max(0, colTop) + 'px' : '';
    d.showModal();
    focusQuietly(d.querySelector('[data-pma-fc-close]'));
  }

  /* ---- Listeners ---------------------------------------------------------- */
  function nodeTarget(t) {
    return t && t.closest ? t.closest('.pma-flowchart g[data-pma-node]') : null;
  }
  function activateNode(g) {
    var id = g.getAttribute('data-pma-node');
    if (dialog && dialog.open && dialog.contains(g)) {
      // Closing hands focus back to the dialog's opener; open after that.
      dialogOpener = null;
      dialog.close();
      window.setTimeout(function () { openPanel(id, nodeOf(id)); }, 0);
      return;
    }
    if (openId === id) { closePanel(true); return; }
    openPanel(id, g);
  }

  document.addEventListener('click', function (ev) {
    var t = ev.target;
    if (!t || !t.closest) return;
    if (t.closest('[data-pma-fc-open]')) { openFull(t.closest('[data-pma-fc-open]')); return; }
    if (t.closest('[data-pma-fc-close]')) { if (dialog) dialog.close(); return; }
    if (t.closest('[data-pma-panel-close]')) { closePanel(true); return; }
    var listBtn = t.closest('[data-pma-open-node]');
    if (listBtn) {
      var id = listBtn.getAttribute('data-pma-open-node');
      var g = nodeOf(id);
      if (g) g.scrollIntoView({ block: 'center', inline: 'center' });
      openPanel(id, listBtn);
      return;
    }
    var node = nodeTarget(t);
    if (node) { activateNode(node); return; }
    // A click outside the open panel closes it. Not inside a dialog, and
    // not on an element a re-render just removed.
    if (openId && document.contains(t) && !t.closest('.pma-node-card.' + OPEN) &&
        !t.closest('dialog')) {
      closePanel(false);
    }
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key === 'Escape' && openId && !(dialog && dialog.open)) {
      closePanel(true);
      return;
    }
    if (ev.key !== 'Enter' && ev.key !== ' ') return;
    var g = nodeTarget(ev.target);
    if (!g || ev.target !== g) return;
    ev.preventDefault();
    activateNode(g);
  });
  window.addEventListener('resize', function () { if (openId) place(); });

  var jq = window.jQuery;
  if (jq) {
    // Any output may have re-rendered the open panel (the wizard) or moved
    // the node it sits beside; re-place once the DOM has settled.
    jq(document).on('shiny:value', function () { window.setTimeout(restore, 0); });
  }

  // This file can arrive after the first chart was painted (it is linked by
  // the chart's own dependency); sync with what is on screen now.
  if (F()) F().paintAll();
})();
