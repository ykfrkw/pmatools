/* flowchart-cards.js — tie each numbered flowchart node to its question card.
 *
 * Section 3 of every Step 3 domain page puts the chart (`.pma-flowchart`,
 * painted by www/flowchart.js, whose helpers this file reads from
 * window.pmaFlowchart) above the question cards
 * (`.pma-node-card[data-pma-node]`, R/step3_node_cards.R). This file owns
 * the link between the two:
 *
 *   - hovering or focusing a card shows its node's ring on the chart, and
 *     hovering or focusing a node marks its card (`is-linked`);
 *   - clicking a node, or Enter / Space on it, scrolls its card into view and
 *     moves focus to it (this replaced the 3.12.0 answer popover);
 *   - pressing a card's Q badge (`[data-pma-show-node]`) scrolls the chart,
 *     sideways too inside its scroll box, to the node, focuses it and
 *     pulses its ring (`pma-fc-pulse`);
 *   - "Open full size" (`[data-pma-fc-open]`) shows a copy of the chart in a
 *     native <dialog>; Esc or Close shuts it and focus goes back to the
 *     button. Inside the WordPress iframe, which is as tall as the page, the
 *     dialog is anchored at the chart rather than at the frame's top;
 *   - sync(wrap), called by flowchart.js after every repaint, gives each
 *     card its route state from window.pmaFlowchart.routeAt(): "Your answer
 *     needed" (`is-pending`: the node a question waits on), "On the route:
 *     <answer>" (`is-on-route`), or "Not reached on this route"
 *     (`is-unreached`, muted, still editable), with "If reached: ..." when
 *     the server says what a computed node would answer. Before a rating
 *     there is no route and the cards say so. The answers are worded on the
 *     server (R/step3_node_answers.R); nothing here reads an edge label.
 *
 * Loaded once, in <head>, as pma_ux_dependency("flowchart-cards.js")
 * (R/flowchart_nodes.R), so its listeners are bound once; the chart is
 * rebuilt by renderUI, so the highlight is re-applied on every sync rather
 * than held on DOM nodes.
 *
 * THE ADMISSION RULE: painting the chart belongs in www/flowchart.js; what
 * connects a node to its card, or paints a card from the chart, belongs here.
 */
(function () {
  'use strict';
  if (window.pmaFlowchartCardsBound) return;
  window.pmaFlowchartCardsBound = true;

  var HL = 'pma-fc-hl';
  var LINKED = 'is-linked';
  var PULSE = 'pma-fc-pulse';
  var PULSE_MS = 1800;
  var CHART = '.pma-flowchart:not(.pma-fc-copy)';
  var hoverId = null;
  var focusId = null;
  var embedded = window.parent !== window;

  function F() { return window.pmaFlowchart; }

  function cardOf(nodeId) {
    return document.querySelector('.pma-node-card[data-pma-node="' + nodeId + '"]');
  }
  function nodeOf(nodeId) {
    return document.querySelector(CHART + ' g[data-pma-node="' + nodeId + '"]');
  }
  function prefersStill() {
    return window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  }
  function behavior() { return prefersStill() ? 'auto' : 'smooth'; }

  function apply() {
    var old = document.querySelectorAll('.' + HL + ', .pma-node-card.' + LINKED);
    for (var i = 0; i < old.length; i++) old[i].classList.remove(HL, LINKED);
    [hoverId, focusId].forEach(function (id) {
      if (!id) return;
      var g = nodeOf(id), card = cardOf(id);
      if (g) g.classList.add(HL);
      if (card) card.classList.add(LINKED);
    });
  }

  function setText(el, text) {
    if (el && el.textContent !== text) el.textContent = text;
  }

  function statusText(routed, r) {
    if (!routed) return 'No route yet: the flowchart lights up once the domain is rated.';
    if (r.pending) return 'Your answer needed';
    if (!r.reached) return 'Not reached on this route';
    return r.answer ? 'On the route: ' + r.answer : 'On the route';
  }

  function sync(wrap) {
    var fc = F();
    if (!fc || wrap.classList.contains('pma-fc-copy')) return;
    var steps = fc.parsed(wrap, 'data-pma-steps');
    var routed = fc.hasPath(wrap);
    for (var id in steps) {
      if (!Object.prototype.hasOwnProperty.call(steps, id)) continue;
      var card = cardOf(id);
      if (!card) continue;
      var r = fc.routeAt(wrap, id);
      var off = routed && !r.reached;
      card.classList.toggle('is-unreached', off);
      card.classList.toggle('is-pending', routed && r.pending);
      card.classList.toggle('is-on-route', routed && r.reached && !r.pending);
      setText(card.querySelector('.pma-node-status'), statusText(routed, r));
      // Off the route the stylesheet hides a computed card's answer line;
      // on it the answer is the server's, and never a bare "reached".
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
    // A re-rendered chart takes a focused node with it; put focus back on
    // the node's replacement rather than dropping it on <body>.
    var active = document.activeElement;
    if (focusId && (!active || active === document.body)) {
      var g = nodeOf(focusId);
      if (g && wrap.contains(g)) {
        try { g.focus({ preventScroll: true }); } catch (e) { /* old browser */ }
      }
    }
    apply();
  }
  window.pmaFlowchartCards = { sync: sync };

  function focusQuietly(el) {
    try { el.focus({ preventScroll: true }); } catch (e) { el.focus(); }
  }

  function goToCard(nodeId) {
    var card = cardOf(nodeId);
    if (!card) return;
    card.scrollIntoView({ block: 'center', behavior: behavior() });
    focusQuietly(card);
  }

  // Badge -> node: bring the node into view (inline: 'center' also scrolls
  // the chart's own sideways box), focus it, and pulse its ring.
  function showNode(nodeId) {
    var g = nodeOf(nodeId);
    if (!g) return;
    g.scrollIntoView({ block: 'center', inline: 'center', behavior: behavior() });
    focusQuietly(g);
    g.classList.remove(PULSE);
    void g.getBoundingClientRect();
    g.classList.add(PULSE);
    window.setTimeout(function () { g.classList.remove(PULSE); }, PULSE_MS);
  }

  /* ---- Open full size -------------------------------------------------- */
  var dialog = null;
  var opener = null;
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
      if (opener && document.contains(opener)) focusQuietly(opener);
      opener = null;
    });
    document.body.appendChild(dialog);
    return dialog;
  }

  function openFull(btn) {
    var col = btn.closest('.pma-dp-col-chart');
    var chart = col && col.querySelector(CHART);
    if (!chart || typeof HTMLDialogElement === 'undefined') return;
    var d = ensureDialog();
    // A copy: no data-pma-path, so flowchart.js never repaints it, and the
    // class keeps the card links pointing at the chart on the page. Its
    // nodes still lead to their cards (the dialog closes first).
    var copy = chart.cloneNode(true);
    copy.classList.add('pma-fc-copy');
    copy.removeAttribute('data-pma-path');
    var body = d.querySelector('.pma-fc-dialog-body');
    body.innerHTML = '';
    body.appendChild(copy);
    opener = btn;
    d.classList.toggle('is-embedded', embedded);
    d.style.top = embedded
      ? Math.max(0, col.getBoundingClientRect().top + window.pageYOffset) + 'px'
      : '';
    d.showModal();
    var close = d.querySelector('[data-pma-fc-close]');
    if (close) focusQuietly(close);
  }

  /* ---- Listeners -------------------------------------------------------- */
  function idFrom(target) {
    if (!target || !target.closest) return null;
    var card = target.closest('.pma-node-card[data-pma-node]');
    if (card) return card.getAttribute('data-pma-node');
    var g = target.closest(CHART + ' g[data-pma-node]');
    return g ? g.getAttribute('data-pma-node') : null;
  }

  document.addEventListener('mouseover', function (ev) {
    var id = idFrom(ev.target);
    if (id === hoverId) return;
    hoverId = id;
    apply();
  });
  document.addEventListener('focusin', function (ev) {
    var id = idFrom(ev.target);
    if (id === focusId) return;
    focusId = id;
    apply();
  });
  document.addEventListener('focusout', function () {
    window.setTimeout(function () {
      var id = idFrom(document.activeElement);
      if (id === focusId) return;
      focusId = id;
      apply();
    }, 0);
  });

  function nodeTarget(t) {
    return t && t.closest ? t.closest('.pma-flowchart g[data-pma-node]') : null;
  }
  function activateNode(g) {
    var id = g.getAttribute('data-pma-node');
    if (dialog && dialog.open && dialog.contains(g)) {
      // Closing hands focus back to whatever had it before; move on after.
      opener = null;
      dialog.close();
      window.setTimeout(function () { goToCard(id); }, 0);
      return;
    }
    goToCard(id);
  }

  document.addEventListener('click', function (ev) {
    var t = ev.target;
    if (!t || !t.closest) return;
    var badge = t.closest('[data-pma-show-node]');
    if (badge) { ev.preventDefault(); showNode(badge.getAttribute('data-pma-show-node')); return; }
    var open = t.closest('[data-pma-fc-open]');
    if (open) { openFull(open); return; }
    if (t.closest('[data-pma-fc-close]')) { if (dialog) dialog.close(); return; }
    var g = nodeTarget(t);
    if (g) activateNode(g);
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter' && ev.key !== ' ') return;
    var g = nodeTarget(ev.target);
    if (!g || ev.target !== g) return;
    ev.preventDefault();
    activateNode(g);
  });

  // This file can arrive after the first chart was painted (it is linked by
  // the chart's own dependency); sync the cards with what is on screen now.
  if (F()) F().paintAll();
})();
