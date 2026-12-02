/* flowchart-cards.js — tie each numbered flowchart node to its question card.
 *
 * Section 3 of every Step 3 domain page puts the question cards
 * (`.pma-node-card[data-pma-node]`, R/step3_node_cards.R) beside the chart
 * (`.pma-flowchart`, painted by www/flowchart.js, whose helpers this file
 * reads from window.pmaFlowchart). This file owns the link between the two:
 *
 *   - hovering or focusing a card shows its node's ring on the chart, and
 *     hovering or focusing a node marks its card (`is-linked`);
 *   - clicking a node, or Enter / Space on it, scrolls its card into view and
 *     moves focus to it. This replaced the 3.12.0 answer popover: every node
 *     now has a card, and the card holds the same widget the popover set;
 *   - sync(wrap), called by flowchart.js after every repaint, gives each
 *     card its route state: `is-on-route` with the edge the route took, or
 *     `is-unreached` and "Not reached on this route" (still editable), and
 *     fills a read-only card's answer from the lit edge, so the card and
 *     the chart cannot disagree. Before a rating there is no route and the
 *     cards say so.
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
  var hoverId = null;
  var focusId = null;

  function F() { return window.pmaFlowchart; }

  function cardOf(nodeId) {
    return document.querySelector('.pma-node-card[data-pma-node="' + nodeId + '"]');
  }
  function nodeOf(nodeId) {
    return document.querySelector('.pma-flowchart g[data-pma-node="' + nodeId + '"]');
  }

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

  function sync(wrap) {
    var fc = F();
    if (!fc) return;
    var steps = fc.parsed(wrap, 'data-pma-steps');
    var routed = fc.hasPath(wrap);
    for (var id in steps) {
      if (!Object.prototype.hasOwnProperty.call(steps, id)) continue;
      var card = cardOf(id);
      if (!card) continue;
      var r = fc.routeAt(wrap, id);
      var off = routed && !r.reached;
      card.classList.toggle('is-unreached', off);
      card.classList.toggle('is-on-route', routed && r.reached);
      setText(card.querySelector('.pma-node-status'),
        !routed ? 'No route yet: the flowchart lights up once the domain is rated.'
          : off ? 'Not reached on this route'
          : (r.answer ? 'On the route: ' + r.answer : 'On the route'));
      setText(card.querySelector('.pma-node-answer-value'),
        !routed ? 'not rated yet' : off ? 'not reached'
          : (r.answer || 'reached'));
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

  function prefersStill() {
    return window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  }

  function goToCard(nodeId) {
    var card = cardOf(nodeId);
    if (!card) return;
    card.scrollIntoView({ block: 'center', behavior: prefersStill() ? 'auto' : 'smooth' });
    try { card.focus({ preventScroll: true }); } catch (e) { card.focus(); }
  }

  function idFrom(target) {
    if (!target || !target.closest) return null;
    var card = target.closest('.pma-node-card[data-pma-node]');
    if (card) return card.getAttribute('data-pma-node');
    var g = target.closest('.pma-flowchart g[data-pma-node]');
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

  document.addEventListener('click', function (ev) {
    var g = ev.target && ev.target.closest &&
      ev.target.closest('.pma-flowchart g[data-pma-node]');
    if (g) goToCard(g.getAttribute('data-pma-node'));
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter' && ev.key !== ' ') return;
    var g = ev.target && ev.target.closest &&
      ev.target.closest('.pma-flowchart g[data-pma-node]');
    if (!g || ev.target !== g) return;
    ev.preventDefault();
    goToCard(g.getAttribute('data-pma-node'));
  });

  // This file can arrive after the first chart was painted (it is linked by
  // the chart's own dependency); sync the cards with what is on screen now.
  if (F()) F().paintAll();
})();
