/* flowchart.js — light up the branch a domain judgment actually took, number
 * the decision nodes, chip each with its state, and make each a button
 * that opens its detail panel.
 *
 * Every `.pma-flowchart` wrapper carries an inlined SVG (see pma_flowchart()
 * in R/judgment_display.R) plus three attributes:
 *
 *   data-pma-path   a space-separated list of element ids inside that SVG.
 *                   This file adds the class `pma-fc-on` to each of them;
 *                   www/shadcn.css does the rest, and does it with stroke
 *                   WIDTH as well as colour so the highlight survives a
 *                   black-and-white print.
 *   data-pma-steps  JSON from pma_flowchart_steps_json()
 *                   (R/step3_node_cards.R): every decision node's badge
 *                   ("Q1", "Q2", ...), title and kind. Each such node gets
 *                   the badge drawn on its corner, a state chip on its
 *                   bottom-right edge ("No · auto", "Yes · you", "Your
 *                   answer needed"; none off the route, where the node is
 *                   muted), a hidden ring (shown on hover, focus and while
 *                   its panel is open), and role="button" with the label
 *                   "Q2: <question>, <state>. Show details". Opening the
 *                   panel is www/flowchart-panels.js's.
 *   data-pma-nodes  JSON from pma_flowchart_nodes_json()
 *                   (R/flowchart_nodes.R): which nodes an existing Step 3
 *                   input answers, read here only to name the answer.
 *   data-pma-answers  JSON from pma_flowchart_node_answers()
 *                   (R/step3_node_answers.R): each node's answer on the
 *                   route, worded on the server, or what it would answer
 *                   if reached. Never read off the edge labels here.
 *   data-pma-pending  the node a question is waiting on, if any: on the
 *                   route though nothing of it is lit yet.
 *
 * The ids come from the package: each assessor records a `flow_path` fact
 * naming the nodes it traversed, and tests/testthat/test-flowchart-nodes.R
 * asserts those names exist in the figure. The SVG bytes are not rewritten;
 * only attributes, one badge and one ring per numbered node are added.
 *
 * SAME SHAPE AS required-fields.js, and for the same reason: Step 3's body is
 * rebuilt by renderUI, which throws the DOM away, so this file is loaded as
 * part of that body and re-executes on every rebuild. Everything here must
 * therefore be idempotent, and the document-level listeners are bound once,
 * behind a flag on `window`.
 */
(function () {
  'use strict';

  var ON = 'pma-fc-on';
  var STEP = 'pma-fc-step';
  var SVGNS = 'http://www.w3.org/2000/svg';

  // ----- Inputs, read through their own Shiny bindings --------------------
  // Page-level lookup for the Step 3 widgets a node names. These are HTML
  // ids outside any chart, unlike the SVG ids byId() resolves.
  function pageEl(id) {
    return document.querySelector('[id="' + id + '"]:not(svg *)');
  }

  function currentValue(id) {
    var el = pageEl(id);
    var jq = window.jQuery;
    if (!el || !jq) return null;
    var binding = jq(el).data('shiny-input-binding');
    if (!binding) return null;
    var v = binding.getValue(el);
    return (v === undefined || v === '') ? null : v;
  }

  // ----- Reading the chart ------------------------------------------------
  function parsed(wrap, attr) {
    var raw = wrap.getAttribute(attr) || '';
    var cache = wrap.__pmaParsed || (wrap.__pmaParsed = {});
    if (cache[attr] && cache[attr].raw === raw) return cache[attr].value;
    var value = {};
    if (raw) { try { value = JSON.parse(raw) || {}; } catch (e) { value = {}; } }
    cache[attr] = { raw: raw, value: value };
    return value;
  }

  function byId(wrap, id) {
    // Scoped to the wrapper: ids inside an inlined SVG are document-global.
    return id ? wrap.querySelector('[id="' + id + '"]') : null;
  }

  // A route exists once anything is lit, or once a question is waiting on
  // a node (data-pma-pending: the publication-bias wizard's current node).
  function hasPath(wrap) {
    return (wrap.getAttribute('data-pma-path') || '').trim().length > 0 ||
      !!wrap.getAttribute('data-pma-pending');
  }

  // Where the route stands at one node. Reached = lit OR pending; only a
  // node that is neither is off the route. The words come from the server
  // (data-pma-answers, R/step3_node_answers.R): `answer` on the route,
  // `if_reached` off it when the data say what the node would answer.
  function routeAt(wrap, nodeId) {
    var g = byId(wrap, nodeId);
    var pending = wrap.getAttribute('data-pma-pending') === nodeId;
    var a = parsed(wrap, 'data-pma-answers')[nodeId] || {};
    return {
      reached: !!(g && g.classList.contains(ON)) || pending,
      pending: pending,
      answer: a.answer || '',
      // A statement node (RoB's "appreciable evidence") has no Yes / No:
      // a few words for the chip and a sentence for its panel.
      statement: a.statement || '',
      detail: a.detail || '',
      // Who answered, from the rating (R/step3_node_attribution.R).
      by: a.by || '',
      byNote: a.by_note || '',
      ifReached: a.if_reached || ''
    };
  }

  // Who gave a reached node its answer, when the server did not say (a
  // chart rendered without `by`): "auto" (an input left on Auto, or a
  // question asked with nothing chosen yet), "you" (an input set by the
  // reviewer), "data" (a node the package computes).
  function answeredBy(wrap, nodeId, step) {
    var spec = parsed(wrap, 'data-pma-nodes')[nodeId];
    if (spec) {
      if (!pageEl(spec.input)) return 'you';
      var v = currentValue(spec.input);
      return (v === null || (spec.auto && v === spec.auto)) ? 'auto' : 'you';
    }
    return step && step.kind === 'derived' ? 'data' : '';
  }

  // The node's state, as its chip, its label and its list row word it:
  // kind is 'none' before a route, 'pending', 'off' (not reached) or 'on'.
  function nodeState(wrap, nodeId, step) {
    if (!hasPath(wrap)) return { kind: 'none', text: '' };
    var r = routeAt(wrap, nodeId);
    if (r.pending) return { kind: 'pending', text: 'Your answer needed' };
    if (!r.reached) return { kind: 'off', text: '', ifReached: r.ifReached };
    if (r.statement) return { kind: 'on', text: r.statement };
    var by = r.by || answeredBy(wrap, nodeId, step);
    if (by && r.byNote) by += ' (' + r.byNote + ')';
    var text = r.answer ? r.answer + (by ? ' · ' + by : '') : '';
    return { kind: 'on', text: text };
  }

  function nodeLabel(wrap, nodeId, step) {
    var s = nodeState(wrap, nodeId, step);
    var state = s.kind === 'none' ? 'not rated yet'
      : s.kind === 'off' ? 'not reached on this route'
      : (s.text || 'on the route');
    return step.badge + ': ' + step.title + ', ' + state + '. Show details';
  }

  // ----- Painting ---------------------------------------------------------
  function svgEl(name, attrs) {
    var el = document.createElementNS(SVGNS, name);
    for (var k in attrs) {
      if (Object.prototype.hasOwnProperty.call(attrs, k)) el.setAttribute(k, attrs[k]);
    }
    return el;
  }

  // The badge sits on the node's top-left corner and the ring just outside
  // its box; both are drawn once and survive a repaint. The ring goes first
  // so the node's own box and text stay on top of it.
  function decorate(g, badge) {
    if (g.querySelector('.pma-fc-badge')) return;
    var rect = g.querySelector('rect');
    if (!rect) return;
    var x = parseFloat(rect.getAttribute('x'));
    var y = parseFloat(rect.getAttribute('y'));
    var w = parseFloat(rect.getAttribute('width'));
    var h = parseFloat(rect.getAttribute('height'));
    g.insertBefore(svgEl('rect', {
      'class': 'pma-fc-ring', x: x - 6, y: y - 6, width: w + 12, height: h + 12,
      rx: 10, ry: 10, 'aria-hidden': 'true'
    }), g.firstChild);
    var mark = svgEl('g', { 'class': 'pma-fc-badge', 'aria-hidden': 'true' });
    mark.appendChild(svgEl('circle', { cx: x + 4, cy: y + 4, r: 16 }));
    var t = svgEl('text', { x: x + 4, y: y + 9, 'text-anchor': 'middle' });
    t.textContent = badge;
    mark.appendChild(t);
    g.appendChild(mark);
    // The state chip, straddling the box's bottom-right edge; its words
    // and width are set on every paint (paintChip).
    var chip = svgEl('g', { 'class': 'pma-fc-chip', 'aria-hidden': 'true' });
    chip.appendChild(svgEl('rect', { rx: 10, ry: 10, height: 20 }));
    chip.appendChild(svgEl('text', { 'text-anchor': 'middle' }));
    chip.__box = { x: x, y: y, w: w, h: h };
    g.appendChild(chip);
  }

  // Text width is estimated, not measured: a chart in a hidden tab measures
  // as zero, and the chip has to be right when the tab is opened.
  var CHIP_CHAR_PX = 6.6;
  var CHIP_PAD_PX = 18;
  var CHIP_MAX_CHARS = 44;
  function paintChip(g, state) {
    var chip = g.querySelector('.pma-fc-chip');
    if (!chip || !chip.__box) return;
    var text = state.text || '';
    if (text.length > CHIP_MAX_CHARS) text = text.slice(0, CHIP_MAX_CHARS - 1) + '…';
    chip.setAttribute('class', 'pma-fc-chip pma-fc-chip-' + state.kind);
    chip.style.display = text ? '' : 'none';
    if (!text) return;
    var b = chip.__box;
    var width = Math.round(text.length * CHIP_CHAR_PX + CHIP_PAD_PX);
    var left = b.x + b.w - width - 8;
    var top = b.y + b.h - 10;
    var rect = chip.querySelector('rect');
    rect.setAttribute('x', left); rect.setAttribute('y', top);
    rect.setAttribute('width', width);
    var t = chip.querySelector('text');
    t.setAttribute('x', left + width / 2); t.setAttribute('y', top + 14);
    t.textContent = text;
  }

  function paintSteps(wrap) {
    var steps = parsed(wrap, 'data-pma-steps');
    for (var id in steps) {
      if (!Object.prototype.hasOwnProperty.call(steps, id)) continue;
      var g = byId(wrap, id);
      if (!g) continue;
      decorate(g, steps[id].badge);
      var state = nodeState(wrap, id, steps[id]);
      paintChip(g, state);
      g.classList.add(STEP);
      g.classList.toggle('pma-fc-off', state.kind === 'off');
      g.classList.toggle('pma-fc-pending', state.kind === 'pending');
      g.setAttribute('tabindex', '0');
      g.setAttribute('role', 'button');
      g.setAttribute('data-pma-node', id);
      g.setAttribute('aria-label', nodeLabel(wrap, id, steps[id]));
    }
  }

  function paintOne(wrap) {
    var want = (wrap.getAttribute('data-pma-path') || '').split(/\s+/)
      .filter(function (s) { return s.length > 0; });

    // Clear first: the wrapper may be a re-render of a previous analysis
    // whose path went elsewhere, and a stale highlight is worse than none.
    var lit = wrap.querySelectorAll('.' + ON);
    for (var i = 0; i < lit.length; i++) lit[i].classList.remove(ON);

    for (var j = 0; j < want.length; j++) {
      var el = byId(wrap, want[j]);
      if (el && el.classList) el.classList.add(ON);
    }
    paintSteps(wrap);
    // The panels and the list follow the route the chart now shows.
    if (window.pmaFlowchartPanels) window.pmaFlowchartPanels.sync(wrap);
  }

  function paintAll() {
    var wraps = document.querySelectorAll('.pma-flowchart[data-pma-path]');
    for (var i = 0; i < wraps.length; i++) paintOne(wraps[i]);
  }

  // www/flowchart-panels.js works through these. Reassigned on every
  // execution, so it always reaches the current definitions.
  window.pmaFlowchart = {
    STEP: STEP, parsed: parsed, byId: byId, hasPath: hasPath,
    routeAt: routeAt, nodeState: nodeState, paintOne: paintOne, paintAll: paintAll
  };

  paintAll();

  // Bound once per page; the guard is what keeps repeated executions of this
  // file from stacking listeners.
  if (!window.pmaFlowchartBound) {
    window.pmaFlowchartBound = true;
    var jq = window.jQuery || window.$;
    var queued = false;
    var repaint = function () {
      if (queued) return;
      queued = true;
      setTimeout(function () { queued = false; window.pmaFlowchart.paintAll(); }, 0);
    };
    if (jq) {
      // Charts arrive inside uiOutputs that render after this script runs,
      // and an answer given in a panel changes its node's chip and label.
      jq(document).on('shiny:value shiny:inputchanged shiny:conditional',
                      repaint);
    }
  }
})();
