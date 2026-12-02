/* flowchart.js — light up the branch a domain judgment actually took, and let
 * the reviewer answer a decision node from the chart itself.
 *
 * Every `.pma-flowchart` wrapper carries an inlined SVG (see pma_flowchart()
 * in R/judgment_display.R) plus two attributes:
 *
 *   data-pma-path   a space-separated list of element ids inside that SVG.
 *                   This file adds the class `pma-fc-on` to each of them;
 *                   www/shadcn.css does the rest, and does it with stroke
 *                   WIDTH as well as colour so the highlight survives a
 *                   black-and-white print.
 *   data-pma-nodes  JSON from pma_flowchart_nodes_json() (R/flowchart_nodes.R):
 *                   which decision nodes answer an EXISTING Step 3 input, the
 *                   choices that input offers, and the two edges whose lit
 *                   state says which way the route goes. Those nodes become
 *                   buttons (role, tabindex, aria-label, a pencil mark) that
 *                   open a small popover; its Auto / Yes / No buttons set the
 *                   same input through its own Shiny binding, exactly as a
 *                   click on the radio would. A node whose input is not on
 *                   the page (a publication-bias wizard question the wizard is
 *                   not standing on, a hidden conditional panel) is left
 *                   plain. Nothing here decides an answer.
 *
 * The ids come from the package: each assessor records a `flow_path` fact
 * naming the nodes it traversed, and tests/testthat/test-flowchart-nodes.R
 * asserts those names exist in the figure. The SVG bytes are not rewritten;
 * only attributes and one marker <text> per editable node are added.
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
  var EDITABLE = 'pma-fc-editable';
  var SVGNS = 'http://www.w3.org/2000/svg';

  // ----- Inputs, through their own Shiny bindings ------------------------
  // Page-level lookup for the Step 3 widgets and outputs a node names. These
  // are HTML ids outside any chart, unlike the SVG ids byId() resolves.
  function pageEl(id) {
    return document.querySelector('[id="' + id + '"]:not(svg *)');
  }

  function inputEl(id) {
    var el = pageEl(id);
    if (!el) return null;
    var jq = window.jQuery;
    if (!jq || !jq(el).data('shiny-input-binding')) return null;
    return el;
  }

  // Inside a conditionalPanel that is currently hidden: the question is not
  // asked on this route, so the chart must not answer it either.
  function hiddenByCondition(el) {
    for (var a = el; a && a !== document.body; a = a.parentElement) {
      if (a.classList && a.classList.contains('shiny-panel-conditional') &&
          window.getComputedStyle(a).display === 'none') return true;
    }
    return false;
  }

  function available(id) {
    var el = inputEl(id);
    return !!el && !hiddenByCondition(el);
  }

  function currentValue(id) {
    var el = inputEl(id);
    if (!el) return null;
    var v = window.jQuery(el).data('shiny-input-binding').getValue(el);
    return (v === undefined || v === '') ? null : v;
  }

  function setValue(id, value) {
    var el = inputEl(id);
    if (!el) return false;
    window.jQuery(el).data('shiny-input-binding')
      .receiveMessage(el, { value: value });
    return true;
  }
  window.pmaSetInputViaBinding = setValue;

  // ----- Reading the chart ------------------------------------------------
  function specOf(wrap) {
    var raw = wrap.getAttribute('data-pma-nodes') || '';
    if (wrap.__pmaNodesRaw === raw) return wrap.__pmaNodes;
    var parsed = {};
    if (raw) { try { parsed = JSON.parse(raw) || {}; } catch (e) { parsed = {}; } }
    wrap.__pmaNodesRaw = raw;
    wrap.__pmaNodes = parsed;
    return parsed;
  }

  function byId(wrap, id) {
    // Scoped to the wrapper: ids inside an inlined SVG are document-global.
    return id ? wrap.querySelector('[id="' + id + '"]') : null;
  }

  function routeWord(wrap, spec) {
    var y = byId(wrap, spec.yes_edge), n = byId(wrap, spec.no_edge);
    if (y && y.classList.contains(ON)) return 'Yes';
    if (n && n.classList.contains(ON)) return 'No';
    return 'not reached';
  }

  function choiceLabel(spec, value) {
    if (value === null) return 'unanswered';
    for (var i = 0; i < spec.choices.length; i++) {
      if (spec.choices[i].value === value) return spec.choices[i].label;
    }
    return String(value);
  }

  function computedText(spec) {
    if (!spec.computed) return '';
    var el = pageEl(spec.computed);
    return el ? (el.textContent || '').replace(/\s+/g, ' ').trim() : '';
  }

  function isManual(spec, value) {
    return value !== null && spec.auto !== undefined && value !== spec.auto;
  }

  function nodeLabel(wrap, spec) {
    var v = currentValue(spec.input);
    return spec.question + ' Current answer: ' + choiceLabel(spec, v) +
      (isManual(spec, v) ? ' (your own)' : '') +
      '. Route on the chart: ' + routeWord(wrap, spec) +
      '. Activate to change the answer.';
  }

  // ----- Painting ---------------------------------------------------------
  function addMark(g) {
    if (g.querySelector('.pma-fc-edit-mark')) return;
    var rect = g.querySelector('rect');
    if (!rect) return;
    var x = parseFloat(rect.getAttribute('x')) + parseFloat(rect.getAttribute('width')) - 8;
    var y = parseFloat(rect.getAttribute('y')) + 15;
    var t = document.createElementNS(SVGNS, 'text');
    t.setAttribute('class', 'pma-fc-edit-mark');
    t.setAttribute('x', String(x));
    t.setAttribute('y', String(y));
    t.setAttribute('text-anchor', 'end');
    t.setAttribute('aria-hidden', 'true');
    t.textContent = '✎';
    g.appendChild(t);
  }

  function paintNodes(wrap) {
    var nodes = specOf(wrap);
    for (var id in nodes) {
      if (!Object.prototype.hasOwnProperty.call(nodes, id)) continue;
      var g = byId(wrap, id), spec = nodes[id];
      if (!g) continue;
      if (available(spec.input)) {
        g.classList.add(EDITABLE);
        g.classList.toggle('pma-fc-manual', isManual(spec, currentValue(spec.input)));
        g.setAttribute('tabindex', '0');
        g.setAttribute('role', 'button');
        g.setAttribute('aria-haspopup', 'dialog');
        g.setAttribute('aria-label', nodeLabel(wrap, spec));
        addMark(g);
      } else {
        g.classList.remove(EDITABLE, 'pma-fc-manual');
        ['tabindex', 'role', 'aria-haspopup', 'aria-label'].forEach(function (a) {
          g.removeAttribute(a);
        });
        var mark = g.querySelector('.pma-fc-edit-mark');
        if (mark) mark.parentNode.removeChild(mark);
      }
    }
  }

  function paintOne(wrap) {
    var spec = wrap.getAttribute('data-pma-path') || '';
    var want = spec.split(/\s+/).filter(function (s) { return s.length > 0; });

    // Clear first: the wrapper may be a re-render of a previous analysis
    // whose path went elsewhere, and a stale highlight is worse than none.
    var lit = wrap.querySelectorAll('.' + ON);
    for (var i = 0; i < lit.length; i++) lit[i].classList.remove(ON);

    for (var j = 0; j < want.length; j++) {
      var el = byId(wrap, want[j]);
      if (el && el.classList) el.classList.add(ON);
    }
    paintNodes(wrap);
  }

  function paintAll() {
    var wraps = document.querySelectorAll('.pma-flowchart[data-pma-path]');
    for (var i = 0; i < wraps.length; i++) paintOne(wraps[i]);
  }

  // ----- The popover ------------------------------------------------------
  var openState = null;   // { pop, wrap, nodeId }

  function closePopover(returnFocus) {
    if (!openState) return;
    var st = openState;
    openState = null;
    if (st.pop.parentNode) st.pop.parentNode.removeChild(st.pop);
    var g = byId(st.wrap, st.nodeId);
    if (g) {
      g.classList.remove('pma-fc-open');
      g.setAttribute('aria-expanded', 'false');
      if (returnFocus && document.contains(g)) g.focus();
    }
  }

  function focusRationale(id) {
    var tries = 0;
    (function poll() {
      var box = pageEl(id);
      if (box) {
        for (var d = box.parentElement; d; d = d.parentElement) {
          if (d.tagName === 'DETAILS' && !d.open) d.open = true;
        }
      }
      if (box && box.offsetParent !== null) {
        if (!(box.value || '').trim()) {
          box.scrollIntoView({ block: 'center' });
          box.focus();
        }
        return;
      }
      if (++tries < 20) setTimeout(poll, 100);
    })();
  }

  function openPopover(wrap, g) {
    var nodeId = g.getAttribute('id');
    var spec = specOf(wrap)[nodeId];
    if (!spec) return;
    closePopover(false);
    if (!available(spec.input)) { paintOne(wrap); return; }

    var value = currentValue(spec.input);
    var pop = document.createElement('div');
    var qid = 'pma-fc-pop-q-' + nodeId;
    pop.className = 'pma-fc-popover';
    pop.setAttribute('role', 'dialog');
    pop.setAttribute('aria-labelledby', qid);

    var close = document.createElement('button');
    close.type = 'button';
    close.className = 'pma-fc-popover-close';
    close.setAttribute('aria-label', 'Close');
    close.textContent = '×';
    close.addEventListener('click', function () { closePopover(true); });
    pop.appendChild(close);

    var q = document.createElement('p');
    q.id = qid;
    q.className = 'pma-fc-popover-question';
    q.textContent = spec.question;
    pop.appendChild(q);

    var meta = document.createElement('p');
    meta.className = 'pma-fc-popover-meta';
    var computed = computedText(spec);
    meta.textContent = (computed ? computed + ' · ' : '') +
      'Route on the chart: ' + routeWord(wrap, spec) +
      ' · Answer: ' + choiceLabel(spec, value);
    pop.appendChild(meta);

    var row = document.createElement('div');
    row.className = 'pma-fc-popover-buttons';
    row.setAttribute('role', 'group');
    row.setAttribute('aria-label', 'Answer');
    var pressed = null;
    spec.choices.forEach(function (ch) {
      var b = document.createElement('button');
      b.type = 'button';
      b.textContent = ch.label;
      b.setAttribute('aria-pressed', ch.value === value ? 'true' : 'false');
      if (ch.value === value) pressed = b;
      b.addEventListener('click', function () {
        setValue(spec.input, ch.value);
        var needsReason = spec.rationale && ch.value !== spec.auto &&
          spec.auto !== undefined;
        closePopover(!needsReason);
        if (needsReason) focusRationale(spec.rationale);
      });
      row.appendChild(b);
    });
    pop.appendChild(row);

    if (spec.rationale && spec.auto !== undefined) {
      var note = document.createElement('p');
      note.className = 'pma-fc-popover-note';
      note.textContent = 'An answer other than Auto needs a written ' +
        'rationale; the box on this tab takes focus.';
      pop.appendChild(note);
    }

    wrap.appendChild(pop);
    var wr = wrap.getBoundingClientRect(), r = g.getBoundingClientRect();
    var left = Math.max(0, Math.min(r.left - wr.left,
                                    wr.width - pop.offsetWidth - 4));
    pop.style.left = left + 'px';
    pop.style.top = (r.bottom - wr.top + 6) + 'px';

    g.classList.add('pma-fc-open');
    g.setAttribute('aria-expanded', 'true');
    openState = { pop: pop, wrap: wrap, nodeId: nodeId };
    (pressed || row.querySelector('button')).focus();
  }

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
      setTimeout(function () { queued = false; paintAll(); }, 0);
    };
    if (jq) {
      // Charts arrive inside uiOutputs that render after this script runs,
      // and an answer given on the radio changes the label a node carries.
      jq(document).on('shiny:value shiny:inputchanged shiny:conditional',
                      repaint);
    }

    document.addEventListener('click', function (ev) {
      var g = ev.target.closest && ev.target.closest('.pma-flowchart .' + EDITABLE);
      if (g) {
        var wrap = g.closest('.pma-flowchart');
        if (openState && openState.nodeId === g.getAttribute('id')) {
          closePopover(true);
        } else {
          openPopover(wrap, g);
        }
        return;
      }
      if (openState && !openState.pop.contains(ev.target)) closePopover(false);
    });

    document.addEventListener('keydown', function (ev) {
      if (ev.key === 'Escape' && openState) {
        ev.preventDefault();
        closePopover(true);
        return;
      }
      if (ev.key !== 'Enter' && ev.key !== ' ') return;
      var g = ev.target.closest && ev.target.closest('.pma-flowchart .' + EDITABLE);
      if (!g || ev.target !== g) return;
      ev.preventDefault();
      openPopover(g.closest('.pma-flowchart'), g);
    });
  }
})();
