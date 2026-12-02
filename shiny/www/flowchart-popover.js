/* flowchart-popover.js — the small dialog a clickable flowchart node opens.
 *
 * www/flowchart.js marks the decision nodes that answer an existing Step 3
 * input (class pma-fc-editable, role=button) and publishes its helpers on
 * window.pmaFlowchart. This file owns what happens when one is activated: a
 * popover with the question, what the chart computed, the route the chart
 * shows and the current answer, plus one button per choice (Auto / Yes /
 * No). A choice is set through the input's own Shiny binding; a choice other
 * than Auto moves focus to the rationale box the tab already has.
 *
 * Loaded once, in <head>, as part of pma_ux_dependency("flowchart-popover.js")
 * (R/flowchart_nodes.R), so its document listeners are bound once. The chart
 * itself is rebuilt by renderUI, which can throw away an open popover with
 * it; a popover no longer in the document is treated as closed.
 *
 * THE ADMISSION RULE: painting the chart belongs in www/flowchart.js; anything
 * that exists only while a popover is open belongs here.
 */
(function () {
  'use strict';
  if (window.pmaFlowchartPopoverBound) return;
  window.pmaFlowchartPopoverBound = true;

  function F() { return window.pmaFlowchart; }

  var openState = null;   // { pop, wrap, nodeId }

  // A re-render of the chart detaches the popover without closing it.
  function dropStale() {
    if (openState && !document.contains(openState.pop)) openState = null;
  }

  var openState = null;   // { pop, wrap, nodeId }

  function closePopover(returnFocus) {
    if (!openState) return;
    var st = openState;
    openState = null;
    if (st.pop.parentNode) st.pop.parentNode.removeChild(st.pop);
    var g = F().byId(st.wrap, st.nodeId);
    if (g) {
      g.classList.remove('pma-fc-open');
      g.setAttribute('aria-expanded', 'false');
      if (returnFocus && document.contains(g)) g.focus();
    }
  }

  function focusRationale(id) {
    var tries = 0;
    (function poll() {
      var box = F().pageEl(id);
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
    var spec = F().specOf(wrap)[nodeId];
    if (!spec) return;
    closePopover(false);
    if (!F().available(spec.input)) { F().paintOne(wrap); return; }

    var value = F().currentValue(spec.input);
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
    var computed = F().computedText(spec);
    meta.textContent = (computed ? computed + ' · ' : '') +
      'Route on the chart: ' + F().routeWord(wrap, spec) +
      ' · Answer: ' + F().choiceLabel(spec, value);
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
        F().setValue(spec.input, ch.value);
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

  function editableNode(target) {
    var fc = F();
    if (!fc || !target.closest) return null;
    return target.closest('.pma-flowchart .' + fc.EDITABLE);
  }

  document.addEventListener('click', function (ev) {
    dropStale();
    var g = editableNode(ev.target);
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
    dropStale();
    if (ev.key === 'Escape' && openState) {
      ev.preventDefault();
      closePopover(true);
      return;
    }
    if (ev.key !== 'Enter' && ev.key !== ' ') return;
    var g = editableNode(ev.target);
    if (!g || ev.target !== g) return;
    ev.preventDefault();
    openPopover(g.closest('.pma-flowchart'), g);
  });
})();
