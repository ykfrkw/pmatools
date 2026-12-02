/* tour.js — the "Take a 60-second tour" walk-through. No dependencies.
 *
 * Reads: the hidden <ol id="pma-tour-steps"> that pma_tour_steps() builds in
 * R/app_shell.R. Each <li> carries data-step (wizard step 1-4), data-target
 * (a CSS selector list), data-title, and the body text. The copy itself is
 * EDU_COPY$tour (R/educational_copy.R).
 *
 * Produces: a spotlight around the target, and a dialog (role="dialog",
 * aria-modal) with the stop's text in an aria-live region. Moving between
 * wizard steps is done by clicking the stepper's own #step_jump_N links, so
 * the server sees an ordinary navigation and nothing else. A stop whose
 * target is absent or hidden after a short wait is skipped. When the tour
 * ends the reviewer is put back on the step they started from, and focus
 * goes back to the button that opened it.
 *
 * Keyboard: Esc closes, Left / Right arrows go back / forward, Tab is
 * trapped inside the dialog. Positions are in DOCUMENT coordinates, not
 * fixed, because inside the WordPress iframe the frame is as tall as the
 * content (see shell.css).
 */
(function () {
  'use strict';

  var STEP_WAIT_MS = 3000;
  var TARGET_WAIT_MS = 2500;
  var POLL_MS = 100;
  var PAD = 6;
  var tour = null;

  function reducedMotion() {
    return !!(window.matchMedia &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches);
  }

  function readStops() {
    var items = document.querySelectorAll('#pma-tour-steps > li');
    var out = [];
    for (var i = 0; i < items.length; i++) {
      out.push({
        step: parseInt(items[i].getAttribute('data-step'), 10) || 1,
        target: items[i].getAttribute('data-target'),
        tab: items[i].getAttribute('data-tab'),
        title: items[i].getAttribute('data-title'),
        body: items[i].textContent
      });
    }
    return out;
  }

  function currentStep() {
    var cur = document.querySelector('.pma-stepper .pma-step.current');
    var m = cur && cur.id ? cur.id.match(/step_jump_(\d+)/) : null;
    return m ? parseInt(m[1], 10) : 1;
  }

  function visibleMatch(selector) {
    var nodes;
    try { nodes = document.querySelectorAll(selector); } catch (e) { return null; }
    for (var i = 0; i < nodes.length; i++) {
      var r = nodes[i].getBoundingClientRect();
      if (r.width > 0 && r.height > 0) return nodes[i];
    }
    return null;
  }

  // Elapsed time, not a tick count: timers in a background tab are
  // throttled to one a second, and a counted timeout would stretch tenfold.
  function poll(test, timeout, done) {
    var started = Date.now();
    (function tick() {
      var result = test();
      if (result || Date.now() - started >= timeout) { done(result || null); return; }
      window.setTimeout(tick, POLL_MS);
    })();
  }

  function goToStep(n, done) {
    if (currentStep() === n) { done(); return; }
    var link = document.getElementById('step_jump_' + n);
    if (link) link.click();
    poll(function () { return currentStep() === n; }, STEP_WAIT_MS, function () { done(); });
  }

  // Opens a Step 3 tab by its data-value, through the tab's own link so
  // Bootstrap and Shiny both see an ordinary click.
  function openTab(value) {
    var links = document.querySelectorAll('#grade_tabs a[data-value]');
    for (var i = 0; i < links.length; i++) {
      if (links[i].getAttribute('data-value') !== value) continue;
      if (!links[i].classList.contains('active')) links[i].click();
      return;
    }
  }

  function el(tag, cls, text) {
    var node = document.createElement(tag);
    if (cls) node.className = cls;
    if (text) node.textContent = text;
    return node;
  }

  function build() {
    var backdrop = el('div', 'pma-tour-backdrop');
    var spot = el('div', 'pma-tour-spot');
    var dialog = el('div', 'pma-tour-dialog');
    dialog.setAttribute('role', 'dialog');
    dialog.setAttribute('aria-modal', 'true');
    dialog.setAttribute('aria-labelledby', 'pma-tour-title');
    dialog.setAttribute('aria-describedby', 'pma-tour-body');
    var live = el('div');
    live.setAttribute('aria-live', 'polite');
    live.setAttribute('aria-atomic', 'true');
    var count = el('p', 'pma-tour-count');
    var title = el('h2', 'pma-tour-title');
    title.id = 'pma-tour-title';
    var body = el('p', 'pma-tour-body');
    body.id = 'pma-tour-body';
    live.appendChild(count); live.appendChild(title); live.appendChild(body);
    var nav = el('div', 'pma-tour-nav');
    var close = el('button', 'btn btn-sm btn-secondary pma-tour-close', 'Close tour');
    var back = el('button', 'btn btn-sm btn-secondary', 'Back');
    var next = el('button', 'btn btn-sm btn-primary', 'Next');
    [close, back, next].forEach(function (b) { b.type = 'button'; nav.appendChild(b); });
    dialog.appendChild(live); dialog.appendChild(nav);
    // Kept out of sight until the first stop has a target to sit beside.
    spot.style.visibility = 'hidden';
    dialog.style.visibility = 'hidden';
    backdrop.addEventListener('click', end);
    close.addEventListener('click', end);
    back.addEventListener('click', function () { go(-1); });
    next.addEventListener('click', function () { go(1); });
    document.body.appendChild(backdrop);
    document.body.appendChild(spot);
    document.body.appendChild(dialog);
    return { backdrop: backdrop, spot: spot, dialog: dialog, count: count,
             title: title, body: body, back: back, next: next, close: close };
  }

  function place() {
    if (!tour || !tour.target) return;
    var r = tour.target.getBoundingClientRect();
    var sx = window.pageXOffset, sy = window.pageYOffset;
    var ui = tour.ui;
    ui.spot.style.top = (r.top + sy - PAD) + 'px';
    ui.spot.style.left = (r.left + sx - PAD) + 'px';
    ui.spot.style.width = (r.width + 2 * PAD) + 'px';
    ui.spot.style.height = (r.height + 2 * PAD) + 'px';

    var dw = ui.dialog.offsetWidth, dh = ui.dialog.offsetHeight;
    var docW = document.documentElement.clientWidth;
    var below = window.innerHeight - r.bottom >= dh + 16 || r.top < dh + 16;
    var top = below ? r.bottom + sy + PAD + 10 : r.top + sy - PAD - 10 - dh;
    var left = Math.min(Math.max(r.left + sx, sx + 16), sx + docW - dw - 16);
    ui.dialog.style.top = Math.max(top, 8) + 'px';
    ui.dialog.style.left = Math.max(left, 8) + 'px';
  }

  function render(i, target) {
    var stop = tour.stops[i];
    tour.i = i;
    tour.target = target;
    var ui = tour.ui;
    ui.count.textContent = 'Stop ' + (i + 1) + ' of ' + tour.stops.length;
    ui.title.textContent = stop.title;
    ui.body.textContent = stop.body;
    ui.back.disabled = i === firstIndex();
    ui.next.textContent = i === tour.stops.length - 1 ? 'Finish' : 'Next';
    target.scrollIntoView({ block: 'center', inline: 'nearest',
                            behavior: reducedMotion() ? 'auto' : 'smooth' });
    place();
    ui.spot.style.visibility = '';
    ui.dialog.style.visibility = '';
    window.setTimeout(place, reducedMotion() ? 0 : 400);
    ui.next.focus();
  }

  function firstIndex() { return tour.first === undefined ? 0 : tour.first; }

  function show(i, dir) {
    if (!tour) return;
    if (i < 0) { show(firstIndex(), 1); return; }
    if (i >= tour.stops.length) { end(); return; }
    var stop = tour.stops[i];
    var token = ++tour.token;
    goToStep(stop.step, function () {
      if (stop.tab) openTab(stop.tab);
      poll(function () { return visibleMatch(stop.target); }, TARGET_WAIT_MS,
        function (target) {
          if (!tour || token !== tour.token) return;
          if (!target) { show(i + dir, dir); return; }
          if (tour.first === undefined) tour.first = i;
          render(i, target);
        });
    });
  }

  function go(dir) {
    if (!tour) return;
    show(tour.i + dir, dir);
  }

  function focusables() {
    return Array.prototype.filter.call(
      tour.ui.dialog.querySelectorAll('button'),
      function (b) { return !b.disabled; });
  }

  function onKey(ev) {
    if (!tour) return;
    if (ev.key === 'Escape') { ev.preventDefault(); end(); return; }
    if (ev.key === 'ArrowRight') { ev.preventDefault(); go(1); return; }
    if (ev.key === 'ArrowLeft') {
      ev.preventDefault();
      if (tour.i > firstIndex()) go(-1);
      return;
    }
    if (ev.key === 'Tab') {
      var f = focusables();
      if (!f.length) return;
      var idx = f.indexOf(document.activeElement);
      var nextIdx = ev.shiftKey ? (idx <= 0 ? f.length - 1 : idx - 1)
                                : (idx === f.length - 1 ? 0 : idx + 1);
      ev.preventDefault();
      f[nextIdx].focus();
    }
  }

  function start(opener) {
    if (tour) return;
    var stops = readStops();
    if (!stops.length) return;
    tour = { stops: stops, i: 0, token: 0, opener: opener,
             startStep: currentStep(), ui: build() };
    document.documentElement.classList.add('pma-touring');
    document.addEventListener('keydown', onKey, true);
    window.addEventListener('resize', place);
    window.addEventListener('scroll', place, { passive: true });
    // Shiny keeps filling outputs in after a stop is shown, which moves the
    // target without any scroll or resize event; follow it.
    tour.follow = window.setInterval(place, 300);
    tour.ui.dialog.setAttribute('tabindex', '-1');
    tour.ui.dialog.focus();
    show(0, 1);
  }

  function end() {
    if (!tour) return;
    var t = tour;
    tour = null;
    window.clearInterval(t.follow);
    document.removeEventListener('keydown', onKey, true);
    window.removeEventListener('resize', place);
    window.removeEventListener('scroll', place);
    ['backdrop', 'spot', 'dialog'].forEach(function (k) {
      if (t.ui[k].parentNode) t.ui[k].parentNode.removeChild(t.ui[k]);
    });
    document.documentElement.classList.remove('pma-touring');
    goToStep(t.startStep, function () {
      var back = t.opener && document.body.contains(t.opener) ? t.opener
        : document.querySelector('[data-pma-tour-start]');
      if (back) back.focus();
    });
  }

  document.addEventListener('click', function (ev) {
    var btn = ev.target && ev.target.closest &&
      ev.target.closest('[data-pma-tour-start]');
    if (btn) start(btn);
  });

  window.pmaTour = { start: function () { start(null); }, end: end };
})();
