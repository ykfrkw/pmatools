/* shell.js — client behaviour of the page shell built by R/app_shell.R.
 *
 * Does six things, none of which talks to the server:
 *   1. light only: keeps data-bs-theme="light" on <html> (the boot script
 *      sets it first) and removes any old theme choice from localStorage.
 *      There is no dark mode and no toggle since 3.14.0;
 *   2. connection: adds `pma-connected` to <html> on shiny:connected, which
 *      shell.css uses to hide #pma-splash; `pma-splash-slow` if that has not
 *      happened after the splash's data-slow-ms (offers a reload); and on
 *      shiny:disconnected after a connection, un-hides #pma-disconnect;
 *   3. busy indicator: once Shiny has been busy for BUSY_DELAY_MS, puts
 *      `pma-busy-on` on <html> (the top bar and the pill show) and writes
 *      "Calculating…" into the pill's role="status" text, which is emptied
 *      again on shiny:idle. When the page is embedded (the WordPress iframe
 *      is as tall as the page, so a fixed pill would sit at the top of a
 *      frame scrolled out of view) the pill is placed instead just above the
 *      control the reviewer last clicked or focused, which is on screen;
 *   4. Run analysis: a click on #run_ma puts `pma-btn-busy` and
 *      aria-busy="true" on the button (busy.css draws an inline spinner)
 *      until Shiny next goes idle after being busy, or RUN_MAX_MS passes;
 *   5. banner: the "Before you start" dismiss button sets
 *      `pma-intro-dismissed` and localStorage 'pma-intro-dismissed';
 *   6. tab strip and header menus: keeps the active tab of a card's
 *      .nav-tabs scrolled into view with fade edges (.pma-fade-left /
 *      -right), and closes an open header <details> (the Session menu,
 *      R/session_server.R) on Esc -- focus back to its <summary> -- and on a
 *      click outside it.
 *
 * Depends on: the boot script in R/app_shell.R (first paint), jQuery for
 * Shiny's events (shiny:* are jQuery events and never reach a native
 * listener — see embed-height.js). Every storage access is in try/catch.
 * Loaded once in <head>; all listeners are delegated on document.
 */
(function () {
  'use strict';

  var THEME_KEY = 'pma-theme';
  var INTRO_KEY = 'pma-intro-dismissed';
  var BUSY_DELAY_MS = 300;
  var RUN_BUTTON = '#run_ma';
  var RUN_MAX_MS = 60000;
  // Written into the pill's live region only while busy, so a screen reader
  // hears it once per wait and never on page load.
  var BUSY_TEXT = 'Calculating\u2026';
  var root = document.documentElement;
  var embedded = window.parent !== window;

  function store(key, value) {
    try { window.localStorage.setItem(key, value); } catch (e) { /* blocked */ }
  }
  function load(key) {
    try { return window.localStorage.getItem(key); } catch (e) { return null; }
  }

  /* ---- 1. Light only --------------------------------------------------- */
  function forceLight() {
    root.setAttribute('data-bs-theme', 'light');
    root.removeAttribute('data-theme');
    try { window.localStorage.removeItem(THEME_KEY); } catch (e) { /* blocked */ }
  }

  /* ---- 5. Banner ------------------------------------------------------- */
  function dismissIntro(btn) {
    root.classList.add('pma-intro-dismissed');
    store(INTRO_KEY, '1');
    // The banner, and the focus with it, is about to disappear: hand focus
    // to the step heading so a keyboard user is not dropped on <body>.
    var heading = document.querySelector('#pma-main .pma-step-header h2');
    if (heading && btn && btn === document.activeElement) {
      heading.setAttribute('tabindex', '-1');
      heading.focus();
    }
  }

  // The last control the reviewer used, for placing the pill when embedded.
  var lastTarget = null;
  var runBusy = null;

  document.addEventListener('click', function (ev) {
    var t = ev.target && ev.target.closest ? ev.target : null;
    if (!t) return;
    lastTarget = t;
    var run = t.closest(RUN_BUTTON);
    if (run) {
      markRun(false);
      // A click that never makes Shiny busy (a validation stop before any
      // work) must not leave the button spinning: clear it after a cap.
      runBusy = { btn: run, seenBusy: false,
                  timer: window.setTimeout(function () { markRun(false); },
                                           RUN_MAX_MS) };
      markRun(true);
    }
    var dismiss = t.closest('[data-pma-intro-dismiss]');
    if (dismiss) { dismissIntro(dismiss); return; }
    if (t.closest('[data-pma-reload]')) { window.location.reload(); return; }
  });
  document.addEventListener('focusin', function (ev) { lastTarget = ev.target; });

  /* ---- 6. Header dropdowns --------------------------------------------- */
  var MENU_SELECTOR = '.pma-header-tools details[open]';
  document.addEventListener('click', function (ev) {
    var open = document.querySelectorAll(MENU_SELECTOR);
    for (var i = 0; i < open.length; i++) {
      if (!open[i].contains(ev.target)) open[i].removeAttribute('open');
    }
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Escape') return;
    var open = document.querySelectorAll(MENU_SELECTOR);
    for (var i = 0; i < open.length; i++) {
      var hadFocus = open[i].contains(document.activeElement);
      open[i].removeAttribute('open');
      var summary = open[i].querySelector('summary');
      if (summary && hadFocus) summary.focus();
    }
  });

  /* ---- 6. Tab strip ---------------------------------------------------- */
  function updateFades(list) {
    var max = list.scrollWidth - list.clientWidth;
    list.classList.toggle('pma-fade-left', max > 1 && list.scrollLeft > 1);
    list.classList.toggle('pma-fade-right', max > 1 && list.scrollLeft < max - 1);
  }
  // Horizontal only: scrollIntoView would also scroll the page vertically.
  function revealActive(list) {
    var active = list.querySelector('.nav-link.active, li.active > a');
    if (active) {
      var item = active.closest('li') || active;
      var left = item.offsetLeft - list.offsetLeft;
      var right = left + item.offsetWidth;
      if (left < list.scrollLeft || right > list.scrollLeft + list.clientWidth) {
        list.scrollLeft = left - (list.clientWidth - item.offsetWidth) / 2;
      }
    }
    updateFades(list);
  }
  function refreshTabStrips() {
    var lists = document.querySelectorAll('.pma-card .nav-tabs');
    for (var i = 0; i < lists.length; i++) {
      if (!lists[i].__pmaFade) {
        lists[i].__pmaFade = true;
        lists[i].addEventListener('scroll', function () { updateFades(this); },
                                  { passive: true });
      }
      revealActive(lists[i]);
    }
  }
  window.addEventListener('resize', refreshTabStrips);

  /* ---- 3 + 4. Busy indicator and the Run analysis button --------------- */
  function markRun(on) {
    if (!runBusy) return;
    var btn = document.contains(runBusy.btn) ? runBusy.btn
      : document.querySelector(RUN_BUTTON);
    if (btn) {
      btn.classList.toggle('pma-btn-busy', on);
      if (on) btn.setAttribute('aria-busy', 'true');
      else btn.removeAttribute('aria-busy');
    }
    if (!on) { window.clearTimeout(runBusy.timer); runBusy = null; }
  }

  // Embedded: absolute, in document coordinates, just above the control
  // last used (or the top of the page if it is gone). Not embedded: the
  // stylesheet's fixed top-centre position, so clear any inline one.
  function placePill(pill) {
    if (!embedded) { pill.style.top = ''; pill.classList.remove('pma-busy-pill-anchored'); return; }
    var anchor = lastTarget && document.contains(lastTarget) ? lastTarget : null;
    var top = 8;
    if (anchor && anchor.getBoundingClientRect) {
      var r = anchor.getBoundingClientRect();
      top = Math.max(8, r.top + window.pageYOffset - 44);
    }
    pill.classList.add('pma-busy-pill-anchored');
    pill.style.top = top + 'px';
  }

  var busyTimer = null;
  function busyOn() {
    if (runBusy) runBusy.seenBusy = true;
    if (busyTimer) return;
    busyTimer = window.setTimeout(function () {
      var pill = document.getElementById('pma-busy-pill');
      if (pill) {
        placePill(pill);
        var text = document.getElementById('pma-busy-text');
        if (text) text.textContent = BUSY_TEXT;
      }
      root.classList.add('pma-busy-on');
    }, BUSY_DELAY_MS);
  }
  function busyOff() {
    if (busyTimer) { window.clearTimeout(busyTimer); busyTimer = null; }
    root.classList.remove('pma-busy-on');
    var text = document.getElementById('pma-busy-text');
    if (text) text.textContent = '';
    if (runBusy && runBusy.seenBusy) markRun(false);
  }

  /* ---- 2. Connection --------------------------------------------------- */
  var everConnected = false;
  function connected() {
    everConnected = true;
    root.classList.add('pma-connected');
    root.classList.remove('pma-splash-slow');
  }
  function disconnected() {
    busyOff();
    markRun(false);
    if (!everConnected) return;
    var notice = document.getElementById('pma-disconnect');
    if (notice) notice.hidden = false;
  }
  function armSlowSplash() {
    var splash = document.getElementById('pma-splash');
    var ms = splash ? parseInt(splash.getAttribute('data-slow-ms'), 10) : NaN;
    if (!(ms > 0)) return;
    window.setTimeout(function () {
      if (!everConnected) root.classList.add('pma-splash-slow');
    }, ms);
  }

  var shinyBound = false;
  function bindShiny() {
    var $ = window.jQuery;
    if (!$ || shinyBound) return;
    shinyBound = true;
    $(document).on('shiny:connected', connected);
    $(document).on('shiny:busy', busyOn);
    $(document).on('shiny:idle', busyOff);
    $(document).on('shiny:disconnected', disconnected);
    $(document).on('shown.bs.tab', '.pma-card .nav-tabs a', function () {
      var list = this.closest('.nav-tabs');
      if (list) revealActive(list);
    });
    $(document).on('shiny:value', function () { window.setTimeout(refreshTabStrips, 0); });
  }

  function init() {
    forceLight();
    bindShiny();
    armSlowSplash();
    // Loaded after Shiny connected (cached reload, slow script): do not
    // leave the splash up forever.
    if (window.Shiny && window.Shiny.shinyapp &&
        typeof window.Shiny.shinyapp.isConnected === 'function' &&
        window.Shiny.shinyapp.isConnected()) {
      connected();
    }
    if (load(INTRO_KEY) === '1') root.classList.add('pma-intro-dismissed');
  }

  // Bind as early as possible so shiny:connected cannot fire unobserved.
  bindShiny();
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', init);
  } else {
    init();
  }
})();
