/* shell.js — client behaviour of the page shell built by R/app_shell.R.
 *
 * Does six things, none of which talks to the server:
 *   1. theme: the Auto / Light / Dark buttons (.pma-theme-btn) write
 *      data-theme on <html> and localStorage 'pma-theme', and keep
 *      data-bs-theme equal to the EFFECTIVE theme (following the system
 *      while on Auto) so Bootstrap's components and theme.css's
 *      [data-bs-theme="dark"] rules agree;
 *   2. connection: adds `pma-connected` to <html> on shiny:connected, which
 *      shell.css uses to hide #pma-splash; `pma-splash-slow` if that has not
 *      happened after the splash's data-slow-ms (offers a reload); and on
 *      shiny:disconnected after a connection, un-hides #pma-disconnect;
 *   3. busy bar: `pma-busy-on` on <html> while Shiny is busy, after a short
 *      delay so quick round trips do not flicker;
 *   4. banner: the "Before you start" dismiss button sets
 *      `pma-intro-dismissed` and localStorage 'pma-intro-dismissed';
 *   5. tab strip: keeps the active tab of a card's .nav-tabs scrolled into
 *      view and toggles the fade-edge classes (.pma-fade-left / -right);
 *   6. header menus: a <details> in .pma-header-tools (the Session menu,
 *      R/session_server.R) closes on Esc -- focus back to its <summary> --
 *      and on a click outside it.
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
  var BUSY_DELAY_MS = 250;
  var root = document.documentElement;

  function store(key, value) {
    try { window.localStorage.setItem(key, value); } catch (e) { /* blocked */ }
  }
  function load(key) {
    try { return window.localStorage.getItem(key); } catch (e) { return null; }
  }

  /* ---- 1. Theme -------------------------------------------------------- */
  var media = window.matchMedia ? window.matchMedia('(prefers-color-scheme: dark)') : null;

  function choice() {
    var t = root.getAttribute('data-theme');
    return t === 'light' || t === 'dark' ? t : 'auto';
  }
  function applyEffective() {
    var t = choice();
    var dark = t === 'dark' || (t === 'auto' && media && media.matches);
    root.setAttribute('data-bs-theme', dark ? 'dark' : 'light');
  }
  function syncButtons() {
    var t = choice();
    var btns = document.querySelectorAll('.pma-theme-btn');
    for (var i = 0; i < btns.length; i++) {
      btns[i].setAttribute('aria-pressed',
        btns[i].getAttribute('data-pma-theme') === t ? 'true' : 'false');
    }
  }
  function setTheme(t) {
    if (t === 'light' || t === 'dark') root.setAttribute('data-theme', t);
    else root.removeAttribute('data-theme');
    store(THEME_KEY, t);
    applyEffective();
    syncButtons();
  }
  if (media) {
    var onChange = function () { applyEffective(); };
    if (media.addEventListener) media.addEventListener('change', onChange);
    else if (media.addListener) media.addListener(onChange);
  }

  /* ---- 4. Banner ------------------------------------------------------- */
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

  document.addEventListener('click', function (ev) {
    var t = ev.target && ev.target.closest ? ev.target : null;
    if (!t) return;
    var themeBtn = t.closest('.pma-theme-btn');
    if (themeBtn) { setTheme(themeBtn.getAttribute('data-pma-theme')); return; }
    var dismiss = t.closest('[data-pma-intro-dismiss]');
    if (dismiss) { dismissIntro(dismiss); return; }
    if (t.closest('[data-pma-reload]')) { window.location.reload(); return; }
  });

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

  /* ---- 5. Tab strip ---------------------------------------------------- */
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

  /* ---- 2 + 3. Shiny lifecycle (jQuery events) --------------------------- */
  var busyTimer = null;
  function busyOn() {
    if (busyTimer) return;
    busyTimer = window.setTimeout(function () {
      root.classList.add('pma-busy-on');
    }, BUSY_DELAY_MS);
  }
  function busyOff() {
    if (busyTimer) { window.clearTimeout(busyTimer); busyTimer = null; }
    root.classList.remove('pma-busy-on');
  }
  var everConnected = false;
  function connected() {
    everConnected = true;
    root.classList.add('pma-connected');
    root.classList.remove('pma-splash-slow');
  }
  function disconnected() {
    busyOff();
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
    applyEffective();
    syncButtons();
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
