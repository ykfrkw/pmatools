/* glossary.js — the inline definitions on the Step 3 domain pages.
 *
 * Reads: `.pma-gloss-btn` buttons and their `.pma-gloss-pop` popovers, built
 * by pma_glossary_term() (R/glossary.R). Produces: nothing for the server;
 * it only opens and closes the popovers.
 *
 * A button opens its popover on click (Enter and Space click a <button>
 * natively, so the keyboard needs nothing extra) and closes it on a second
 * click, on Escape (focus returns to the button), or on a click anywhere
 * else. One popover is open at a time. After opening, the popover is nudged
 * left if it would run past the right edge of the viewport, so a definition
 * opened near the edge on a phone never causes a horizontal scroll.
 *
 * Linked once in <head> by pma_domain_page_dependency()
 * (R/step3_domain_page.R). The listeners are on `document`, behind a flag on
 * `window`, so the Step 3 body being rebuilt by renderUI needs no re-binding.
 */
(function () {
  'use strict';
  if (window.__pmaGlossaryBound) return;
  window.__pmaGlossaryBound = true;

  function popOf(btn) {
    return document.getElementById(btn.getAttribute('aria-controls'));
  }

  function close(btn, refocus) {
    var pop = popOf(btn);
    btn.setAttribute('aria-expanded', 'false');
    if (pop) {
      pop.hidden = true;
      pop.style.transform = '';
    }
    if (refocus) btn.focus();
  }

  function closeAll(except) {
    var open = document.querySelectorAll('.pma-gloss-btn[aria-expanded="true"]');
    for (var i = 0; i < open.length; i++) {
      if (open[i] !== except) close(open[i], false);
    }
  }

  function fit(pop) {
    pop.style.transform = '';
    var r = pop.getBoundingClientRect();
    var vw = document.documentElement.clientWidth;
    var shift = 0;
    if (r.right > vw - 8) shift = vw - 8 - r.right;
    if (r.left + shift < 8) shift = 8 - r.left;
    if (shift) pop.style.transform = 'translateX(' + Math.round(shift) + 'px)';
  }

  document.addEventListener('click', function (ev) {
    var btn = ev.target && ev.target.closest &&
      ev.target.closest('.pma-gloss-btn');
    if (!btn) {
      if (!(ev.target.closest && ev.target.closest('.pma-gloss-pop'))) {
        closeAll(null);
      }
      return;
    }
    ev.preventDefault();
    var opening = btn.getAttribute('aria-expanded') !== 'true';
    closeAll(btn);
    var pop = popOf(btn);
    if (!pop) return;
    if (opening) {
      btn.setAttribute('aria-expanded', 'true');
      pop.hidden = false;
      fit(pop);
    } else {
      close(btn, false);
    }
  });

  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Escape' && ev.key !== 'Esc') return;
    var open = document.querySelector('.pma-gloss-btn[aria-expanded="true"]');
    if (!open) return;
    ev.preventDefault();
    close(open, true);
  });
})();
