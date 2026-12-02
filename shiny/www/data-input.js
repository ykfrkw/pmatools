/* data-input.js - Step 1 drop zone and the Step 2 configuration collapse.

   Loaded once into <head> as the "pma-data-input" htmltools dependency
   (R/step1_input_ui.R). Every listener is delegated from `document`, because
   app.R rebuilds the step body on every step change and the elements come and
   go; nothing here holds a reference to one.

   - Drop zone (.pma-dropzone): a file dropped anywhere on the zone is handed
     to the zone's own <input type=file> and a `change` event is fired, which
     is the event Shiny's file input binding uploads on. A drop onto Shiny's
     own .input-group is left to Shiny, so a file is never uploaded twice.
     Clicking the zone's empty area opens the file chooser; keyboard users
     reach the same chooser through the Browse button, which stays focusable.
   - Step 2 (.pma-step2-layout): the collapse / expand buttons flip
     data-collapsed, keep every toggle's aria-expanded in step, move focus to
     the button now visible, and remember the choice in localStorage (a
     per-browser convenience; it fails silently where storage is blocked).
     A window resize event is fired afterwards so Shiny re-measures the
     plots for their new width. */
(function () {
  if (window.pmaDataInputLoaded) return;
  window.pmaDataInputLoaded = true;

  var STORAGE_KEY = "pma.step2.configCollapsed";

  function closestZone(target) {
    return target && target.closest ? target.closest(".pma-dropzone") : null;
  }
  function inShinyZone(target) {
    return !!(target && target.closest && target.closest(".input-group"));
  }

  // ----- Drop zone -----
  ["dragenter", "dragover"].forEach(function (type) {
    document.addEventListener(type, function (e) {
      var zone = closestZone(e.target);
      if (!zone) return;
      e.preventDefault();
      zone.classList.add("is-dragover");
    });
  });
  document.addEventListener("dragleave", function (e) {
    var zone = closestZone(e.target);
    if (zone && !zone.contains(e.relatedTarget)) zone.classList.remove("is-dragover");
  });
  document.addEventListener("drop", function (e) {
    var zone = closestZone(e.target);
    if (!zone) return;
    zone.classList.remove("is-dragover");
    if (inShinyZone(e.target)) return; // Shiny's own drop handler takes it.
    e.preventDefault();
    var input = zone.querySelector("input[type=file]");
    var files = e.dataTransfer && e.dataTransfer.files;
    if (!input || !files || !files.length) return;
    try {
      input.files = files;
    } catch (err) {
      return;
    }
    input.dispatchEvent(new Event("change", { bubbles: true }));
  });
  document.addEventListener("click", function (e) {
    var zone = closestZone(e.target);
    if (!zone) return;
    if (e.target.closest("label, button, a, input, select, textarea, .input-group")) return;
    var input = zone.querySelector("input[type=file]");
    if (input) input.click();
  });

  // ----- Step 2 configuration collapse -----
  function readStored() {
    try {
      return window.localStorage.getItem(STORAGE_KEY) === "true";
    } catch (err) {
      return false;
    }
  }
  function writeStored(value) {
    try {
      window.localStorage.setItem(STORAGE_KEY, value ? "true" : "false");
    } catch (err) { /* storage blocked: the choice lasts this page only */ }
  }
  function isWide() {
    return window.matchMedia && window.matchMedia("(min-width: 992px)").matches;
  }
  function applyState(layout, collapsed) {
    layout.setAttribute("data-collapsed", collapsed ? "true" : "false");
    var label = collapsed ? "Show model configuration" : "Hide model configuration";
    layout.querySelectorAll(".pma-config-toggle").forEach(function (btn) {
      btn.setAttribute("aria-expanded", collapsed ? "false" : "true");
      if (btn.classList.contains("pma-config-collapse")) {
        btn.setAttribute("title", label);
        var sr = btn.querySelector(".visually-hidden");
        if (sr) sr.textContent = label;
      }
    });
  }
  function initLayouts() {
    document.querySelectorAll(".pma-step2-layout:not([data-pma-init])").forEach(function (layout) {
      layout.setAttribute("data-pma-init", "1");
      applyState(layout, readStored());
    });
  }

  document.addEventListener("click", function (e) {
    var run = e.target.closest && e.target.closest("[data-pma-click]");
    if (run) {
      var target = document.getElementById(run.getAttribute("data-pma-click"));
      if (target) target.click();
      return;
    }
    var toggle = e.target.closest && e.target.closest(".pma-config-toggle");
    if (!toggle) return;
    var layout = toggle.closest(".pma-step2-layout");
    if (!layout) return;
    var collapsed = layout.getAttribute("data-collapsed") !== "true";
    applyState(layout, collapsed);
    writeStored(collapsed);
    // Focus follows the panel: on a wide screen the button pressed has just
    // been hidden, so hand focus to the one that replaced it.
    if (isWide()) {
      var next = layout.querySelector(collapsed ? ".pma-step2-rail .pma-config-toggle"
                                                : ".pma-config-collapse");
      if (next) next.focus();
    }
    window.dispatchEvent(new Event("resize"));
  });

  if (window.MutationObserver) {
    new MutationObserver(initLayouts).observe(document.documentElement,
                                              { childList: true, subtree: true });
  }
  document.addEventListener("DOMContentLoaded", initLayouts);
  initLayouts();

  // Re-rendering the mapping table (a new clash appears or clears) would drop
  // focus from the select being changed; put it back.
  var lastFocusId = null;
  function remember(e) {
    if (e.target && e.target.id && e.target.id.indexOf("map_") === 0) lastFocusId = e.target.id;
  }
  document.addEventListener("focusin", remember);
  document.addEventListener("change", remember);
  // shiny:bound, not shiny:value: renderUI may insert its HTML
  // asynchronously, so the replacement select exists only once it is bound.
  if (window.jQuery) {
    window.jQuery(document).on("shiny:bound", function (e) {
      if (!lastFocusId || !e.target || e.target.id !== lastFocusId) return;
      var active = document.activeElement;
      if (!active || active === document.body) e.target.focus();
    });
  }
})();
