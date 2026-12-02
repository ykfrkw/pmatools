# test-panels-browser.R - the node panels' behaviour in a real browser
# (www/flowchart.js, www/flowchart-panels.js, www/flowchart-dialog.js)
#
# Builds one static page from the app's own R: the Risk of bias chart with
# a route and two node panels, in the section-3 shell, with the scripts and
# stylesheets copied next to it, and drives it in headless Chrome through
# {chromote}. jQuery is a stub that records the events the panels send to
# Shiny. Reads www/ and the figures; writes only to a temporary directory.
# Skipped when chromote or Chrome is missing, on CRAN, and with no figures.
#
# THE ADMISSION RULE: a test belongs here only when it needs the scripts to
# run: opening, closing, focus, the events sent to Shiny, the dialog's copy.
# Anything readable from the R side or the script text stays in
# test-node-answers.R / test-node-cards.R.

library(testthat)

.panels_fig_dir <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "figures"),
             file.path(dirname(PMA_APP_ROOT), "inst", "figures"))
  hit <- Filter(dir.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

PANELS_PAGE_FILES <- c("flowchart.js", "flowchart-panels.js",
                       "flowchart-dialog.js", "pma-ux.css",
                       "node-panels.css", "domain-page.css")

# A stand-in for jQuery: `$(el).trigger(ev)` is recorded in window.__events,
# `.on()` is accepted and ignored.
PANELS_JQUERY_STUB <- paste0(
  "window.__events = [];",
  "window.jQuery = function (el) { return {",
  " trigger: function (ev) { window.__events.push(ev + ':' + (el.id || '')); },",
  " on: function () {} }; };")

.panels_page <- function(dir) {
  file.copy(file.path(PMA_APP_ROOT, "www", PANELS_PAGE_FILES), dir)
  facts <- data.frame(
    key = c("high_rob_weight_share"),
    value = c("38% (dominance threshold 50%; dominated: no)"),
    stringsAsFactors = FALSE)
  on <- c("pma-rob-node-dominance", "pma-rob-edge-dominance-no",
          "pma-rob-node-appreciable", "pma-rob-edge-appreciable-magnitude",
          "pma-rob-node-magnitude", "pma-rob-edge-magnitude-similar")
  chart <- pma_flowchart("rob", on_ids = on, facts = facts,
                         dir = .panels_fig_dir,
                         by = step3_node_attribution("rob", facts = facts))
  body <- htmltools::div(
    class = "pma-dp-section pma-dp-answers",
    step3_answers_pair(
      fig = "rob", chart = chart,
      answers = htmltools::tagList(
        step3_node_card("pma-rob-node-dominance",
                        shiny::radioButtons("rob_dominated_answer", "Q1",
                                            choices = c("auto", "yes", "no"))),
        step3_derived_card("pma-rob-node-appreciable"),
        step3_node_card("pma-rob-node-magnitude", htmltools::p("body")))))
  # Written as text: htmltools lifts a tags$head() out of a rendered tag.
  css <- grep("[.]css$", PANELS_PAGE_FILES, value = TRUE)
  path <- file.path(dir, "index.html")
  writeLines(enc2utf8(c(
    "<!doctype html>", "<html><head>", '<meta charset="utf-8">',
    paste0("<script>", PANELS_JQUERY_STUB, "</script>"),
    sprintf('<link rel="stylesheet" href="%s">', css),
    "</head><body>", as.character(body),
    '<script src="flowchart-panels.js"></script>',
    '<script src="flowchart-dialog.js"></script>',
    '<script src="flowchart.js"></script>',
    "</body></html>")), path, useBytes = TRUE)
  path
}

test_that("a node opens its panel, wakes Shiny's outputs, and closes", {
  skip_if_not_installed("chromote")
  skip_if(is.na(.panels_fig_dir), "no figures directory in this checkout")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(is.null(chrome) || !nzchar(chrome), "no Chrome on this machine")

  dir <- tempfile("panels-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  path <- .panels_page(dir)

  b <- chromote::ChromoteSession$new(width = 1400, height = 900)
  on.exit(b$close(), add = TRUE)
  b$Page$navigate(paste0("file://", path))
  Sys.sleep(1)
  js <- function(code) {
    b$Runtime$evaluate(code, returnByValue = TRUE)$result$value
  }
  node <- "document.querySelector('.pma-flowchart g[data-pma-node=\"pma-rob-node-dominance\"]')"
  card <- "document.getElementById('card-pma-rob-node-dominance')"

  # Chips: the answer, who gave it, and the statement node's share.
  expect_identical(js(paste0(node, ".querySelector('.pma-fc-chip text').textContent")),
                   "No · auto")
  expect_identical(js(paste0(
    "document.querySelector('g[data-pma-node=\"pma-rob-node-appreciable\"] ",
    ".pma-fc-chip text').textContent")), "62% low-RoB weight")
  # Closed: hidden, but in the DOM (its input stays bound).
  expect_identical(js(paste0("getComputedStyle(", card, ").display")), "none")
  expect_identical(js("document.querySelectorAll('[name=rob_dominated_answer]').length"),
                   3L)

  # Open: shown, beside the node, focused, and Shiny told.
  js(paste0(node, ".dispatchEvent(new MouseEvent('click', {bubbles: true}))"))
  Sys.sleep(0.3)
  expect_false(identical(js(paste0("getComputedStyle(", card, ").display")),
                         "none"))
  expect_true(js(paste0(card, ".classList.contains('is-open')")))
  expect_true(js("document.querySelector('.pma-dp-pair').classList.contains('is-popover')"))
  expect_identical(js("document.activeElement.id"), "card-pma-rob-node-dominance")
  expect_true("shown:card-pma-rob-node-dominance" %in% js("window.__events"))
  expect_match(js(paste0(card, ".querySelector('.pma-node-status').textContent")),
               "On the route: No · auto", fixed = TRUE)

  # Esc: closed, focus back on the node, Shiny told.
  js(paste0(card, ".dispatchEvent(new KeyboardEvent('keydown', ",
            "{key: 'Escape', bubbles: true}))"))
  Sys.sleep(0.2)
  expect_identical(js(paste0("getComputedStyle(", card, ").display")), "none")
  expect_true(js(paste0("document.activeElement === ", node)))
  expect_true("hidden:card-pma-rob-node-dominance" %in% js("window.__events"))

  # The full-size copy holds no id the page already uses.
  js("document.querySelector('[data-pma-fc-open]').click()")
  Sys.sleep(0.3)
  expect_true(js("!!document.querySelector('dialog.pma-fc-dialog[open]')"))
  expect_identical(js("document.querySelectorAll('dialog .pma-fc-copy [id]').length"),
                   0L)
  expect_true(js("document.querySelectorAll('dialog g.pma-fc-step').length > 0"))
})
