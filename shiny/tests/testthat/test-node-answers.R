# test-node-answers.R - what each flowchart node's card says about the route
# (R/step3_node_answers.R, www/flowchart.js, www/flowchart-panels.js).
#
# Reads the figures (staged or source copy), hand-made facts in the shape
# R/domain_rob.R records, and the scripts and stylesheet as text. Writes
# nothing. THE ADMISSION RULE: a test of a node's route state or answer
# wording belongs here; which card stands for which node belongs in
# test-node-cards.R.

library(testthat)

.answers_fig_dir <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "figures"),
             file.path(dirname(PMA_APP_ROOT), "inst", "figures"))
  hit <- Filter(dir.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

.facts <- function(...) {
  x <- c(...)
  data.frame(key = names(x), value = unname(x), stringsAsFactors = FALSE)
}

.www <- function(file) {
  paste(readLines(file.path(PMA_APP_ROOT, "www", file), warn = FALSE),
        collapse = "\n")
}

test_that("a node's answer is worded on the server, never 'reached'", {
  skip_if(is.na(.answers_fig_dir), "no figures directory in this checkout")
  dir <- .answers_fig_dir
  rob_facts <- .facts(
    high_rob_weight_share = "38% (dominance threshold 50%; dominated: no)")
  on <- c("pma-rob-node-dominance", "pma-rob-edge-dominance-no",
          "pma-rob-node-appreciable", "pma-rob-edge-appreciable-magnitude",
          "pma-rob-node-magnitude", "pma-rob-edge-magnitude-similar")
  a <- pma_flowchart_node_answers("rob", on, facts = rob_facts, dir = dir)
  expect_identical(a[["pma-rob-node-dominance"]]$answer, "No")
  # The appreciable box is a statement in Fig 7-2, not a question: no
  # Yes / No, only the low risk of bias share judged against the gate.
  expect_null(a[["pma-rob-node-appreciable"]]$answer)
  expect_identical(a[["pma-rob-node-appreciable"]]$statement,
                   "62% low-RoB weight")
  expect_match(a[["pma-rob-node-appreciable"]]$detail,
               "hold 62% of the weight.*hold at least 50%")
  expect_identical(a[["pma-rob-node-magnitude"]]$answer, "No")
  # Dominated: the route stops at the first node, and the statement says
  # nothing off it.
  off <- pma_flowchart_node_answers(
    "rob", c("pma-rob-node-dominance", "pma-rob-edge-dominance-yes"),
    facts = rob_facts, dir = dir)
  expect_null(off[["pma-rob-node-appreciable"]])
  # The lit edge wins over what the caller knows.
  q2 <- pma_flowchart_node_answers(
    "pubias", c("pma-pubias-node-q2", "pma-pubias-edge-q2-no"), dir = dir,
    extra = list("pma-pubias-node-q2" = list(answer = "Yes")))
  expect_identical(q2[["pma-pubias-node-q2"]]$answer, "No")
  # The OIS edges are labelled with the comparison's outcome; reworded.
  impre <- pma_flowchart_node_answers(
    "impre", c("pma-impre-node-ois", "pma-impre-edge-ois-nodown"), dir = dir)
  expect_identical(impre[["pma-impre-node-ois"]]$answer, "Yes, the OIS is met")
  expect_identical(
    pma_flowchart_edge_labels("incon", dir = dir)[["pma-incon-edge-step2-opposite"]],
    "Opposite sides")
  # Nothing is answered before there is a route.
  expect_identical(pma_flowchart_node_answers("rob", character(0)), list())
  # No script falls back to a bare "reached" or reads an edge label.
  for (f in c("flowchart.js", "flowchart-panels.js")) {
    js <- .www(f)
    expect_false(grepl("'reached'", js, fixed = TRUE), info = f)
    expect_false(grepl("querySelector('.pma-fc-edge-label')", js,
                       fixed = TRUE), info = f)
  }
})

test_that("the node a question waits on is on the route, not unreached", {
  # Pure rule: the wizard's current node while it has no answer.
  expect_identical(step3_pubias_pending_node("q1", list(q1 = NULL)),
                   "pma-pubias-node-q1")
  expect_identical(step3_pubias_pending_node("extra", list(extra = "")),
                   "pma-pubias-node-registry")
  expect_null(step3_pubias_pending_node("q1", list(q1 = "no")))
  expect_null(step3_pubias_pending_node("result", list()))
  expect_null(step3_pubias_pending_node(NULL, list()))
  # The chart carries it; Q2 (k) says what it would answer off the route.
  skip_if(is.na(.answers_fig_dir), "no figures directory in this checkout")
  html <- as.character(pma_flowchart(
    "pubias", on_ids = c("pma-pubias-node-q0", "pma-pubias-edge-q0-yes"),
    dir = .answers_fig_dir, pending = "pma-pubias-node-q1",
    extra = list("pma-pubias-node-q2" = step3_pubias_q2_known(17))))
  expect_match(html, 'data-pma-pending="pma-pubias-node-q1"', fixed = TRUE)
  expect_match(html, "Yes (k = 17", fixed = TRUE)
  expect_match(html, "pma-pubias-node-q0&quot;:{&quot;answer&quot;:&quot;Yes",
               fixed = TRUE)
  expect_false(grepl("data-pma-pending",
                     as.character(pma_flowchart("rob", dir = .answers_fig_dir)),
                     fixed = TRUE))
  # The client: reached = lit OR pending, and the pending card asks.
  expect_match(.www("flowchart.js"), "classList.contains(ON)) || pending",
               fixed = TRUE)
  panels <- .www("flowchart-panels.js")
  expect_match(panels, "Your answer needed", fixed = TRUE)
  expect_match(panels, "'If reached: '", fixed = TRUE)
  # The one-line prompt above the chart while a question waits; the chart
  # column carries the live region it is written into.
  expect_match(panels, "' on the chart to answer it.'", fixed = TRUE)
  expect_match(as.character(step3_answers_pair("a", "c", fig = "pubias")),
               'class="pma-fc-prompt" aria-live="polite"', fixed = TRUE)
  # The chip says it on the node too, and pulses (still under reduced
  # motion).
  expect_match(.www("flowchart.js"), "text: 'Your answer needed'", fixed = TRUE)
  ux <- .www("pma-ux.css")
  expect_match(ux, ".pma-fc-chip-pending rect", fixed = TRUE)
  expect_match(ux, "@keyframes pma-fc-chip-pulse", fixed = TRUE)
  css <- .www("node-panels.css")
  expect_match(css, ".pma-node-card.is-pending", fixed = TRUE)
  expect_match(css, paste0(".pma-node-card.pma-node-derived.is-unreached ",
                           ".pma-node-answer"), fixed = TRUE)
})

test_that("no input id is rendered twice, and every node has one panel", {
  html <- as.character(step3_ui())
  ids <- regmatches(html, gregexpr(' id="[^"]+"', html))[[1]]
  expect_identical(ids[duplicated(ids)], character(0))
  # One panel per decision node on the four static pages (the wizard
  # renders publication bias's six on the server, test-node-cards.R).
  for (fig in c("rob", "incon", "impre", "indirect")) {
    for (s in pma_flowchart_steps(fig)) {
      hits <- gregexpr(sprintf('id="%s"', step3_node_card_id(s$node)), html,
                       fixed = TRUE)[[1]]
      expect_identical(sum(hits > 0), 1L, info = s$node)
      # And one row in "All questions as a list" that opens it.
      expect_match(html, sprintf('data-pma-open-node="%s"', s$node),
                   fixed = TRUE)
    }
  }
})

test_that("closing a panel hides it and keeps its inputs bound", {
  panels <- .www("flowchart-panels.js")
  # A closed panel is only hidden: the script never removes, clones or
  # re-creates a panel, so no input is unbound or duplicated.
  expect_match(.www("node-panels.css"),
               ".pma-node-panels .pma-node-card:not(.is-open) { display: none; }",
               fixed = TRUE)
  expect_false(grepl("card.remove()", panels, fixed = TRUE))
  expect_false(grepl("card.cloneNode", panels, fixed = TRUE))
  expect_false(grepl("Shiny.unbindAll", panels, fixed = TRUE))
  # The one shared input (RoB's rationale) is moved, not copied: home and
  # both slots exist, and it is rendered once.
  html <- as.character(step3_ui())
  expect_identical(lengths(regmatches(html, gregexpr(
    'data-pma-movable="rob-rationale"', html, fixed = TRUE))), 1L)
  expect_identical(lengths(regmatches(html, gregexpr(
    'data-pma-slot="rob-rationale"', html, fixed = TRUE))), 2L)
  expect_match(panels, "function moveHome()", fixed = TRUE)
  # One panel at a time; Esc and the close button return focus.
  expect_match(panels, "if (openId && openId !== id) closePanel(false);",
               fixed = TRUE)
  expect_match(panels, "ev.key === 'Escape'", fixed = TRUE)
  expect_match(panels, "closePanel(true)", fixed = TRUE)
  # The full-size dialog still works.
  expect_match(.www("flowchart-dialog.js"), "showModal()", fixed = TRUE)
  html_card <- as.character(step3_derived_card("pma-pubias-node-q2"))
  expect_match(html_card, 'class="pma-node-ifreached" hidden', fixed = TRUE)
})
