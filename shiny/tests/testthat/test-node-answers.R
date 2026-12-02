# test-node-answers.R - what each flowchart node's card says about the route
# (R/step3_node_answers.R, www/flowchart.js, www/flowchart-cards.js).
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
    high_rob_studies = "6 of 17 (35% by count, 38% by weight)")
  on <- c("pma-rob-node-dominance", "pma-rob-edge-dominance-no",
          "pma-rob-node-appreciable", "pma-rob-edge-appreciable-magnitude",
          "pma-rob-node-magnitude", "pma-rob-edge-magnitude-similar")
  a <- pma_flowchart_node_answers("rob", on, facts = rob_facts, dir = dir)
  expect_identical(a[["pma-rob-node-dominance"]]$answer, "No")
  # The unlabelled edge: answered from the facts, not from the chart.
  expect_identical(a[["pma-rob-node-appreciable"]]$answer, "Yes")
  expect_identical(a[["pma-rob-node-magnitude"]]$answer, "No")
  # Dominated: the route stops at the first node; the second says what it
  # would answer, from the same fact.
  off <- pma_flowchart_node_answers(
    "rob", c("pma-rob-node-dominance", "pma-rob-edge-dominance-yes"),
    facts = rob_facts, dir = dir)
  expect_null(off[["pma-rob-node-appreciable"]]$answer)
  expect_match(off[["pma-rob-node-appreciable"]]$if_reached,
               "^Yes \\(11 of 17 studies not at high risk of bias, 62%")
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
  for (f in c("flowchart.js", "flowchart-cards.js")) {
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
  cards <- .www("flowchart-cards.js")
  expect_match(cards, "Your answer needed", fixed = TRUE)
  expect_match(cards, "'If reached: '", fixed = TRUE)
  css <- .www("domain-page.css")
  expect_match(css, ".pma-node-card.is-pending", fixed = TRUE)
  expect_match(css, paste0(".pma-node-card.pma-node-derived.is-unreached ",
                           ".pma-node-answer"), fixed = TRUE)
})

test_that("a card's badge shows its node; the chart opens full size", {
  html <- as.character(step3_derived_card("pma-pubias-node-q2"))
  expect_match(html, '<button type="button" class="pma-qbadge"', fixed = TRUE)
  expect_match(html, 'data-pma-show-node="pma-pubias-node-q2"', fixed = TRUE)
  expect_match(html, 'aria-label="Flowchart step Q4: show it on the chart"',
               fixed = TRUE)
  expect_match(html, 'class="pma-node-ifreached" hidden', fixed = TRUE)
  cards <- .www("flowchart-cards.js")
  expect_match(cards, "pma-fc-pulse", fixed = TRUE)
  expect_match(cards, "showModal()", fixed = TRUE)
  expect_match(cards, "focusQuietly(opener)", fixed = TRUE)
  expect_match(.www("pma-ux.css"), "@keyframes pma-fc-pulse", fixed = TRUE)
})
