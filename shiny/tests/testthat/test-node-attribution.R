# test-node-attribution.R - who answered each flowchart node
# (R/step3_node_attribution.R), the questions that wait on the reviewer
# (step3_incon_pending_node(), step3_indir_check_prompt()), and the outputs
# that must keep running inside closed panels.
#
# Pure functions on hand-made inputs and facts, plus the app's source and
# scripts as text. Writes nothing. THE ADMISSION RULE: a test of the "· you"
# / "· auto" half of a chip, or of what makes a node ask, belongs here; the
# answer half belongs in test-node-answers.R.

library(testthat)

.facts <- function(...) {
  x <- c(...)
  data.frame(key = names(x), value = unname(x), stringsAsFactors = FALSE)
}

test_that("a manual answer is 'you' only when the rating applied it", {
  dom <- "pma-rob-node-dominance"
  # Left on Auto.
  expect_identical(step3_node_attribution("rob")[[dom]]$by, "auto")
  # Applied: the package recorded it.
  applied <- step3_node_attribution(
    "rob", inputs = list(rob_dominated_answer = "yes",
                         rob_flowchart_rationale = "because"),
    facts = .facts(manual_dominance = "Yes (computed: No). Rationale: because"))
  expect_identical(applied[[dom]], list(by = "you"))
  # Dropped for want of a rationale (pma_rob_flowchart_args()).
  no_reason <- step3_node_attribution(
    "rob", inputs = list(rob_dominated_answer = "yes"), facts = .facts())
  expect_identical(no_reason[[dom]],
                   list(by = "auto", by_note = "your answer needs a rationale"))
  # Set aside by the scalar override.
  overridden <- step3_node_attribution(
    "rob", inputs = list(rob_dominated_answer = "no",
                         rob_flowchart_rationale = "r", rob_override = "serious"),
    facts = .facts())
  expect_identical(overridden[[dom]]$by_note,
                   "your answer is set aside by the override")
  # Imprecision's large-effect node, the same way.
  large <- step3_node_attribution(
    "impre", inputs = list(large_effect = "implausible"), facts = .facts())
  expect_identical(large[["pma-impre-node-large"]]$by_note,
                   "your answer needs a rationale")
  expect_identical(step3_node_attribution(
    "impre", inputs = list(large_effect = "implausible",
                           large_effect_rationale = "r"),
    facts = .facts(large_effect = "reviewer judgment: implausible"))[[
      "pma-impre-node-large"]]$by, "you")
  # Computed nodes.
  expect_identical(step3_node_attribution("impre")[["pma-impre-node-ois"]]$by,
                   "data")
})

test_that("Egger is auto, PICO-derived nodes say so, presets say default", {
  pub <- step3_node_attribution("pubias", inputs = list(
    pubias_funnel_asymmetry = STEP3_PUBIAS_USE_EGGER,
    pubias_small_industry = "no"))
  expect_identical(pub[["pma-pubias-node-q3"]]$by, "auto")
  expect_identical(pub[["pma-pubias-node-q1"]]$by, "you")
  expect_identical(pub[["pma-pubias-node-q0"]]$by, "data")

  presets <- as.list(STEP3_INDIR_DEFAULT_ANSWERS)
  ind <- step3_node_attribution("indirect", inputs = presets)
  expect_identical(ind[["pma-indirect-node-population"]]$by, "default")
  expect_identical(ind[["pma-indirect-node-similarity"]]$by,
                   "from your PICO answers")
  changed <- modifyList(presets, list(indir_population = "dissimilar"))
  expect_identical(step3_node_attribution("indirect", inputs = changed)[[
    "pma-indirect-node-population"]]$by, "you")
  expect_identical(step3_node_attribution("indirect", inputs = presets,
                                          confirmed = TRUE)[[
    "pma-indirect-node-comparison"]]$by, "you")

  # The prompt names each preset node by badge and element, then goes.
  prompt <- step3_indir_check_prompt(ind)
  expect_match(prompt, "^Check Q2 Population, Q3 Intervention, Q4 Comparator")
  expect_match(prompt, "Outcome: click each box to confirm or change.$")
  confirmed <- step3_node_attribution("indirect", inputs = presets,
                                      confirmed = TRUE)
  expect_null(step3_indir_check_prompt(confirmed))
  fig_dir <- Filter(dir.exists, c(
    file.path(PMA_APP_ROOT, "_pmatools_inst", "figures"),
    file.path(dirname(PMA_APP_ROOT), "inst", "figures")))
  skip_if(!length(fig_dir), "no figures directory in this checkout")
  expect_match(as.character(pma_flowchart("indirect", prompt = prompt,
                                          dir = fig_dir[[1]])),
               'data-pma-prompt="Check Q2', fixed = TRUE)
})

test_that("Inconsistency step 3 waits for the reviewer instead of 'No · auto'", {
  on <- c("pma-incon-node-step2", "pma-incon-node-step3",
          "pma-incon-edge-step3-no")
  expect_identical(step3_incon_pending_node("incon", on, NULL),
                   "pma-incon-node-step3")
  expect_identical(step3_incon_pending_node("incon", on, ""),
                   "pma-incon-node-step3")
  expect_null(step3_incon_pending_node("incon", on, "no"))
  expect_null(step3_incon_pending_node("incon", on[1L], NULL))
  expect_null(step3_incon_pending_node("rob", on, NULL))
  src <- paste(readLines(file.path(PMA_APP_ROOT, "R", "step3_grade.R"),
                         warn = FALSE), collapse = "\n")
  expect_match(src, "pending = step3_incon_pending_node(", fixed = TRUE)
  expect_match(src, "facts = facts, by = by,", fixed = TRUE)
  # The prompt line falls back to the server's own line.
  panels <- paste(readLines(file.path(PMA_APP_ROOT, "www",
                                      "flowchart-panels.js"), warn = FALSE),
                  collapse = "\n")
  expect_match(panels, "wrap.getAttribute('data-pma-prompt')", fixed = TRUE)
})

test_that("outputs inside closed panels keep running and wake on open", {
  # Every output a panel holds is listed, and the list is applied.
  html <- as.character(step3_ui())
  for (id in STEP3_PANEL_OUTPUT_IDS) {
    expect_match(html, sprintf('id="%s"', id), fixed = TRUE, info = id)
  }
  expect_true(all(c("rob_dominated_computed", "rob_substantial_computed",
                    "incon_answers_intro") %in% STEP3_PANEL_OUTPUT_IDS))
  server <- paste(readLines(file.path(PMA_APP_ROOT, "R",
                                      "step3_domain_page_server.R"),
                            warn = FALSE), collapse = "\n")
  expect_match(server, "for (out_id in STEP3_PANEL_OUTPUT_IDS) {",
               fixed = TRUE)
  # And the panel script tells Shiny when a panel shows or hides.
  panels <- paste(readLines(file.path(PMA_APP_ROOT, "www",
                                      "flowchart-panels.js"), warn = FALSE),
                  collapse = "\n")
  expect_match(panels, "tellShiny(card, 'shown')", fixed = TRUE)
  expect_match(panels, "tellShiny(card, 'hidden')", fixed = TRUE)
})
