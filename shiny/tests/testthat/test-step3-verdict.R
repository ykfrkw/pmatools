# test-step3-verdict.R - the verdict card that opens each Step 3 domain tab
# (R/step3_verdict.R): the Auto / Manual decision, the unrated badge, and the
# layout rule that the reasoning collapses while every input the reviewer must
# act on stays outside the collapsed Why?. The reason sentence itself is
# tested in test-step3-reason.R.

library(testthat)

.path_facts <- function(path, ...) {
  pairs <- c(list(...), flow_path = paste(path, collapse = " "))
  data.frame(key = names(pairs), label = names(pairs),
             value = unlist(pairs, use.names = FALSE),
             stringsAsFactors = FALSE)
}

# ----- The badge before a rating ---------------------------------------------

test_that("an unrated or pending domain shows a grey badge, not the default", {
  for (j in list(NULL, NA_character_, "")) {
    badge <- as.character(step3_verdict_badge(j))
    chip  <- as.character(step3_verdict_badge(j, chip = TRUE))
    expect_match(badge, "grade-unrated", fixed = TRUE)
    expect_match(badge, "Not rated", fixed = TRUE)
    expect_false(grepl("Not serious", badge, fixed = TRUE))
    expect_match(chip, "grade-unrated", fixed = TRUE)
    expect_false(grepl("+0", chip, fixed = TRUE))
  }
  expect_identical(as.character(step3_verdict_badge("serious", chip = TRUE)),
                   as.character(pma_downgrade_chip("serious")))
})

# ----- Auto / Manual ---------------------------------------------------------

.inputs <- function(...) {
  base <- stats::setNames(rep(list(NULL), length(STEP3_MODE_INPUT_IDS)),
                          STEP3_MODE_INPUT_IDS)
  utils::modifyList(base, list(...))
}

test_that("an override counts only once its rationale is written", {
  expect_length(step3_domain_manual_reasons(
    "rob", .inputs(rob_override = "serious")), 0L)
  out <- step3_domain_manual_reasons(
    "rob", .inputs(rob_override = "serious", rob_override_rationale = "x"))
  expect_match(out, "overall judgment overridden (Serious)", fixed = TRUE)
  for (pair in list(c("inconsistency", "incon"), c("imprecision", "impre"),
                    c("pubias", "pubias"))) {
    args <- list("very_serious", "because")
    names(args) <- paste0(pair[2], c("_override", "_override_rationale"))
    expect_length(step3_domain_manual_reasons(pair[1],
                                              do.call(.inputs, args)), 1L)
  }
})

test_that("a manual Fig 7-2 answer is Manual, unless the override bypasses it", {
  expect_length(step3_domain_manual_reasons(
    "rob", .inputs(rob_dominated_answer = "yes")), 0L)
  out <- step3_domain_manual_reasons("rob", .inputs(
    rob_dominated_answer = "auto", rob_substantial_answer = "no",
    rob_flowchart_rationale = "chance"))
  expect_identical(out, "substantial-differences node answered No")
  both <- step3_domain_manual_reasons("rob", .inputs(
    rob_override = "not_serious", rob_override_rationale = "r",
    rob_dominated_answer = "yes", rob_flowchart_rationale = "chance"))
  expect_length(both, 1L)
  expect_match(both, "overridden")
})

test_that("Indirectness is Manual only when the rating departs from the fold", {
  expect_length(step3_domain_manual_reasons("indirectness", .inputs(
    indirectness = "serious"), indir_worst = "serious"), 0L)
  expect_length(step3_domain_manual_reasons("indirectness", .inputs(
    indirectness = "not_serious"), indir_worst = "serious"), 0L)
  out <- step3_domain_manual_reasons("indirectness", .inputs(
    indirectness = "not_serious", indir_rationale = "close enough"),
    indir_worst = "serious")
  expect_match(out, "departs from the PICO answers (Not serious)",
               fixed = TRUE)
})

test_that("Imprecision counts the large-effect answer and an OIS override", {
  expect_length(step3_domain_manual_reasons("imprecision", .inputs(
    large_effect = "plausible", ois_events_override = NA)), 0L)
  out <- step3_domain_manual_reasons("imprecision", .inputs(
    large_effect = "plausible", large_effect_rationale = "mechanism",
    ois_events_override = 300))
  expect_identical(out, c("large-effect node answered 'plausible'",
                          "OIS target overridden"))
})

test_that("Publication bias counts a visual funnel judgment, not Egger", {
  expect_length(step3_domain_manual_reasons("pubias", .inputs(
    pubias_funnel_asymmetry = STEP3_PUBIAS_USE_EGGER,
    pubias_fa_rationale = "x")), 0L)
  expect_length(step3_domain_manual_reasons("pubias", .inputs(
    pubias_funnel_asymmetry = "yes", pubias_fa_rationale = "visibly")), 1L)
})

test_that("the mode carries a label and the sentence the badge repeats", {
  auto <- step3_domain_mode(character(0))
  expect_identical(auto$mode, "auto")
  manual <- step3_domain_mode(c("a", "b"))
  expect_identical(manual$label, "Manual")
  expect_identical(manual$detail, "Reviewer input in force: a; b.")
  html <- as.character(step3_mode_badge(manual))
  expect_match(html, "pma-mode-manual", fixed = TRUE)
  expect_match(html, "title=\"Reviewer input in force: a; b.\"", fixed = TRUE)
  # The detail is printed, not only carried in the title.
  expect_match(as.character(step3_verdict_reason_ui("R.", manual)),
               "pma-verdict-manual", fixed = TRUE)
  expect_false(grepl("pma-verdict-manual",
                     as.character(step3_verdict_reason_ui("R.", auto))))
})


# ----- Manual only where the route used the answer (flow_path gating) --------

test_that("a visual funnel judgment off the Q3 route is not Manual", {
  inputs <- .inputs(pubias_funnel_asymmetry = "yes",
                    pubias_fa_rationale = "visibly")
  q4 <- .path_facts(c("pma-pubias-node-q0", "pma-pubias-node-q2",
                      "pma-pubias-node-q4", "pma-pubias-leaf-nodown-q4"))
  expect_length(step3_domain_manual_reasons("pubias", inputs, facts = q4), 0L)
  q0 <- .path_facts(c("pma-pubias-node-q0", "pma-pubias-leaf-nodown-q0"))
  expect_length(step3_domain_manual_reasons("pubias", inputs, facts = q0), 0L)
  q3 <- .path_facts(c("pma-pubias-node-q0", "pma-pubias-node-q3",
                      "pma-pubias-leaf-down1-q3"))
  expect_length(step3_domain_manual_reasons("pubias", inputs, facts = q3), 1L)
})

test_that("large-effect and OIS answers count only where the route reached", {
  inputs <- .inputs(large_effect = "plausible",
                    large_effect_rationale = "mechanism",
                    ois_events_override = 300)
  crosses <- .path_facts("pma-impre-leaf-down1")
  expect_length(step3_domain_manual_reasons("imprecision", inputs,
                                            facts = crosses), 0L)
  large_only <- .path_facts(c("pma-impre-node-large",
                              "pma-impre-leaf-nodown-moderate"))
  expect_identical(step3_domain_manual_reasons("imprecision", inputs,
                                               facts = large_only),
                   "large-effect node answered 'plausible'")
  ois <- .path_facts(c("pma-impre-node-large", "pma-impre-node-ois",
                       "pma-impre-leaf-down1-ois"))
  expect_identical(step3_domain_manual_reasons("imprecision", inputs,
                                               facts = ois),
                   c("large-effect node answered 'plausible'",
                     "OIS target overridden"))
})

test_that("a Fig 7-2 answer counts only when the package recorded it", {
  inputs <- .inputs(rob_dominated_answer = "auto",
                    rob_substantial_answer = "no",
                    rob_flowchart_rationale = "chance")
  unused <- .path_facts("pma-rob-leaf-ratedown")
  expect_length(step3_domain_manual_reasons("rob", inputs, facts = unused), 0L)
  used <- .path_facts("pma-rob-leaf-all", manual_substantial_difference = "No")
  expect_identical(step3_domain_manual_reasons("rob", inputs, facts = used),
                   "substantial-differences node answered No")
})

test_that("the subgroup answer is Manual on the step-3 route only", {
  inputs <- .inputs(subgroup_explained = "yes")
  expect_identical(step3_domain_manual_reasons(
    "inconsistency", inputs,
    facts = .path_facts(c("pma-incon-node-step3", "pma-incon-leaf-nodown3"))),
    "subgroup question answered Yes")
  expect_length(step3_domain_manual_reasons(
    "inconsistency", inputs,
    facts = .path_facts("pma-incon-leaf-nodown1")), 0L)
  expect_length(step3_domain_manual_reasons(
    "inconsistency", .inputs(subgroup_explained = "not_answered")), 0L)
})

# ----- Layout: verdict first, reasoning collapsed, inputs visible ----------

.why_blocks <- function(ui) {
  htmltools::tagQuery(ui)$find("details.pma-why")$selectedTags()
}

test_that("every domain tab opens on a verdict card and a closed Why?", {
  ui <- step3_ui()
  cards <- htmltools::tagQuery(ui)$find(".pma-verdict-card")$selectedTags()
  expect_setequal(vapply(cards, function(t) t$attribs$id, character(1)),
                  paste0("verdict_card_", names(STEP3_SUMMARY_DOMAINS)))
  why <- .why_blocks(ui)
  expect_length(why, 5L)
  for (w in why) {
    expect_null(w$attribs$open)
    expect_identical(w$attribs$id, w$attribs[["data-pma-persist"]])
  }
})

test_that("nothing the reviewer must act on is inside a Why?", {
  html <- paste(vapply(.why_blocks(step3_ui()), as.character, character(1)),
                collapse = "\n")
  acted_on <- c(unname(PMA_DOMAIN_CONFIRM_INPUTS), "rob_override",
                "incon_override", "impre_override", "pubias_override",
                "rob_dominated_answer", "rob_substantial_answer",
                "rob_flowchart_rationale", "indirectness",
                paste0(STEP3_INDIR_SUBDOMAINS), "large_effect",
                "subgroup_explained", "pubias_wizard")
  for (id in acted_on) {
    expect_false(grepl(sprintf("id=\"%s\"", id), html, fixed = TRUE),
                 info = id)
  }
  # ... and the reasoning that moved is in there.
  for (id in c("rob_evaluation", "incon_evaluation", "impre_evaluation",
               "indir_flowchart", "indir_subdomain_table",
               "pubias_flowchart", "threshold_block_impre")) {
    expect_true(grepl(sprintf("id=\"%s\"", id), html, fixed = TRUE),
                info = id)
  }
})
