# test-step3-verdict.R - the verdict card that opens each Step 3 domain tab
# (R/step3_verdict.R): the one-sentence reason, the Auto / Manual decision,
# and the layout rule that the reasoning collapses while every input the
# reviewer must act on stays outside the collapsed Why?.
#
# The reason sentence restates a fact the package recorded, so most cases
# below hand it a hand-built facts table shaped like domain_facts(); one test
# rates a real analysis through the staged package to catch a fact key that
# was renamed under it.

library(testthat)

.facts <- function(...) {
  pairs <- list(...)
  data.frame(key = names(pairs), label = names(pairs),
             value = unlist(pairs, use.names = FALSE),
             stringsAsFactors = FALSE)
}

# ----- Reason sentence ------------------------------------------------------

test_that("an unrated domain says so rather than inventing a reason", {
  expect_match(step3_domain_reason("Risk of bias", NULL), "^Not rated yet")
})

test_that("a scalar override in force is explained in the reviewer's words", {
  out <- step3_domain_reason("Imprecision", "very_serious",
                             facts = .facts(fig4_path = "ignored -> x"),
                             override_rationale = "few events overall")
  expect_identical(out, "Set by the reviewer: few events overall.")
})

test_that("Risk of bias reads the Fig 7-2 branch fact", {
  out <- step3_domain_reason("Risk of bias", "not_serious",
    facts = .facts(high_rob_studies = "1 of 5",
                   fig2_branch = paste("not dominated; no substantial",
                                       "difference -> use all studies")))
  expect_identical(out,
    "Not dominated; no substantial difference: use all studies.")
})

test_that("Inconsistency reads the zone decision and keeps its full stop", {
  out <- step3_domain_reason("Inconsistency", "not_serious",
    facts = .facts(i2 = "37%", zone_decision = paste(
      "Largest single-zone share 80% >= 80% -> direction consistent,",
      "do not rate down.")))
  expect_identical(out, paste("Largest single-zone share 80% >= 80%:",
                              "direction consistent, do not rate down."))
})

test_that("Imprecision reads the Fig 4 path, later arrows become 'then'", {
  out <- step3_domain_reason("Imprecision", "serious",
    facts = .facts(fig4_path = "CI crosses -> OIS not met -> rate down one"))
  expect_identical(out, "CI crosses: OIS not met, then rate down one.")
})

test_that("Publication bias names the leaf the route ended on", {
  facts <- .facts(k = "5", flow_path = paste(
    "pma-pubias-node-q0 pma-pubias-edge-q0-yes pma-pubias-node-q2",
    "pma-pubias-node-q4 pma-pubias-edge-q4-no pma-pubias-leaf-nodown-q4"))
  expect_identical(step3_domain_reason("Publication bias", "not_serious",
                                       facts = facts),
                   unname(STEP3_PUBIAS_LEAF_REASONS[
                     "pma-pubias-leaf-nodown-q4"]))
  # Every leaf the figure draws has a sentence; one without falls back to
  # the note rather than to nothing.
  expect_true(all(nzchar(STEP3_PUBIAS_LEAF_REASONS)))
  odd <- .facts(flow_path = "pma-pubias-leaf-somewhere-new")
  expect_identical(step3_domain_reason("Publication bias", "serious",
                                       facts = odd,
                                       notes = "Q1: small studies. Q2: more."),
                   "Q1: small studies.")
})

test_that("Indirectness names the PICO answer the worst case landed on", {
  none <- step3_domain_reason("Indirectness", "not_serious",
                              indir_subdomains = NULL)
  expect_match(none, "overall rating")

  fine <- data.frame(subdomain = c("Population", "Outcome"),
                     judgment = c("no_difference", "similar_definition"),
                     stringsAsFactors = FALSE)
  expect_match(step3_domain_reason("Indirectness", "not_serious",
                                   indir_subdomains = fine),
               "None of the four PICO answers")

  bad <- data.frame(subdomain = c("Population", "Outcome"),
                    judgment = c("dissimilar", "surrogate_far"),
                    stringsAsFactors = FALSE)
  out <- step3_domain_reason("Indirectness", "very_serious",
                             indir_subdomains = bad)
  expect_match(out, "Outcome (Surrogate, far from the patient-important",
               fixed = TRUE)
  expect_false(grepl("Population", out))
})

test_that("with no fact, the first sentence of the note is used, then the label", {
  expect_identical(
    step3_domain_reason("Inconsistency", "serious", facts = NULL,
                        notes = "AUTO Step 1: I2 > 30%. More text here."),
    "AUTO Step 1: I2 > 30%.")
  expect_identical(step3_domain_reason("Inconsistency", "serious"),
                   "Serious.")
})

test_that("a long fact is cut at a word, not mid-word", {
  long <- paste(rep("alpha", 80), collapse = " ")
  out <- step3_reason_sentence(long, max_chars = 40L)
  expect_lte(nchar(out), 44L)
  expect_match(out, "alpha \\.\\.\\.$")
})

test_that("a real rating gives every flowcharted domain a sentence", {
  pkg <- pma_vendored_pkg()
  if (is.null(pkg)) skip("No staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if_not_installed("meta")
  m <- meta::metagen(TE = log(c(0.6, 0.8, 0.7, 1.1, 0.5)),
                     seTE = c(0.2, 0.25, 0.3, 0.2, 0.35),
                     studlab = paste0("S", 1:5), sm = "RR")
  g <- suppressMessages(suppressWarnings(pkg$grade_meta(
    m, rob = c("no", "no", "very_serious", "no", "no"),
    small_values = "undesirable", threshold = 1.1,
    threshold_scale = "ratio", outcome_name = "X")))
  for (domain in c("Risk of bias", "Inconsistency", "Imprecision",
                   "Publication bias")) {
    row <- g$domain_assessments[g$domain_assessments$domain == domain, ]
    out <- step3_domain_reason(domain, row$judgment,
                               facts = pkg$domain_facts(g, domain),
                               notes = row$notes)
    expect_true(nzchar(out), info = domain)
    expect_false(grepl("->", out, fixed = TRUE), info = domain)
    expect_false(grepl("^Not rated", out), info = domain)
  }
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
