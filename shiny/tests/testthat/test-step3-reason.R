# test-step3-reason.R - the one plain-language sentence under each domain
# verdict (R/step3_reason.R).
#
# Every branch the figures draw has a fixed sentence keyed on its flow_path
# leaf, with numbers read off the facts. The cases below hand
# step3_domain_reason() hand-built facts tables shaped like domain_facts();
# the last test rates a real analysis through the staged package to catch a
# leaf id or fact key renamed under it.

library(testthat)

.facts <- function(..., path = NULL, numeric = list()) {
  pairs <- list(...)
  if (!is.null(path)) pairs$flow_path <- paste(path, collapse = " ")
  num <- vapply(names(pairs), function(k) {
    if (k %in% names(numeric)) as.numeric(numeric[[k]]) else NA_real_
  }, numeric(1))
  data.frame(key = names(pairs), label = names(pairs),
             value = unlist(pairs, use.names = FALSE),
             numeric = unname(num), stringsAsFactors = FALSE)
}

# ----- Before a rating, and the reviewer's own words ----------------------

test_that("an unrated domain says so rather than inventing a reason", {
  expect_match(step3_domain_reason("Risk of bias", NULL), "^Not rated yet")
})

test_that("a pending domain says the questions are unanswered", {
  expect_identical(
    step3_domain_reason("Publication bias", "not_serious", pending = TRUE),
    "Not answered yet: work through the questions below.")
})

test_that("a scalar override is explained in the reviewer's words, unmangled", {
  out <- step3_domain_reason("Imprecision", "very_serious",
                             facts = .facts(path = "pma-impre-leaf-down1"),
                             override_rationale = "few events -> wide CI")
  expect_identical(out, "Set by the reviewer: few events -> wide CI.")
})

test_that("a long rationale is cut at a word, not mid-word", {
  long <- paste(rep("alpha", 80), collapse = " ")
  out <- step3_domain_reason("Risk of bias", "serious",
                             override_rationale = long)
  expect_lte(nchar(out), STEP3_REASON_MAX_CHARS + 5L)
  expect_match(out, "alpha \\.\\.\\.$")
})

test_that("a branch with no sentence falls back to the label, not the notes", {
  out <- step3_domain_reason("Inconsistency", "serious",
                             facts = .facts(path = "pma-incon-leaf-new"),
                             notes = "AUTO Step 1: I2 > 30% -> next")
  expect_identical(out, "Serious. The reasoning is under Decision below.")
})

# ----- Risk of bias (Fig 7-2) -------------------------------------------------

test_that("Risk of bias: every Fig 7-2 leaf has its sentence", {
  expect_identical(
    step3_domain_reason("Risk of bias", "not_serious",
      facts = .facts(high_rob_studies = "0 of 5")),
    "No study is at high risk of bias: not rated down.")
  expect_identical(
    step3_domain_reason("Risk of bias", "serious",
      facts = .facts(high_rob_studies = "3 of 5 (S1, S2, S3)",
                     high_rob_weight_share = "64% (dominance threshold 50%)",
                     path = "pma-rob-leaf-ratedown")),
    paste("High risk of bias studies carry most of the weight (64%): all",
          "studies are used and certainty is rated down."))
  expect_identical(
    step3_domain_reason("Risk of bias", "not_serious",
      facts = .facts(high_rob_studies = "2 of 6",
                     path = "pma-rob-leaf-lowonly")),
    paste("Low and high risk of bias studies give different results: the",
          "analysis uses the 4 low risk of bias studies only, and is not",
          "rated down."))
  expect_identical(
    step3_domain_reason("Risk of bias", "not_serious",
      facts = .facts(high_rob_studies = "1 of 5",
                     high_rob_weight_share = "16% (dominance threshold 50%)",
                     path = "pma-rob-leaf-all")),
    paste("High risk of bias studies carry 16% of the weight and agree with",
          "the rest: not rated down."))
  expect_match(
    step3_domain_reason("Risk of bias", "not_serious",
      facts = .facts(high_rob_studies = "1 of 5",
                     high_rob_weight_share = "16%",
                     fig2_branch = "not assessable (one low-RoB study)",
                     path = "pma-rob-leaf-all")),
    "could not be compared with the rest: not rated down.$")
})

test_that("Risk of bias says when the reviewer answered the node", {
  out <- step3_domain_reason("Risk of bias", "not_serious",
    facts = .facts(high_rob_studies = "1 of 5",
                   high_rob_weight_share = "16%",
                   manual_substantial_difference = "No",
                   path = "pma-rob-leaf-all"))
  expect_true(endsWith(out, "not rated down (answered by the reviewer)."))
})

# ----- Inconsistency (Fig 2) -------------------------------------------------

test_that("Inconsistency: every Fig 2 leaf has its sentence", {
  expect_identical(
    step3_domain_reason("Inconsistency", "not_serious",
      facts = .facts(i2 = "21.4%", path = "pma-incon-leaf-nodown1")),
    "Study results are similar (I² = 21%): not rated down.")
  expect_identical(
    step3_domain_reason("Inconsistency", "not_serious",
      facts = .facts(zone_decision = "x", path = "pma-incon-leaf-nodown2",
                     numeric = list(zone_decision = 0.8))),
    "80% of studies fall on the same side of the threshold: not rated down.")
  expect_identical(
    step3_domain_reason("Inconsistency", "serious",
      facts = .facts(path = "pma-incon-leaf-down1-scattered")),
    paste("Studies agree on direction but differ in the size of the effect:",
          "rated down one level."))
  zones <- "2 above, 0 within, 3 below (threshold 0.9, k = 5)"
  expect_identical(
    step3_domain_reason("Inconsistency", "very_serious",
      facts = .facts(zone_counts = zones, path = "pma-incon-leaf-down2")),
    paste("Studies fall on both sides of the threshold (40% above vs 60%",
          "below): rated down two levels."))
  expect_match(
    step3_domain_reason("Inconsistency", "not_serious",
      facts = .facts(zone_counts = zones, path = "pma-incon-leaf-nodown3")),
    "explained by a credible subgroup: not rated down.$")
})

test_that("Inconsistency on a rare outcome points at the forest plot", {
  out <- step3_domain_reason("Inconsistency", "not_serious",
    facts = .facts(i2_assessable = "no (rare events)",
                   path = "pma-incon-node-step1"))
  expect_match(out, "^Too few events to judge inconsistency")
  expect_match(out, "inspect the forest plot.$")
})

# ----- Imprecision (Fig 4) ----------------------------------------------------

test_that("Imprecision: the interval leaves", {
  expect_match(step3_domain_reason("Imprecision", "not_serious",
    facts = .facts(path = "pma-impre-leaf-nodown-moderate")),
    "stays on one side of the threshold: not rated down.$")
  expect_match(step3_domain_reason("Imprecision", "serious",
    facts = .facts(path = "pma-impre-leaf-down1")),
    "crosses the threshold.*rated down one level.$")
  expect_match(step3_domain_reason("Imprecision", "very_serious",
    facts = .facts(path = "pma-impre-leaf-down2-both")),
    "both important benefit and important harm: rated down two levels.$")
})

test_that("Imprecision: the OIS leaves interpolate the sample size", {
  ois <- "computed; observed 427 / target 1712 N = 25%"
  path <- c("pma-impre-node-large", "pma-impre-node-ois")
  expect_identical(
    step3_domain_reason("Imprecision", "serious",
      facts = .facts(ois = ois, path = c(path, "pma-impre-leaf-down1-ois"))),
    paste("The interval is clear of the threshold, but the effect is",
          "implausibly large, so the sample size was checked: too few",
          "participants (427 of 1712 needed), rated down one level."))
  met <- step3_domain_reason("Imprecision", "not_serious",
    facts = .facts(ois = "observed 2000 / target 1712 N",
                   path = c(path, "pma-impre-leaf-nodown-ois")))
  expect_match(met, "enough participants (2000 of 1712 needed), not rated down.",
               fixed = TRUE)
  events <- step3_domain_reason("Imprecision", "very_serious",
    facts = .facts(ois = "observed 40 / target 300 events",
                   path = c(path, "pma-impre-leaf-down2-ois")))
  expect_match(events, "far too few events (40 of 300 needed)", fixed = TRUE)
  rule800 <- step3_domain_reason("Imprecision", "not_serious",
    facts = .facts(fig4_path = "continuous; total N = 950 >= 800",
                   path = c(path, "pma-impre-leaf-nodown-ois")))
  expect_match(rule800, "(950 of 800 needed)", fixed = TRUE)
})

# ----- Publication bias (Fig 9-1) --------------------------------------------

test_that("Publication bias: every Fig 9-1 leaf has its sentence", {
  leaf <- function(id, notes = NULL, ...) {
    step3_domain_reason("Publication bias", "not_serious",
                        facts = .facts(..., path = id), notes = notes)
  }
  expect_match(leaf("pma-pubias-leaf-nodown-q0"),
               "not an important effect")
  expect_match(leaf("pma-pubias-leaf-down1-q1"), "industry sponsored")
  expect_match(leaf("pma-pubias-leaf-nodown-registry"), "registries")
  expect_identical(leaf("pma-pubias-leaf-down1-q3"),
                   "Egger's test shows funnel-plot asymmetry: rated down one level.")
  expect_identical(leaf("pma-pubias-leaf-nodown-q3"),
    "Egger's test shows no clear funnel-plot asymmetry: not rated down.")
  expect_match(leaf("pma-pubias-leaf-nodown-q3", notes = "Q3 (manual): no"),
               "^The funnel plot shows no clear asymmetry \\(visual judgment\\)")
  expect_match(leaf("pma-pubias-leaf-down1-q3", notes = "Q3 (manual): yes"),
               "^The funnel plot looks asymmetric")
  expect_identical(leaf("pma-pubias-leaf-nodown-q4"),
    paste("Fewer than 10 studies, so no statistical test; no unpublished",
          "studies reported: not rated down."))
  expect_match(leaf("pma-pubias-leaf-down1-q4"),
               "unpublished studies were found: rated down one level.$")
})

test_that("Publication bias words assumptions as assumptions", {
  egger <- step3_domain_reason("Publication bias", "not_serious",
    facts = .facts(path = "pma-pubias-leaf-nodown-q3"),
    notes = "Egger's test could not be computed. QUALITATIVE ASSESSMENT REQUIRED")
  expect_match(egger, "^Egger's test could not be computed")
  expect_match(egger, "qualitative assessment is needed.$")
  assumed <- step3_domain_reason("Publication bias", "not_serious",
    facts = .facts(path = "pma-pubias-leaf-nodown-q4"),
    notes = "Q4: assumed 'no' (not answered).")
  expect_match(assumed, "assumed absent: not rated down (assumed).",
               fixed = TRUE)
  rare <- step3_domain_reason("Publication bias", "not_serious",
    facts = .facts(rare_flow = "yes", path = "pma-pubias-leaf-nodown-q4"))
  expect_match(rare, "^Too few events for a statistical test")
})

# ----- Indirectness (Fig 8-2) --------------------------------------------------

test_that("Indirectness names the PICO answer the worst case landed on", {
  expect_match(step3_domain_reason("Indirectness", "not_serious"),
               "no PICO answer was given")
  fine <- data.frame(subdomain = c("Population", "Outcome"),
                     judgment = c("no_difference", "similar_definition"),
                     stringsAsFactors = FALSE)
  expect_match(step3_domain_reason("Indirectness", "not_serious",
                                   indir_subdomains = fine),
               "None of the four PICO answers")
  surrogate <- data.frame(subdomain = c("Population", "Outcome"),
                          judgment = c("no_difference", "surrogate_close"),
                          stringsAsFactors = FALSE)
  expect_identical(step3_domain_reason("Indirectness", "serious",
                                       indir_subdomains = surrogate),
                   "Rated down because of: Outcome (surrogate outcome).")
})

# ----- Against a real rating ---------------------------------------------------

test_that("a real rating gives every flowcharted domain a leaf sentence", {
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
    expect_false(grepl("under Why", out, fixed = TRUE), info = domain)
    expect_false(grepl("->", out, fixed = TRUE), info = domain)
    expect_false(grepl("^Not rated", out), info = domain)
  }
})
