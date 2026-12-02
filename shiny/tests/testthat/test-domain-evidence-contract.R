# test-domain-evidence-contract.R - section 2's models against a REAL rating
#
# The models in R/step3_evidence.R and R/step3_evidence_answers.R read the
# package's facts by pattern ("6 of 17 ...", "dominance threshold 55%",
# "observed 4808 / target 3961 ...", "[1.62, 3.34]"). A wording change in
# R/domain_*.R would turn every tile into a dash without any unit test
# noticing, because those tests feed hand-written facts. This file runs the
# vendored grade_meta() on the sample dataset (binary, odds ratio, 17
# studies, a per-study risk of bias column) and requires every tile of every
# domain to come back with a value.
#
# Reads inst/extdata/cbti_depression.csv and the staged package
# (pma_vendored_pkg(), helper-app.R). Writes nothing. THE ADMISSION RULE: a
# test that needs a real grade_meta() rating to check a section 2 model
# belongs here; a test of a model's own logic on made-up facts belongs in
# test-domain-evidence.R.

library(testthat)

.contract_sample <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "extdata",
                       "cbti_depression.csv"),
             file.path(dirname(PMA_APP_ROOT), "inst", "extdata",
                       "cbti_depression.csv"))
  hit <- Filter(file.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

.contract_rating <- function() {
  pkg <- pma_vendored_pkg()
  skip_if(is.null(pkg), "no staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if(is.na(.contract_sample), "no sample dataset in this checkout")
  data <- pkg$ingest_data(utils::read.csv(.contract_sample), format = "long")
  ma <- suppressWarnings(pkg$run_ma(data, outcome_type = "binary", sm = "OR",
                                    experimental_label = "CBT-I",
                                    control_label = "Control"))
  rob <- data$rob[match(ma$studlab, data$studlab)]
  g <- suppressWarnings(pkg$grade_meta(ma, rob = rob, threshold = 0.05,
                                       threshold_scale = "ard",
                                       small_values = "undesirable"))
  list(pkg = pkg, ma = ma, g = g)
}

.tile_value <- function(model, label) {
  Filter(function(t) identical(t$label, label), model$tiles)[[1L]]$value
}

.expect_all_available <- function(model, domain) {
  for (tile in model$tiles) {
    expect_true(tile$available, info = paste(domain, "-", tile$label))
  }
}

test_that("a real rating fills every tile of every rated domain", {
  r <- .contract_rating()
  facts <- function(domain) r$pkg$domain_facts(r$g, domain)

  rob <- step3_evidence_rob(facts("Risk of bias"),
                            analysis_set = r$g$rob_analysis_set %||% "all")
  .expect_all_available(rob, "Risk of bias")
  expect_identical(rob$visual$type, "weight_bar")

  incon <- step3_evidence_incon(facts("Inconsistency"), r$g$meta)
  .expect_all_available(incon, "Inconsistency")
  expect_identical(incon$visual$type, "zone_bar")

  impre <- step3_evidence_impre(facts("Imprecision"), r$g)
  .expect_all_available(impre, "Imprecision")
  expect_identical(impre$visual$type, "number_line")
  expect_true(impre$visual$log)
  # The axis reaches the whole interval on the real numbers too.
  scale <- step3_number_line_scale(impre$visual)
  expect_lte(scale$domain[1], impre$visual$lower)
  expect_gte(scale$domain[2], impre$visual$upper)
})

test_that("a real analysis fills the Publication bias tiles at k >= 10", {
  r <- .contract_rating()
  egger <- suppressWarnings(meta::metabias(r$ma, method.bias = "linreg"))
  trimfill <- suppressWarnings(meta::trimfill(r$ma))
  pub <- step3_evidence_pubias(
    k = r$ma$k, egger = list(feasible = TRUE, p = egger$p.value),
    unpublished = "no", reached_q4 = TRUE, trimfill = trimfill, meta = r$ma)
  .expect_all_available(pub, "Publication bias")
  expect_identical(pub$visual$type, "funnel")
  expect_match(.tile_value(pub, "Trim-and-fill"), " added; pooled ",
               fixed = TRUE)
})
