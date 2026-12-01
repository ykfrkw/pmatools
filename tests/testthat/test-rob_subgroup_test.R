# test-rob_subgroup_test.R -- Core GRADE Guide Fig 7-2, v0.12.0: the formal
# test for subgroup differences on the substantial-differences node, the
# reviewer's manual answers to both decision nodes, and the sensitivity
# analysis that accompanies a low-RoB refit.
#
# The first fixture is the case that motivated the change: a 32% shift
# between two statistically compatible subgroups (Test for subgroup
# differences p = 0.098 on the stratified forest) used to drop the high-RoB
# study.

library(testthat)
library(meta)

skip_if_not_installed("meta")

quiet_grade <- function(...) suppressMessages(suppressWarnings(grade_meta(...)))

rob_row <- function(g) {
  g$domain_assessments[g$domain_assessments$domain == "Risk of bias", ]
}
rob_fact <- function(g, key) {
  f <- domain_facts(g, "Risk of bias")
  f[f$key == key, , drop = FALSE]
}
rob_path <- function(g) {
  strsplit(rob_fact(g, "flow_path")$value, " ", fixed = TRUE)[[1L]]
}

# Three trials, OR, REML + Hartung-Knapp: high-RoB weight 47% (undominated),
# relative change -32%, subgroup test p = 0.098.
compatible_meta <- function() {
  d <- data.frame(study = c("A 2021", "B 2023", "C 2024"),
                  ee = c(18, 14, 22), ne = c(60, 45, 80),
                  ec = c(9, 6, 17), nc = c(58, 47, 78),
                  rob = c("low", "low", "high"))
  metabin(ee, ne, ec, nc, studlab = study, data = d, sm = "OR",
          method.tau = "REML", method.random.ci = "HK", common = FALSE)
}
grade_compatible <- function(...) {
  quiet_grade(compatible_meta(), rob = "rob", threshold = 1.25,
              threshold_scale = "ratio", small_values = "undesirable", ...)
}

# A clearly different high-RoB study: 40% of the weight, TE 1.0 against 0.3,
# so the shift is +93% and the subgroup test is far below 0.05.
different_meta <- function() {
  metagen(TE = c(1.0, 0.3, 0.3, 0.3), seTE = sqrt(1 / c(100, 50, 50, 50)),
          studlab = c("High-1", "Low-1", "Low-2", "Low-3"), sm = "RR",
          tau.preset = 0)
}
different_rob <- c("very_serious", "no", "no", "no")
grade_different <- function(...) {
  quiet_grade(different_meta(), rob = different_rob,
              small_values = "undesirable", threshold = 1.05,
              threshold_scale = "ratio", ...)
}

# ---- (i) a shift chance explains keeps all studies --------------------------

test_that("a shift between compatible subgroups no longer restricts the analysis", {
  g <- grade_compatible()
  row <- rob_row(g)
  expect_equal(g$rob_analysis_set, "all")
  expect_false(g$rob_refit)
  expect_equal(g$meta$k, 3L)
  expect_equal(row$judgment, "not_serious")
  expect_match(row$notes, "No substantial differences", fixed = TRUE)
  expect_match(row$notes, paste0("use results from all studies and do not ",
                                 "rate down"), fixed = TRUE)
  expect_match(row$notes, "beyond the 20% threshold, but the test for subgroup differences is not significant",
               fixed = TRUE)
  expect_match(row$notes, "chance is not excluded", fixed = TRUE)
  expect_true(all(c("pma-rob-edge-magnitude-similar", "pma-rob-leaf-all") %in%
                    rob_path(g)))

  test <- rob_fact(g, "subgroup_test")
  expect_equal(nrow(test), 1L)
  expect_equal(test$numeric, 0.0979, tolerance = 1e-3)
  expect_match(test$value, "p = 0.098", fixed = TRUE)
  expect_match(test$value, "random-effects model", fixed = TRUE)
  expect_match(test$value, "df = 1", fixed = TRUE)
})

test_that("the p-value is the one the stratified forest prints", {
  m <- compatible_meta()
  strata <- factor(c("Low risk of bias", "Low risk of bias",
                     "High risk of bias"),
                   levels = c("Low risk of bias", "High risk of bias"))
  m_sg <- update(m, subgroup = strata)
  g <- grade_compatible()
  expect_equal(g$rob_flowchart$subgroup_test$pval, m_sg$pval.Q.b.random)
  expect_equal(g$rob_flowchart$subgroup_test$statistic, m_sg$Q.b.random)
  expect_identical(g$rob_flowchart$subgroup_test$source, "meta")
  expect_false(isTRUE(g$rob_flowchart$computed_substantial))
})

test_that("rob_subgroup_alpha moves the cut-off and is validated", {
  g <- grade_compatible(rob_subgroup_alpha = 0.10)
  expect_equal(g$rob_analysis_set, "low_only")
  expect_true(g$rob_refit)
  expect_error(grade_compatible(rob_subgroup_alpha = 0), "rob_subgroup_alpha")
  expect_error(grade_compatible(rob_subgroup_alpha = 1.5), "rob_subgroup_alpha")
  expect_equal(formals(grade_meta)$rob_subgroup_alpha,
               quote(PMA_ROB_SUBGROUP_ALPHA))
  expect_equal(PMA_ROB_SUBGROUP_ALPHA, 0.05)
})

# ---- (ii) a real difference still restricts ---------------------------------

test_that("a significant subgroup difference past the threshold restricts", {
  g <- grade_different()
  row <- rob_row(g)
  expect_equal(g$rob_analysis_set, "low_only")
  expect_true(g$rob_refit)
  expect_equal(g$meta$k, 3L)
  expect_equal(row$judgment, "not_serious")
  expect_match(row$notes, "the test for subgroup differences is significant",
               fixed = TRUE)
  expect_lt(rob_fact(g, "subgroup_test")$numeric, 0.05)
  expect_gt(abs(rob_fact(g, "estimate_shift")$numeric), 0.20)
  expect_true("pma-rob-leaf-lowonly" %in% rob_path(g))
})

test_that("an uncomputable test keeps all studies and says so", {
  # A plain list cannot be refitted, and with no usable low-RoB standard
  # error the inverse-variance fallback has no second group either.
  # A common-effect analysis that cannot be refitted falls back to the
  # inverse-variance Q-between, which IS computable.
  fake <- list(
    TE = c(1.0, 0.3, 0.3, 0.3), seTE = c(0.1, 0.14, 0.14, 0.14),
    w.common = c(100, 50, 50, 50), random = FALSE, common = TRUE,
    TE.common = 0.58, seTE.common = 0.06, sm = "RR")
  row <- pmatools:::.flowchart_rob(different_rob, fake,
                                   threshold_internal = log(1.05))
  f <- attr(row, "facts")
  expect_match(f$value[f$key == "subgroup_test"],
               "inverse-variance common-effect fallback", fixed = TRUE)
  expect_equal(attr(row, "analysis_set"), "low_only")

  # A random-effects analysis does not: the common-effect Q would be
  # anticonservative beside the random-effects test, so the test is not
  # computable and all studies are kept.
  fake_re <- list(
    TE = fake$TE, seTE = fake$seTE, w.random = c(100, 50, 50, 50),
    random = TRUE, TE.random = 0.58, seTE.random = 0.06, sm = "RR")
  test_re <- pmatools:::.rob_subgroup_test(
    fake_re, different_rob == "very_serious", te_vec = fake_re$TE,
    se_vec = fake_re$seTE)
  expect_false(test_re$computable)
  expect_identical(test_re$model, "random")
  row_re <- pmatools:::.flowchart_rob(different_rob, fake_re,
                                      threshold_internal = log(1.05))
  expect_equal(attr(row_re, "analysis_set"), "all")
  expect_match(row_re$notes, "could not be computed", fixed = TRUE)

  # No usable low-RoB standard error: neither route can form the test.
  fake$seTE <- c(0.1, NA, NA, NA)
  test <- pmatools:::.rob_subgroup_test(fake, different_rob == "very_serious",
                                        te_vec = fake$TE, se_vec = fake$seTE)
  expect_false(test$computable)
  cmp <- pmatools:::.assess_rob_magnitude(
    te_all = 0.58, te_vec = fake$TE, se_vec = c(0.1, 0.14, 0.14, 0.14),
    low_idx = different_rob != "very_serious", sm = "RR",
    threshold_internal = log(1.05), subgroup_test = test)
  expect_false(cmp$substantial)
  expect_true(cmp$shift_substantial)
  expect_match(cmp$basis, "could not be computed", fixed = TRUE)
})

test_that("legacy mode is untouched by the subgroup test", {
  g_legacy <- quiet_grade(compatible_meta(), rob = "rob", threshold = 1.25,
                          threshold_scale = "ratio",
                          small_values = "undesirable",
                          rob_direction_check = TRUE)
  expect_equal(nrow(rob_fact(g_legacy, "subgroup_test")), 0L)
  # The 0.5.x five-rule reading: OR 2.62 (low) vs 1.93 (all) is a deflation,
  # not bias-favouring for an undesirable outcome, so rule 2 keeps all.
  expect_equal(g_legacy$rob_analysis_set, "all")
})

# ---- (iii) manual answers ---------------------------------------------------

test_that("a manual Yes on the substantial-differences node restricts", {
  g <- grade_compatible(rob_substantial_difference = TRUE,
                        rob_flowchart_rationale = "Clinically different.")
  row <- rob_row(g)
  expect_equal(g$rob_analysis_set, "low_only")
  expect_true(g$rob_refit)
  expect_match(row$notes, paste0("Substantial-differences node answered ",
                                 "manually by the reviewer: Yes (computed: ",
                                 "No). Rationale: Clinically different."),
               fixed = TRUE)
  expect_match(row$notes, "Computed answer, replaced: No substantial",
               fixed = TRUE)
  man <- rob_fact(g, "manual_substantial_difference")
  expect_match(man$value, "Yes (computed: No)", fixed = TRUE)
  expect_true("pma-rob-leaf-lowonly" %in% rob_path(g))
  expect_true(isTRUE(g$rob_flowchart$manual_substantial))
  expect_false(isTRUE(g$rob_flowchart$computed_substantial))
  expect_true(isTRUE(g$rob_flowchart$substantial))
})

test_that("a manual No on the substantial-differences node keeps all studies", {
  g <- grade_different(rob_substantial_difference = FALSE,
                       rob_flowchart_rationale = "Same population; chance.")
  expect_equal(g$rob_analysis_set, "all")
  expect_false(g$rob_refit)
  expect_true("pma-rob-leaf-all" %in% rob_path(g))
  expect_match(rob_fact(g, "manual_substantial_difference")$value,
               "No (computed: Yes)", fixed = TRUE)
})

test_that("a manual Yes on the dominance node rates down on all studies", {
  g <- grade_compatible(rob_dominated = TRUE,
                        rob_flowchart_rationale = "The high-RoB trial is the largest.")
  row <- rob_row(g)
  expect_equal(row$judgment, "serious")
  expect_equal(row$downgrade, -1)
  expect_equal(g$rob_analysis_set, "all")
  expect_identical(rob_path(g), c("pma-rob-node-dominance",
                                  "pma-rob-edge-dominance-yes",
                                  "pma-rob-leaf-ratedown"))
  expect_match(rob_fact(g, "manual_dominance")$value, "Yes (computed: No)",
               fixed = TRUE)
  # The arithmetic is still reported as what it was.
  expect_match(rob_fact(g, "high_rob_weight_share")$value, "dominated: no",
               fixed = TRUE)
  expect_match(rob_fact(g, "fig2_branch")$value, "answered manually",
               fixed = TRUE)
})

test_that("a manual No on the dominance node continues to the next node", {
  # 60% high-RoB weight: dominated as computed.
  m <- metagen(TE = c(1.0, 0.3, 0.3), seTE = sqrt(1 / c(150, 50, 50)),
               studlab = c("H", "L1", "L2"), sm = "RR", tau.preset = 0)
  rob <- c("very_serious", "no", "no")
  g_auto <- quiet_grade(m, rob = rob, small_values = "undesirable",
                        threshold = 1.05, threshold_scale = "ratio")
  expect_equal(rob_row(g_auto)$judgment, "serious")
  expect_true(isTRUE(g_auto$rob_flowchart$computed_dominated))
  expect_true(is.na(g_auto$rob_flowchart$computed_substantial))

  g <- quiet_grade(m, rob = rob, small_values = "undesirable",
                   threshold = 1.05, threshold_scale = "ratio",
                   rob_dominated = FALSE,
                   rob_flowchart_rationale = "Weights driven by one trial.")
  expect_equal(rob_row(g)$judgment, "not_serious")
  expect_equal(g$rob_analysis_set, "low_only")
  expect_true(all(c("pma-rob-edge-dominance-no",
                    "pma-rob-node-magnitude") %in% rob_path(g)))
  expect_false(isTRUE(g$rob_flowchart$dominated))
  expect_true(isTRUE(g$rob_flowchart$computed_dominated))

  # A substantial answer on a route that ends at the dominance node.
  g2 <- quiet_grade(m, rob = rob, small_values = "undesirable",
                    threshold = 1.05, threshold_scale = "ratio",
                    rob_substantial_difference = FALSE,
                    rob_flowchart_rationale = "n/a")
  expect_equal(rob_row(g2)$judgment, "serious")
  expect_match(rob_row(g2)$notes, "was not applied", fixed = TRUE)
})

test_that("a manual 'not dominated' is set aside when every study is high RoB", {
  m <- metagen(TE = c(1.0, 0.3, 0.4), seTE = sqrt(1 / c(150, 50, 50)),
               studlab = c("H1", "H2", "H3"), sm = "RR", tau.preset = 0)
  rob <- c("very_serious", "very_serious", "very_serious")
  g <- quiet_grade(m, rob = rob, small_values = "undesirable",
                   threshold = 1.05, threshold_scale = "ratio",
                   rob_dominated = FALSE, rob_substantial_difference = TRUE,
                   rob_flowchart_rationale = "Reviewer thinks otherwise.")
  row <- rob_row(g)
  expect_equal(row$judgment, "serious")
  expect_equal(g$rob_analysis_set, "all")
  expect_false(isTRUE(g$rob_refit))
  expect_match(row$notes, "(No) was not applied: every study is at high risk",
               fixed = TRUE)
  expect_match(row$notes, "was not applied: the route ends at the dominance",
               fixed = TRUE)
  expect_true("pma-rob-leaf-ratedown" %in% rob_path(g))
  expect_equal(nrow(rob_fact(g, "manual_dominance")), 0L)
  # Nothing applied, so nothing recorded as manual - and nothing replayed.
  expect_null(g$rob_flowchart$manual_dominated)
  expect_null(g$rob_flowchart$manual_substantial)
  expect_null(g$rob_flowchart$rationale)
  expect_true(isTRUE(g$rob_flowchart$dominated))
})

test_that("an unreached substantial answer is not replayed into analysis.R", {
  # 60% high-RoB weight: dominated, so the second node is never reached.
  m <- metagen(TE = c(1.0, 0.3, 0.3), seTE = sqrt(1 / c(150, 50, 50)),
               studlab = c("H", "L1", "L2"), sm = "RR", tau.preset = 0)
  rob <- c("very_serious", "no", "no")
  g <- quiet_grade(m, rob = rob, small_values = "undesirable",
                   threshold = 1.05, threshold_scale = "ratio",
                   rob_substantial_difference = TRUE,
                   rob_flowchart_rationale = "Unused.")
  expect_null(g$rob_flowchart$manual_substantial)
  expect_null(g$rob_flowchart$rationale)
  # Even when the caller's grade_args carry the answer (the Shiny app's
  # specs), the record of what was applied wins.
  specs <- list(
    rob_substantial_difference = list(value = TRUE, origin = "scalar"),
    rob_flowchart_rationale    = list(value = "Unused.", origin = "scalar"))
  out_dir <- tempfile(); dir.create(out_dir)
  for (ga in list(NULL, specs)) {
    zip_path <- suppressWarnings(suppressMessages(
      export_bundle(g, output_dir = out_dir,
                    bundle_name = paste0("unreached", length(ga)),
                    include = c("script"), grade_args = ga)))
    ex <- tempfile(); dir.create(ex)
    utils::unzip(zip_path, exdir = ex)
    script <- paste(readLines(list.files(ex, "analysis.R$",
                                         full.names = TRUE,
                                         recursive = TRUE)), collapse = "\n")
    expect_no_match(script, "rob_substantial_difference = TRUE",
                    fixed = TRUE)
    expect_no_match(script, "Unused.", fixed = TRUE)
  }
})

test_that("manual answers need a rationale, a flowchart, and a flag", {
  expect_error(grade_compatible(rob_dominated = TRUE),
               "rob_flowchart_rationale is required")
  expect_error(grade_compatible(rob_substantial_difference = FALSE,
                                rob_flowchart_rationale = "   "),
               "rob_flowchart_rationale is required")
  expect_error(grade_compatible(rob_dominated = NA,
                                rob_flowchart_rationale = "x"),
               "rob_dominated must be NULL")
  expect_error(quiet_grade(compatible_meta(), rob = "some_concerns",
                           rob_rationale = "scalar", threshold = 1.25,
                           threshold_scale = "ratio",
                           small_values = "undesirable",
                           rob_dominated = TRUE,
                           rob_flowchart_rationale = "x"),
               "scalar rob override")
})

test_that("manual answers apply under the legacy rule set too", {
  g <- quiet_grade(compatible_meta(), rob = "rob", threshold = 1.25,
                   threshold_scale = "ratio", small_values = "undesirable",
                   rule_set = "core_grade_bmj_2025",
                   rob_substantial_difference = TRUE,
                   rob_flowchart_rationale = "Reviewer judgment.")
  expect_equal(g$rob_analysis_set, "low_only")
  expect_match(rob_row(g)$notes, "answered manually by the reviewer",
               fixed = TRUE)
})

# ---- (iv) the sensitivity analysis ------------------------------------------

test_that("a low-RoB refit carries the all-studies sensitivity analysis", {
  g <- grade_different()
  sens <- g$rob_sensitivity
  expect_false(is.null(sens))
  expect_identical(sens$label,
                   "Sensitivity analysis including high risk of bias studies")
  expect_equal(sens$k, 4L)
  expect_equal(sens$estimate, exp(g$meta_full$TE.random), tolerance = 1e-8)
  expect_equal(sens$lower, exp(g$meta_full$lower.random), tolerance = 1e-8)
  expect_identical(sens$effect, format_effect(g$meta_full, "relative"))
  # The rated estimate is the refit, and it is a different one.
  expect_false(isTRUE(all.equal(exp(g$meta$TE.random), sens$estimate)))

  expect_null(grade_compatible()$rob_sensitivity)
})

test_that("the SoF tables show the sensitivity analysis only as a footnote", {
  skip_if_not_installed("flextable")
  g <- grade_different()
  footer <- function(ft) paste(unlist(ft$footer$dataset), collapse = " ")
  body   <- function(ft) paste(unlist(ft$body$dataset), collapse = " ")
  for (style in c("gradepro", "bmj")) {
    ft <- sof_table(g, style = style)
    expect_match(footer(ft),
                 "Sensitivity analysis including high risk of bias studies: ",
                 fixed = TRUE)
    expect_match(footer(ft), g$rob_sensitivity$effect, fixed = TRUE)
    expect_no_match(body(ft), g$rob_sensitivity$effect, fixed = TRUE)
  }
})

test_that("the bundled analysis.R replays the manual answers", {
  g <- grade_compatible(rob_substantial_difference = TRUE,
                        rob_flowchart_rationale = "Clinically different.")
  out_dir <- tempfile(); dir.create(out_dir)
  zip_path <- suppressWarnings(suppressMessages(
    export_bundle(g, output_dir = out_dir, bundle_name = "manual",
                  include = c("script"))))
  ex <- tempfile(); dir.create(ex)
  utils::unzip(zip_path, exdir = ex)
  script <- paste(readLines(list.files(ex, "analysis.R$", full.names = TRUE,
                                       recursive = TRUE)), collapse = "\n")
  expect_match(script, "rob_substantial_difference = TRUE", fixed = TRUE)
  expect_match(script, "rob_dominated           = NULL", fixed = TRUE)
  expect_match(script, "rob_flowchart_rationale = \"Clinically different.\"",
               fixed = TRUE)
  expect_match(script, "rob_subgroup_alpha      = 0.05", fixed = TRUE)
  expect_match(script, "plot_forest(g$meta,", fixed = TRUE)
})
