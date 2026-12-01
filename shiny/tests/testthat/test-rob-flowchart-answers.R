# The Risk of Bias tab's manual answers to Core GRADE Guide Fig 7-2's two
# decision nodes, and what the app presents once the flowchart restricts the
# evidence to low risk of bias studies (pmatools 0.12.0;
# R/column_roles.R, R/outcome_provenance.R, R/outcome_bank.R).
#
# Two contracts. The inputs map to grade_meta() arguments exactly - a node on
# Auto sends nothing, a manual answer travels with its rationale or not at
# all - and the same arguments reach the bundled analysis.R. And after a
# low-RoB refit, every surface that presents a result reads g$meta (the
# refit), with the all-studies analysis only in the labelled sensitivity
# block.

# ----- input -> grade_meta() arguments ---------------------------------------

test_that("Auto sends nothing, a manual answer needs its rationale", {
  none <- pma_rob_flowchart_args("auto", "auto", "")
  expect_identical(none$status, "none")
  expect_identical(none$args, list())
  expect_identical(pma_rob_flowchart_args(NULL, NULL, NULL)$status, "none")

  missing <- pma_rob_flowchart_args("yes", "auto", "   ")
  expect_identical(missing$status, "rationale_missing")
  expect_identical(missing$args, list())

  dom <- pma_rob_flowchart_args("yes", "auto", " Largest trial. ")
  expect_identical(dom$status, "applied")
  expect_identical(dom$args, list(rob_dominated = TRUE,
                                  rob_flowchart_rationale = "Largest trial."))
  expect_false("rob_substantial_difference" %in% names(dom$args))

  sub <- pma_rob_flowchart_args("auto", "no", "Chance.")
  expect_identical(sub$args, list(rob_substantial_difference = FALSE,
                                  rob_flowchart_rationale = "Chance."))

  both <- pma_rob_flowchart_args("no", "yes", "Both.")
  expect_identical(both$args$rob_dominated, FALSE)
  expect_identical(both$args$rob_substantial_difference, TRUE)
})

test_that("the scalar override bypasses the manual answers", {
  out <- pma_rob_flowchart_args("yes", "no", "x", bypassed = TRUE)
  expect_identical(out$status, "bypassed")
  expect_identical(out$args, list())
})

test_that("the radio labels are fixed; the computed answer is its own line", {
  expect_identical(PMA_ROB_NODE_CHOICE_NAMES,
                   c("Auto (use the computed answer)", "Yes", "No"))
  expect_identical(pma_rob_node_computed_text(TRUE), "Computed answer: Yes")
  expect_identical(pma_rob_node_computed_text(FALSE), "Computed answer: No")
  expect_identical(pma_rob_node_computed_text(NA),
                   "Computed answer: not reached")
  expect_identical(pma_rob_node_computed_text(NULL),
                   "Computed answer: not yet computed")
  expect_identical(pma_rob_node_computed_text(NULL, bypassed = TRUE),
                   "Computed answer: flowchart bypassed (rating overridden)")
  expect_identical(pma_rob_node_computed_text(TRUE, bypassed = TRUE),
                   "Computed answer: flowchart bypassed (rating overridden)")
  expect_identical(PMA_ROB_NODE_CHOICE_VALUES, c("auto", "yes", "no"))
  expect_null(pma_rob_node_value("auto"))
  expect_true(pma_rob_node_value("yes"))
  expect_false(pma_rob_node_value("no"))
})

test_that("the three inputs are outcome answers, rendered on the RoB tab", {
  ids <- c("rob_dominated_answer", "rob_substantial_answer",
           "rob_flowchart_rationale")
  expect_true(all(ids %in% PMA_OUTCOME_INPUT_IDS$rob))
  expect_true(all(ids %in% pma_restorable_input_ids()))
  html <- as.character(step3_ui())
  for (id in ids) expect_match(html, sprintf("id=\"%s\"", id), fixed = TRUE)
  expect_match(html, "Auto (use the computed answer)", fixed = TRUE)
  for (id in c("rob_dominated_computed", "rob_substantial_computed",
               "rob_sensitivity_summary", "rob_sensitivity_text",
               "rob_sensitivity_forest")) {
    expect_match(html, sprintf("id=\"%s\"", id), fixed = TRUE)
  }
  # The sensitivity container is static: a <details> in the UI itself.
  expect_match(html, "pma-rob-sensitivity", fixed = TRUE)
  expect_match(html, "output.rob_sensitivity_shown", fixed = TRUE)
})

test_that("no server code re-sends the node radios' selection", {
  src <- paste(readLines(file.path(PMA_APP_ROOT, "R", "step3_grade.R"), warn = FALSE),
               collapse = "\n")
  expect_false(grepl("updateRadioButtons\\([^)]*rob_(dominated|substantial)",
                     src))
})

# ----- the bundled analysis.R --------------------------------------------------

test_that("manual answers are emitted into the grade_args specs", {
  args <- c(list(rob = c("low", "high")),
            pma_rob_flowchart_args("auto", "yes", "Reviewer.")$args)
  specs <- pma_grade_arg_specs(args)
  expect_identical(specs[["rob_substantial_difference"]]$value, TRUE)
  expect_identical(specs[["rob_flowchart_rationale"]]$value, "Reviewer.")
  # A node left on Auto is absent, not present-and-null.
  expect_false("rob_dominated" %in% names(specs))

  auto <- pma_grade_arg_specs(c(list(rob = c("low", "high")),
                                pma_rob_flowchart_args("auto", "auto", "")$args))
  expect_false(any(c("rob_dominated", "rob_substantial_difference",
                     "rob_flowchart_rationale") %in% names(auto)))
})

# ----- a real rating -----------------------------------------------------------

skip_if_no_pkg <- function() {
  pkg <- pma_vendored_pkg()
  if (is.null(pkg)) skip("No staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if_not_installed("meta")
  pkg
}

different_rating <- function(pkg, ...) {
  m <- meta::metagen(TE = c(1.0, 0.3, 0.3, 0.3),
                     seTE = sqrt(1 / c(100, 50, 50, 50)),
                     studlab = c("High-1", "Low-1", "Low-2", "Low-3"),
                     sm = "RR", tau.preset = 0)
  suppressMessages(suppressWarnings(pkg$grade_meta(
    m, rob = c("very_serious", "no", "no", "no"),
    small_values = "undesirable", threshold = 1.05,
    threshold_scale = "ratio", outcome_name = "Response", ...)))
}

test_that("a banked outcome recovers its manual answers for the script", {
  pkg <- skip_if_no_pkg()
  g <- different_rating(pkg, rob_substantial_difference = FALSE,
                        rob_flowchart_rationale = "Chance.")
  args <- pma_outcome_grade_args(g)
  expect_identical(args[["rob_substantial_difference"]], FALSE)
  expect_identical(args[["rob_flowchart_rationale"]], "Chance.")
  expect_null(args[["rob_dominated"]])

  plain <- pma_outcome_grade_args(different_rating(pkg))
  expect_false(any(c("rob_dominated", "rob_substantial_difference",
                     "rob_flowchart_rationale") %in% names(plain)))
})

test_that("after a low-RoB refit the presented analysis is g$meta", {
  pkg <- skip_if_no_pkg()
  g <- different_rating(pkg)
  expect_identical(g$rob_analysis_set, "low_only")
  expect_true(isTRUE(g$rob_refit))

  full <- g$meta_full
  shown <- pma_presented_meta(g, fallback = full)
  expect_identical(shown, g$meta)
  expect_equal(shown$k, 3L)
  expect_false("High-1" %in% shown$studlab)

  # No refit: the Step 2 analysis stands.
  g_all <- different_rating(pkg, rob_substantial_difference = FALSE,
                            rob_flowchart_rationale = "Chance.")
  expect_identical(pma_presented_meta(g_all, fallback = full), full)
  expect_identical(pma_presented_meta(NULL, fallback = full), full)

  expect_false(identical(pma_meta_signature(g$meta),
                         pma_meta_signature(full)))
  expect_identical(pma_meta_signature(g$meta), pma_meta_signature(g$meta))
})

test_that("a random -> common switch replaces the presented analysis", {
  skip_if_not_installed("meta")
  random <- meta::metagen(TE = c(0.1, 0.5, 0.3, 0.9),
                          seTE = c(0.2, 0.25, 0.3, 0.2),
                          studlab = paste0("S", 1:4), sm = "SMD",
                          random = TRUE, common = FALSE)
  common <- stats::update(random, random = FALSE, common = TRUE)
  # No refit: the presented analysis is the Step 2 one, whichever model.
  expect_identical(pma_presented_meta(NULL, fallback = common), common)
  # A new Step 2 analysis always replaces it...
  expect_true(pma_presented_meta_changed(random, common, ma_changed = TRUE))
  # ...and even judged by the signature alone the two are different analyses.
  expect_false(identical(pma_meta_signature(random),
                         pma_meta_signature(common)))
  expect_true(pma_presented_meta_changed(random, common, ma_changed = FALSE))
  hk <- stats::update(random, method.random.ci = "HK")
  expect_true(pma_presented_meta_changed(random, hk, ma_changed = FALSE))
  # A re-rating of the same analysis does not.
  expect_false(pma_presented_meta_changed(random, random, ma_changed = FALSE))
  expect_true(pma_presented_meta_changed(NULL, random, ma_changed = FALSE))
})

test_that("the SoF and the banner present the refit, all studies as sensitivity", {
  pkg <- skip_if_no_pkg()
  skip_if_not_installed("flextable")
  g <- different_rating(pkg)
  low_effect  <- pkg$format_effect(g$meta, "relative")
  full_effect <- pkg$format_effect(g$meta_full, "relative")

  ft <- pkg$sof_table(g, style = "gradepro")
  body   <- paste(unlist(ft$body$dataset), collapse = " ")
  footer <- paste(unlist(ft$footer$dataset), collapse = " ")
  expect_match(body, sub(" .*", "", low_effect), fixed = TRUE)
  expect_match(body, low_effect, fixed = TRUE)
  expect_no_match(body, full_effect, fixed = TRUE)
  expect_match(footer, paste0("Sensitivity analysis including high risk of ",
                              "bias studies: ", full_effect), fixed = TRUE)

  banner <- as.character(pma_analysis_set_banner(g))
  expect_match(banner, "Rated: low risk of bias only (3)", fixed = TRUE)
  expect_match(banner, paste0("Sensitivity analysis: including high risk ",
                              "of bias studies (4)"), fixed = TRUE)
  expect_lt(regexpr("Rated: low risk", banner, fixed = TRUE),
            regexpr("Sensitivity analysis: including", banner, fixed = TRUE))

  expect_identical(pma_rob_sensitivity_summary(g),
                   paste0("Sensitivity analysis: including high risk of ",
                          "bias studies (4 studies)"))
  expect_match(pma_rob_sensitivity_text(g), "Not the analysis rated",
               fixed = TRUE)
  expect_match(pma_rob_sensitivity_text(g), full_effect, fixed = TRUE)

  g_all <- different_rating(pkg, rob_substantial_difference = FALSE,
                            rob_flowchart_rationale = "Chance.")
  expect_null(pma_rob_sensitivity_summary(g_all))
  expect_null(pma_rob_sensitivity_text(g_all))

  # The banner does not claim the control-group risk follows the refit.
  expect_no_match(banner, "the baseline risk, the forest", fixed = TRUE)
  expect_match(banner, "stays the all-studies risk", fixed = TRUE)
})
