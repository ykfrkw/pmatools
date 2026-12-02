# test-session-roundtrip.R - save a rated session, load it, and get the same
# rating back (R/session_io.R, shiny/SPEC.md 3.5.4).
#
# Runs step3_server() twice under shiny::testServer(), on the sample CBT-I
# dataset. Session A answers Step 3 (a manual Fig 7-2 node with its rationale,
# a large-effect judgment, an Indirectness branch, an "other considerations"
# downgrade) and its inputs are saved to a session file. Session B is built
# ONLY from that file: the data are decoded from it, the analysis is re-run
# from its Step 2 settings, and its Step 3 answers are set in the order the
# restore applies them. grade_obj() - read through state$grade, which
# step3_server() writes from it - must come out the same.
#
# Reads the sample dataset and the vendored package (pma_vendored_pkg()).
# Writes nothing. THE ADMISSION RULE: a session test that needs a running
# step3_server() belongs here; pure file tests belong in test-session-io.R.

library(testthat)
suppressWarnings(library(shiny))

.rt_sample <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "extdata",
                       "cbti_depression.csv"),
             file.path(dirname(PMA_APP_ROOT), "inst", "extdata",
                       "cbti_depression.csv"))
  hit <- Filter(file.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

# Step 2's analysis, from Step 2's saved settings - the part of step2_ma.R's
# ma() reactive the sample dataset exercises (canonical column names, binary).
.rt_fit <- function(pkg, data, step2) {
  suppressWarnings(pkg$run_ma(
    data, outcome_type = step2$outcome_type, sm = step2$sm_bin,
    method = step2$method, method.tau = step2$method_tau,
    random = identical(step2$model, "random"),
    common = identical(step2$model, "common"), incr = step2$incr,
    experimental_label = step2$experimental_label,
    control_label = step2$control_label))
}

.rt_rob_table <- function(data) {
  studs <- unique(as.character(data$studlab))
  data.frame(studlab = studs,
             rob = rep(c("low", "high", "some"), length.out = length(studs)),
             indirectness = NA_character_, stringsAsFactors = FALSE)
}

.rt_app <- function(fit, data, handle) {
  server <- function(input, output, session) {
    handle$state <- shiny::reactiveValues(
      ma = fit, data = data, rob_table = .rt_rob_table(data),
      small_values = "undesirable", outcome_type = "binary",
      outcome_name = "Depression response", outcome_gen = 1L, step = 3L,
      rare = NULL, rare_mode_active = FALSE, rare_primary_method = NULL,
      rare_diagnostics = NULL, display = list(per = 1000))
    step3_server(input, output, session, handle$state)
  }
  shiny::shinyApp(ui = shiny::fluidPage(), server = server)
}

# One at a time and in restore order, as www/session.js's rounds settle.
.rt_set_in_order <- function(session, values, order) {
  for (id in intersect(order, names(values))) {
    do.call(session$setInputs, stats::setNames(list(values[[id]]), id))
  }
}

STEP2_SETTINGS <- list(
  outcome_name = "Depression response", small_values = "undesirable",
  outcome_type = "binary", col_studlab = "studlab", col_treat = "treat",
  experimental_label = "CBT-I", control_label = "Control", col_n = "n",
  col_event = "event", sm_bin = "OR", model = "random", method = "Inverse",
  method_tau = "REML", random_ci = "auto", incr = 0.5)

STEP3_ANSWERS <- list(
  per = "1000", threshold_mode = "absolute",
  clinical_question = "important_superiority", threshold_abs = 40,
  rob_dominated_answer = "yes",
  rob_flowchart_rationale = "Most weight is from unblinded trials.",
  large_effect = "plausible",
  large_effect_rationale = "A credible mechanism and a large sample.",
  indir_population = "similar", other_downgrade = "-1",
  other_text = "Short follow-up.")

test_that("save -> load reproduces grade_obj() on the sample dataset", {
  pkg <- pma_vendored_pkg()
  skip_if(is.null(pkg), "no staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if(is.na(.rt_sample), "no sample dataset in this checkout")
  skip_if_not_installed("meta")
  # step3_server() calls grade_meta() and friends by bare name, as app.R's
  # session does; put the vendored package on the search path for the test.
  attach(pkg, name = "pma_vendored_for_roundtrip", warn.conflicts = FALSE)
  on.exit(detach("pma_vendored_for_roundtrip"), add = TRUE)

  data <- pkg$ingest_data(utils::read.csv(.rt_sample), format = "long")
  order <- pma_session_step3_input_ids()
  order <- c(setdiff(names(STEP3_ANSWERS), order), order)

  # ---- Session A: rate, then save -----------------------------------------
  handle_a <- new.env(parent = emptyenv())
  text <- NULL
  g1 <- NULL
  shiny::testServer(.rt_app(.rt_fit(pkg, data, STEP2_SETTINGS), data,
                            handle_a), {
    do.call(session$setInputs, STEP2_SETTINGS)
    .rt_set_in_order(session, STEP3_ANSWERS, order)
    g1 <<- handle_a$state$grade
    st <- handle_a$state
    text <<- pma_session_to_json(pma_session_build(
      inputs = shiny::isolate(shiny::reactiveValuesToList(input)),
      state_values = shiny::isolate(list(outcome_name = st$outcome_name,
                                         small_values = st$small_values,
                                         outcome_type = st$outcome_type,
                                         outcome_gen = st$outcome_gen)),
      data = shiny::isolate(st$data),
      rob_table = shiny::isolate(st$rob_table)))
  })
  expect_s3_class(g1, "pmatools")
  # The answers really moved the rating, or the comparison below proves little.
  expect_identical(g1$rob_flowchart$manual_dominated, TRUE)
  expect_identical(g1$other_downgrade, -1L)

  # ---- Session B: only what the file holds --------------------------------
  parsed <- pma_session_parse(text)
  expect_true(parsed$ok)
  s <- parsed$session
  expect_identical(s$inputs$step2[names(STEP2_SETTINGS)], STEP2_SETTINGS)
  handle_b <- new.env(parent = emptyenv())
  g2 <- NULL
  fit_b <- .rt_fit(pkg, s$data, s$inputs$step2)
  app_b <- .rt_app(fit_b, s$data, handle_b)
  shiny::testServer(app_b, {
    shiny::isolate(handle_b$state$rob_table <- s$rob_table)
    do.call(session$setInputs, s$inputs$step2)
    .rt_set_in_order(session, s$inputs$step3, order)
    g2 <<- handle_b$state$grade
  })

  expect_s3_class(g2, "pmatools")
  expect_identical(g2$certainty, g1$certainty)
  expect_identical(g2$certainty_score, g1$certainty_score)
  expect_identical(g2$domain_assessments$judgment,
                   g1$domain_assessments$judgment)
  expect_identical(g2$domain_assessments$notes, g1$domain_assessments$notes)
  expect_identical(g2$other_text, g1$other_text)
  expect_equal(g2$meta$TE.random, g1$meta$TE.random)
  expect_identical(g2$rob_analysis_set, g1$rob_analysis_set)
  expect_equal(attr(g2, PMA_GRADE_ARGS_ATTR), attr(g1, PMA_GRADE_ARGS_ATTR))
})
