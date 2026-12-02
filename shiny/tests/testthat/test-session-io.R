# test-session-io.R - the saved-session file: the data-only codec
# (R/session_codec.R), building, writing, reading and checking a session
# (R/session_io.R), and rebuilding banked outcomes from it
# (R/session_rebuild.R).
#
# Reads the sample dataset from inst/extdata and, for the rebuild tests, the
# vendored package (pma_vendored_pkg(), helper-app.R). Writes nothing. THE
# ADMISSION RULE: pure functions of the file only; a test that needs a Shiny
# session belongs in test-session-roundtrip.R.

library(testthat)

.sample_csv <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "extdata",
                       "cbti_depression.csv"),
             file.path(dirname(PMA_APP_ROOT), "inst", "extdata",
                       "cbti_depression.csv"))
  hit <- Filter(file.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

.roundtrip <- function(x) {
  json <- jsonlite::toJSON(pma_session_pack(x), auto_unbox = TRUE,
                           null = "null", digits = NA)
  pma_session_unpack(jsonlite::fromJSON(json, simplifyVector = FALSE))
}

test_that("the codec round-trips every value the app saves, types intact", {
  values <- list(
    "a", c("x", NA, "NA"), 1.5, c(1, NA, Inf, -Inf), 3L, c(TRUE, NA, FALSE),
    character(0), c(a = 1, b = 2), NULL,
    factor(c("low", "high", NA), levels = c("low", "high")),
    list(a = 1, b = list(c = "d", e = NULL)),
    data.frame(s = c("A", NA), n = c(1L, 2L), x = c(0.1, NA),
               l = c(TRUE, FALSE), stringsAsFactors = FALSE))
  for (v in values) expect_identical(.roundtrip(v), v)
})

test_that("the codec refuses code, and an uploaded file cannot smuggle it in", {
  expect_error(pma_session_pack(function() 1), "cannot be saved")
  expect_error(pma_session_pack(new.env()), "cannot be saved")
  expect_error(pma_session_pack(quote(system("x"))), "cannot be saved")
  expect_error(pma_session_unpack(list(t = "closure", v = "x")), "unknown")
  expect_error(pma_session_unpack(list(t = "vec", type = "raw", v = list())),
               "unsupported")
  deep <- list(t = "null")
  for (i in 1:20) deep <- list(t = "list", v = list(deep))
  expect_error(pma_session_unpack(deep), "nested")
})

test_that("every Step 2 id the session saves is a Step 2 widget", {
  src <- paste(readLines(file.path(PMA_APP_ROOT, "R", "step2_ma.R"),
                         warn = FALSE), collapse = "\n")
  for (id in PMA_SESSION_STEP2_INPUT_IDS) {
    expect_true(grepl(sprintf('"%s"', id), src, fixed = TRUE), info = id)
  }
  # And the Step 3 list is the restore registry plus the review-wide four,
  # with the wizard's questions last and in the order it asks them.
  ids <- pma_session_step3_input_ids()
  expect_setequal(ids, union(PMA_SESSION_STEP3_REVIEW_IDS,
                             pma_restorable_input_ids()))
  expect_identical(utils::tail(ids, 5L), PMA_SESSION_PUBIAS_WIZARD_ORDER)
  expect_false(any(PMA_OUTCOME_CONFIRM_IDS %in% ids))
})

.session_text <- function(data, inputs = list(), ...) {
  pma_session_to_json(pma_session_build(
    inputs = inputs,
    state_values = list(outcome_name = "Response", small_values = "undesirable",
                        outcome_gen = 2L, outcome_uid = "outcome-2",
                        not_a_field = "dropped"),
    data = data, ...))
}

test_that("build -> JSON -> parse gives back the data, inputs and state", {
  skip_if(is.na(.sample_csv), "no sample dataset in this checkout")
  pkg <- pma_vendored_pkg()
  skip_if(is.null(pkg), "no staged bundle: run Rscript shiny/stage_bundle.R")
  data <- pkg$ingest_data(utils::read.csv(.sample_csv), format = "long")
  inputs <- list(outcome_name = "Response", col_studlab = "studlab",
                 subgroup_order = c("b", "a"), incr = 0.5,
                 rob_dominated_answer = "yes",
                 rob_flowchart_rationale = "Line one\nline \"two\"",
                 threshold_abs = 40, prediction = TRUE,
                 rob_confirm_na = TRUE, unrelated_widget = "x",
                 empty = character(0), missing_value = NA)
  parsed <- pma_session_parse(.session_text(data, inputs))
  expect_true(parsed$ok)
  s <- parsed$session
  expect_identical(s$data, data)
  expect_identical(names(s$data), names(data))
  expect_identical(s$inputs$step2[c("outcome_name", "col_studlab",
                                    "subgroup_order", "incr")],
                   inputs[c("outcome_name", "col_studlab", "subgroup_order",
                            "incr")])
  expect_identical(s$inputs$step3$rob_flowchart_rationale,
                   inputs$rob_flowchart_rationale)
  expect_identical(s$inputs$step3$threshold_abs, 40)
  expect_identical(s$inputs$step3$prediction, TRUE)
  # Confirmations and widgets the app does not register are never saved.
  expect_false("rob_confirm_na" %in% names(s$inputs$step3))
  expect_false("unrelated_widget" %in% c(names(s$inputs$step2),
                                         names(s$inputs$step3)))
  expect_identical(s$state$outcome_uid, "outcome-2")
  expect_false("not_a_field" %in% names(s$state))
})

test_that("a file that is not a session, or is too new, is refused", {
  expect_false(pma_session_parse("not json")$ok)
  expect_match(pma_session_parse('{"schema":"other"}')$errors, "wrong schema")
  newer <- sprintf('{"schema":"%s","schema_version":%d}', PMA_SESSION_SCHEMA,
                   PMA_SESSION_SCHEMA_VERSION + 1L)
  expect_match(pma_session_parse(newer)$errors, "newer version")
  no_data <- sprintf('{"schema":"%s","schema_version":1,"data":{"t":"null"}}',
                     PMA_SESSION_SCHEMA)
  expect_match(pma_session_parse(no_data)$errors, "no data")
})

test_that("unknown saved inputs and a version change are reported, not fatal", {
  df <- data.frame(studlab = "A", stringsAsFactors = FALSE)
  raw <- jsonlite::fromJSON(.session_text(df), simplifyVector = FALSE)
  raw$inputs$step3 <- pma_session_pack(list(retired_widget = "x",
                                            large_effect = "auto"))
  raw$versions$pmatools <- "0.0.1"
  parsed <- pma_session_parse(pma_session_to_json(raw),
                              current_version = "9.9.9")
  expect_true(parsed$ok)
  step3 <- parsed$session$inputs$step3
  attr(step3, "ignored") <- NULL
  expect_identical(step3, list(large_effect = "auto"))
  expect_true(any(grepl("retired_widget", parsed$warnings)))
  expect_true(any(grepl("0.0.1", parsed$warnings)))
})

# ----- The outcome bank ----------------------------------------------------

test_that("a banked outcome survives save and load with its judgments", {
  pkg <- pma_vendored_pkg()
  skip_if(is.null(pkg), "no staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if(is.na(.sample_csv), "no sample dataset in this checkout")
  data <- pkg$ingest_data(utils::read.csv(.sample_csv), format = "long")
  ma <- suppressWarnings(pkg$run_ma(data, outcome_type = "binary", sm = "OR",
                                    experimental_label = "CBT-I",
                                    control_label = "Control"))
  args <- list(threshold = 0.05, threshold_scale = "ard",
               small_values = "undesirable",
               rob = rep(c("low", "high"), length.out = ma$k),
               rob_dominated = TRUE,
               rob_flowchart_rationale = "Reviewer judgment.")
  g <- do.call(pkg$grade_meta, c(list(meta_obj = ma), args))
  # What the app does after grade_meta(): an "other considerations" downgrade
  # that no grade_meta() argument carries - the overlay must keep it.
  g$other_downgrade <- -1L
  g$certainty_score <- max(1L, g$certainty_score - 1L)
  g$certainty <- c("Very Low", "Low", "Moderate", "High")[g$certainty_score]
  attr(g, PMA_GRADE_ARGS_ATTR) <- pma_grade_arg_specs(args)
  g <- pma_bank_export_material(g, display = list(), data = data,
                                experimental_label = "CBT-I",
                                control_label = "Control")
  attr(g, PMA_OUTCOME_UID_ATTR) <- "outcome-1"
  nr <- not_reported_outcome("Adverse events", reason = "Not measured")
  attr(nr, PMA_OUTCOME_UID_ATTR) <- "outcome-2"
  outcomes <- list(Response = g, `Adverse events` = nr)

  parsed <- pma_session_parse(.session_text(data, outcomes = outcomes))
  expect_true(parsed$ok)
  rebuilt <- pma_session_rebuild_outcomes(parsed$session$outcomes,
                                          run_ma_fn = pkg$run_ma,
                                          grade_meta_fn = pkg$grade_meta)
  expect_true(all(vapply(rebuilt$results, `[[`, TRUE, "ok")))
  expect_named(rebuilt$outcomes, c("Response", "Adverse events"))

  back <- rebuilt$outcomes$Response
  # The re-run agreed with every banked judgment, so there is nothing to flag.
  expect_null(rebuilt$results[[1]]$note)
  expect_identical(back$certainty, g$certainty)
  expect_identical(back$other_downgrade, -1L)
  expect_equal(back$domain_assessments$judgment, g$domain_assessments$judgment)
  expect_equal(back$meta$TE.random, g$meta$TE.random)
  expect_identical(back$rob_flowchart$manual_dominated, TRUE)
  expect_identical(pma_outcome_uid(back), "outcome-1")
  expect_equal(attr(back, PMA_GRADE_ARGS_ATTR), attr(g, PMA_GRADE_ARGS_ATTR))
  expect_identical(pma_outcome_grade_args(back)$rob_dominated,
                   pma_outcome_grade_args(g)$rob_dominated)

  nr_back <- rebuilt$outcomes$`Adverse events`
  expect_true(.is_not_reported(nr_back))
  expect_identical(nr_back$reason, "Not measured")
})

test_that("a rare-event or broken row is reported and skipped, not guessed", {
  rows <- list(
    list(kind = "rated", name = "Rare", rare = TRUE),
    list(kind = "rated", name = "Broken", rare = FALSE,
         ma = pma_session_pack(list(outcome_type = "binary")),
         source = pma_session_pack(list(data = NULL))),
    list(kind = "rated", name = ""))
  out <- pma_session_rebuild_outcomes(rows)
  expect_length(out$outcomes, 0L)
  notes <- vapply(out$results, function(r) r$note %||% "", "")
  expect_match(notes[[1]], "rare-event")
  expect_match(notes[[2]], "data were not saved")
  expect_match(notes[[3]], "no name")
})
