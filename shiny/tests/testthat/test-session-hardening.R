# test-session-hardening.R - what Load session does with a file it should not
# trust, and with the outcomes the app really banks (R/session_io.R,
# R/session_rebuild.R, R/session_codec.R, R/session_server.R,
# shiny/SPEC.md 3.5.7).
#
# Covers: a banked outcome with a follow-up and a unit (the sample dataset's
# default) round-trips; overlay fields outside the whitelist, script in the
# certainty label and malformed domain tables are rejected; the certainty
# badge escapes its label; malformed saved state is skipped and reported;
# the outcome and row caps; the outcome-type filter on saved inputs; and the
# provenance guard's decision table, which must be the pre-session behaviour
# whenever no restore is running.
#
# Reads the sample dataset and the vendored package (pma_vendored_pkg()).
# Writes nothing. THE ADMISSION RULE: a test of the file being HOSTILE or
# unusual belongs here; the ordinary save -> load path belongs in
# test-session-io.R, and one that needs step3_server() in
# test-session-roundtrip.R.

library(testthat)

.hard_sample <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "extdata",
                       "cbti_depression.csv"),
             file.path(dirname(PMA_APP_ROOT), "inst", "extdata",
                       "cbti_depression.csv"))
  hit <- Filter(file.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

HARD_STATE <- list(outcome_name = "Response", small_values = "undesirable",
                   outcome_gen = 2L, outcome_uid = "outcome-2")

# A banked binary outcome stamped the way the app stamps one after
# grade_meta(): follow-up and unit as fields of the rated object.
.hard_bank <- function(pkg, data, follow_up = "Post-treatment",
                       unit = "participants") {
  ma <- suppressWarnings(pkg$run_ma(data, outcome_type = "binary", sm = "OR",
                                    experimental_label = "CBT-I",
                                    control_label = "Control"))
  args <- list(threshold = 0.05, threshold_scale = "ard",
               small_values = "undesirable")
  g <- do.call(pkg$grade_meta, c(list(meta_obj = ma), args))
  g$follow_up <- follow_up
  g$unit <- unit
  attr(g, PMA_GRADE_ARGS_ATTR) <- pma_grade_arg_specs(args)
  g <- pma_bank_export_material(g, display = list(), data = data,
                                experimental_label = "CBT-I",
                                control_label = "Control")
  attr(g, PMA_OUTCOME_UID_ATTR) <- "outcome-1"
  g
}

.hard_raw <- function(data, outcomes = NULL) {
  jsonlite::fromJSON(pma_session_to_json(pma_session_build(
    inputs = list(), state_values = HARD_STATE, data = data,
    outcomes = outcomes)), simplifyVector = FALSE)
}

.hard_rebuild <- function(pkg, raw) {
  parsed <- pma_session_parse(pma_session_to_json(raw))
  expect_true(parsed$ok)
  pma_session_rebuild_outcomes(parsed$session$outcomes,
                               run_ma_fn = pkg$run_ma,
                               grade_meta_fn = pkg$grade_meta)
}

.hard_setup <- function() {
  pkg <- pma_vendored_pkg()
  skip_if(is.null(pkg), "no staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if(is.na(.hard_sample), "no sample dataset in this checkout")
  data <- pkg$ingest_data(utils::read.csv(.hard_sample), format = "long")
  list(pkg = pkg, data = data, g = .hard_bank(pkg, data))
}

test_that("an outcome with a follow-up and a unit is restored, both kept", {
  fx <- .hard_setup()
  rebuilt <- .hard_rebuild(fx$pkg, .hard_raw(fx$data, list(Response = fx$g)))
  expect_true(rebuilt$results[[1]]$ok, info = rebuilt$results[[1]]$note)
  back <- rebuilt$outcomes$Response
  expect_identical(back$follow_up, "Post-treatment")
  expect_identical(back$unit, "participants")
  expect_identical(back$certainty, fx$g$certainty)
  expect_identical(pma_outcome_uid(back), "outcome-1")
})

test_that("overlay fields outside the whitelist and invalid values are refused", {
  fx <- .hard_setup()
  raw <- .hard_raw(fx$data, list(Response = fx$g))
  bad_domains <- data.frame(domain = "made_up", judgment = "evil",
                            stringsAsFactors = FALSE)
  raw$outcomes[[1]]$overlay <- pma_session_pack(list(
    certainty = "Low<img src=x onerror=alert(1)>",
    certainty_score = "4", meta = "clobbered", other_downgrade = 7,
    domain_assessments = bad_domains))
  raw$outcomes[[1]]$name <- list("Response", "second")
  raw$outcomes[[1]]$uid <- 99
  rebuilt <- .hard_rebuild(fx$pkg, raw)
  # A two-element name is no name; the row is reported, not banked.
  expect_false(rebuilt$results[[1]]$ok)

  raw$outcomes[[1]]$name <- "Response"
  rebuilt <- .hard_rebuild(fx$pkg, raw)
  res <- rebuilt$results[[1]]
  expect_true(res$ok)
  back <- res$outcome
  expect_identical(back$certainty, fx$g$certainty)
  expect_identical(back$certainty_score, fx$g$certainty_score)
  expect_s3_class(back$meta, "meta")
  expect_identical(back$domain_assessments$domain,
                   fx$g$domain_assessments$domain)
  expect_identical(pma_outcome_uid(back), "99")
  for (f in c("certainty", "certainty_score", "other_downgrade",
              "domain_assessments")) {
    expect_match(res$note, sprintf("saved %s was not valid", f), fixed = TRUE)
  }
  expect_no_match(res$note, "meta")
  # And the restored bank can still be saved.
  expect_true(nzchar(pma_session_to_json(pma_session_build(
    inputs = list(), state_values = HARD_STATE, data = fx$data,
    outcomes = rebuilt$outcomes))))
})

test_that("a valid overlay judgment is laid back with the re-run's types", {
  fx <- .hard_setup()
  raw <- .hard_raw(fx$data, list(Response = fx$g))
  saved <- fx$g$domain_assessments
  saved$judgment[1] <- "very_serious"
  saved$downgrade <- as.numeric(saved$downgrade)
  saved$downgrade[1] <- -2
  raw$outcomes[[1]]$overlay <- pma_session_pack(list(
    certainty = "Very Low", certainty_score = 1, domain_assessments = saved))
  res <- .hard_rebuild(fx$pkg, raw)$results[[1]]
  expect_true(res$ok)
  expect_identical(res$outcome$certainty, "Very Low")
  expect_identical(res$outcome$certainty_score, 1L)
  expect_identical(res$outcome$domain_assessments$judgment[1], "very_serious")
  expect_identical(storage.mode(res$outcome$domain_assessments$downgrade),
                   storage.mode(fx$g$domain_assessments$downgrade))
  expect_match(res$note, "differently")
})

test_that("the certainty badge escapes its label", {
  html <- as.character(pma_certainty_badge("Low<img src=x onerror=alert(1)>"))
  expect_no_match(html, "<img", fixed = TRUE)
  expect_match(html, "&lt;img", fixed = TRUE)
  expect_match(as.character(pma_certainty_badge("Low")), "&#8853;",
               fixed = TRUE)
})

test_that("malformed saved state is skipped and reported", {
  df <- data.frame(studlab = "A", stringsAsFactors = FALSE)
  raw <- .hard_raw(df)
  raw$state <- pma_session_pack(list(
    outcome_name = c("a", "b"), outcome_gen = "x", step = 2.5,
    small_values = list("undesirable"), outcome_uid = "outcome-3",
    sof_primary = c("A", "B")))
  parsed <- pma_session_parse(pma_session_to_json(raw))
  expect_true(parsed$ok)
  st <- parsed$session$state
  expect_identical(st$outcome_uid, "outcome-3")
  expect_identical(st$sof_primary, c("A", "B"))
  expect_false(any(c("outcome_name", "outcome_gen", "step", "small_values")
                   %in% names(st)))
  w <- paste(parsed$warnings, collapse = " ")
  for (f in c("outcome_name", "outcome_gen", "step", "small_values")) {
    expect_match(w, f, fixed = TRUE)
  }
  raw$state <- pma_session_pack(list(outcome_gen = 7))
  st <- pma_session_parse(pma_session_to_json(raw))$session$state
  expect_identical(st$outcome_gen, 7L)
})

test_that("too many outcomes, or too many rows in one, are refused", {
  df <- data.frame(studlab = "A", stringsAsFactors = FALSE)
  raw <- .hard_raw(df)
  raw$outcomes <- rep(list(list(kind = "rated", name = "x")),
                      PMA_SESSION_MAX_OUTCOMES + 1L)
  parsed <- pma_session_parse(pma_session_to_json(raw))
  expect_false(parsed$ok)
  expect_match(parsed$errors, "more than")

  big <- data.frame(studlab = rep("A", PMA_SESSION_MAX_ROWS + 1L))
  row <- list(kind = "rated", name = "Big", rare = FALSE,
              ma = pma_session_pack(list(outcome_type = "binary", sm = "OR")),
              source = pma_session_pack(list(data = big)))
  res <- pma_session_rebuild_outcome(row)
  expect_false(res$ok)
  expect_match(res$note, "more rows")
})

test_that("inputs of the other outcome type are not saved", {
  ids <- c("col_event", "sm_bin", "col_mean", "sm_cont", "model")
  expect_identical(pma_session_relevant_ids(ids, "binary"),
                   c("col_event", "sm_bin", "model"))
  expect_identical(pma_session_relevant_ids(ids, "continuous"),
                   c("col_mean", "sm_cont", "model"))
  expect_identical(pma_session_relevant_ids(ids, NULL), ids)
  df <- data.frame(studlab = "A", stringsAsFactors = FALSE)
  s <- pma_session_build(
    inputs = list(outcome_type = "continuous", sm_bin = "OR", sm_cont = "MD",
                  model = "random"),
    state_values = HARD_STATE, data = df)
  step2 <- pma_session_unpack(s$inputs$step2)
  expect_false("sm_bin" %in% names(step2))
  expect_identical(step2$sm_cont, "MD")
})

test_that("the provenance guard is unchanged unless a restore is running", {
  # Outside a restore: exactly the pre-session behaviour of app.R's guard.
  expect_identical(pma_outcome_guard_action(NULL, NA_character_), "ignore")
  expect_identical(pma_outcome_guard_action("A", "A"), "ignore")
  expect_identical(pma_outcome_guard_action(NULL, "A"), "record")
  expect_identical(pma_outcome_guard_action("A", "B"), "void")
  expect_identical(pma_outcome_guard_action("A", "B", restoring = FALSE),
                   "void")
  # During a restore an intermediate analysis is recorded, never voided.
  expect_identical(pma_outcome_guard_action("A", "B", restoring = TRUE),
                   "record")
  expect_identical(pma_outcome_guard_action("A", "A", restoring = TRUE),
                   "ignore")

  # app.R routes its guard through this function and holds the flag.
  app <- paste(readLines(file.path(PMA_APP_ROOT, "app.R"), warn = FALSE),
               collapse = "\n")
  expect_match(app, "pma_outcome_guard_action(state$outcome_sig, sig,",
               fixed = TRUE)
  expect_match(app, "restoring      = FALSE", fixed = TRUE)
})

test_that("the summary dialog escapes names read from the file", {
  r <- list(parsed = list(session = list(data = data.frame(a = 1),
                                         inputs = list(step2 = list(),
                                                       step3 = list())),
                          warnings = "<b>w</b>"),
            bank = list(list(ok = FALSE, name = "<script>x</script>",
                             note = "broken")))
  html <- as.character(pma_session_summary_modal(r, ma_ran = TRUE))
  expect_no_match(html, "<script>x", fixed = TRUE)
  expect_match(html, "&lt;script&gt;x", fixed = TRUE)
  expect_no_match(html, "<b>w</b>", fixed = TRUE)
})
