library(testthat)

skip_if_not_installed("meta")
skip_if_not_installed("zip")

make_meta_for_bundle <- function() {
  meta::metabin(
    event.e = c(10, 15, 20),
    n.e     = c(50, 60, 70),
    event.c = c(15, 20, 25),
    n.c     = c(50, 60, 70),
    studlab = c("Study A", "Study B", "Study C"),
    sm      = "OR",
    method  = "Inverse"
  )
}

test_that("export_bundle creates ZIP with expected files (data + script + results)", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  zip_path <- export_bundle(ma, g,
                            output_dir = out_dir,
                            bundle_name = "test_bundle",
                            include = c("data", "script", "results"))

  expect_true(file.exists(zip_path))
  files <- zip::zip_list(zip_path)$filename
  expect_true("data_long.csv" %in% files)
  expect_true("analysis.R" %in% files)
  expect_true("results.txt" %in% files)
})

test_that("export_bundle generated analysis.R parses as valid R", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  zip_path <- export_bundle(ma, g,
                            output_dir = out_dir,
                            bundle_name = "test_bundle",
                            include = c("script"))

  # Extract analysis.R and parse
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  script_path <- file.path(unz_dir, "analysis.R")
  expect_true(file.exists(script_path))
  parsed <- tryCatch(parse(file = script_path), error = function(e) NULL)
  expect_false(is.null(parsed))
})

test_that("analysis.R renders all GRADE arguments and run_ma arm labels", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  zip_path <- export_bundle(
    ma, g,
    output_dir  = out_dir,
    bundle_name = "args_bundle",
    include     = c("script"),
    ma_args     = list(
      experimental_label = list(origin = "scalar", value = "drug"),
      control_label      = list(origin = "scalar", value = "placebo")
    ),
    grade_args  = list(
      baseline_risk                    = list(origin = "scalar", value = 0.25),
      inconsistency_ci_diff            = list(origin = "scalar", value = "yes"),
      inconsistency_threshold_side     = list(origin = "scalar",
                                              value = "majority_one_side"),
      inconsistency_subgroup_explained = list(origin = "scalar", value = "no"),
      ois_events                       = list(origin = "scalar", value = 300),
      ois_alpha                        = list(origin = "scalar", value = 0.05),
      ois_beta                         = list(origin = "scalar", value = 0.10),
      pubias_registry_complete         = list(origin = "scalar", value = "yes")
    )
  )

  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  txt <- paste(readLines(file.path(unz_dir, "analysis.R"), warn = FALSE),
               collapse = "\n")

  expect_match(txt, "baseline_risk           = 0.25",           fixed = TRUE)
  expect_match(txt, "inconsistency_ci_diff            = 'yes'", fixed = TRUE)
  expect_match(txt, "inconsistency_threshold_side     = 'majority_one_side'",
               fixed = TRUE)
  expect_match(txt, "inconsistency_subgroup_explained = 'no'",  fixed = TRUE)
  expect_match(txt, "ois_events              = 300",            fixed = TRUE)
  expect_match(txt, "ois_alpha               = 0.05",           fixed = TRUE)
  expect_match(txt, "ois_beta                = 0.1",            fixed = TRUE)
  expect_match(txt, "pubias_registry_complete = 'yes'",         fixed = TRUE)
  expect_match(txt, "experimental_label = 'drug'",              fixed = TRUE)
  expect_match(txt, "control_label      = 'placebo'",           fixed = TRUE)

  # And the rendered script must still parse as valid R
  parsed <- tryCatch(parse(text = txt), error = function(e) NULL)
  expect_false(is.null(parsed))
})

test_that("analysis.R falls back to sensible GRADE defaults when specs absent", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  zip_path <- export_bundle(ma, g,
                            output_dir = out_dir,
                            bundle_name = "defaults_bundle",
                            include = c("script"))

  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  txt <- paste(readLines(file.path(unz_dir, "analysis.R"), warn = FALSE),
               collapse = "\n")

  expect_match(txt, "ois_events              = NULL",           fixed = TRUE)
  expect_match(txt, "ois_alpha               = 0.05",           fixed = TRUE)
  expect_match(txt, "ois_beta                = 0.2",            fixed = TRUE)
  # Core GRADE 2 entry gate: the target/threshold choice must round-trip.
  expect_match(txt, 'threshold_type          = "null"',         fixed = TRUE)
  expect_match(txt, "require_threshold       = TRUE",           fixed = TRUE)
  expect_match(txt, "rating_target           = NULL",           fixed = TRUE)
  expect_match(txt, "rating_target_rationale = NULL",           fixed = TRUE)
  # v0.5.1: both new arguments round-trip at their behaviour-preserving
  # defaults, so a replay of an ordinary rating is unchanged.
  expect_match(txt, 'threshold_sides         = "both"',         fixed = TRUE)
  expect_match(txt, "plain_language_frame    = NULL",           fixed = TRUE)
  expect_match(txt, "pubias_registry_complete = NULL",          fixed = TRUE)
  expect_match(txt, "inconsistency_ci_diff            = NULL",  fixed = TRUE)
  # baseline_risk auto-resolved to the pooled control rate (60/180)
  expect_match(txt, "baseline_risk           = 0.333",          fixed = TRUE)
  # No arm labels supplied -> the run_ma call carries none
  expect_no_match(txt, "experimental_label")

  parsed <- tryCatch(parse(text = txt), error = function(e) NULL)
  expect_false(is.null(parsed))
})

test_that("analysis.R reproduces a manual rating-target override", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(
    ma,
    small_values = "desirable", study_design = "RCT", outcome_name = "Test",
    threshold_type = "null",
    rating_target = "non_null_effect",
    rating_target_rationale = "Panel rated certainty in any true effect"
  ))
  out_dir <- tempfile(); dir.create(out_dir)
  zip_path <- export_bundle(ma, g, output_dir = out_dir,
                            bundle_name = "target_bundle",
                            include = c("script"))
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  txt <- paste(readLines(file.path(unz_dir, "analysis.R"), warn = FALSE),
               collapse = "\n")

  expect_match(txt, "rating_target           = 'non_null_effect'", fixed = TRUE)
  # The rationale is mandatory for the override, so the script must carry it
  # or it would abort on re-run.
  expect_match(txt, "Panel rated certainty in any true effect", fixed = TRUE)
  expect_false(is.null(tryCatch(parse(text = txt), error = function(e) NULL)))
})

test_that("analysis.R reproduces a one-sided margin rating (v0.5.1)", {
  # A one-sided rating replayed two-sidedly is a different rating of the same
  # data, so both new arguments fall back to the RATED OBJECT rather than to
  # the package default -- the bug small_values had.
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(
    ma,
    small_values = "desirable", study_design = "RCT", outcome_name = "Test",
    threshold_type = "mid", threshold = 1.05, threshold_scale = "ratio",
    rating_target = "little_to_no_difference",
    rating_target_rationale = "The review asks about a protocol margin",
    threshold_sides = "worse_only",
    plain_language_frame = "non_inferiority"
  ))
  out_dir <- tempfile(); dir.create(out_dir)
  # No grade_args at all: the fallbacks are what is under test.
  zip_path <- export_bundle(ma, g, output_dir = out_dir,
                            bundle_name = "sides_bundle",
                            include = c("script"))
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  txt <- paste(readLines(file.path(unz_dir, "analysis.R"), warn = FALSE),
               collapse = "\n")

  expect_match(txt, 'threshold_sides         = "worse_only"', fixed = TRUE)
  expect_match(txt, "plain_language_frame    = 'non_inferiority'", fixed = TRUE)
  expect_false(is.null(tryCatch(parse(text = txt), error = function(e) NULL)))
})

test_that("both new argument names are legal grade_args and reach the script", {
  # export_bundle() rejects a grade_args name it does not know, so this is
  # what a host application routing the arguments through grade_args needs.
  expect_true(all(c("threshold_sides", "plain_language_frame") %in%
                    pmatools:::.grade_arg_names()))

  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(
    ma, small_values = "desirable", study_design = "RCT", outcome_name = "Test",
    threshold_type = "mid", threshold = 1.05, threshold_scale = "ratio",
    rating_target = "little_to_no_difference",
    rating_target_rationale = "The review asks about a protocol margin",
    threshold_sides = "worse_only"))
  out_dir <- tempfile(); dir.create(out_dir)
  zip_path <- export_bundle(
    ma, g, output_dir = out_dir, bundle_name = "sides_args_bundle",
    include = c("script"),
    grade_args = list(
      threshold_sides      = list(origin = "scalar", value = "worse_only"),
      plain_language_frame = list(origin = "scalar", value = "equivalence")
    ))
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  txt <- paste(readLines(file.path(unz_dir, "analysis.R"), warn = FALSE),
               collapse = "\n")
  expect_match(txt, 'threshold_sides         = "worse_only"', fixed = TRUE)
  expect_match(txt, "plain_language_frame    = 'equivalence'", fixed = TRUE)
})

# ---- the control-arm risk survives the round trip ---------------------------
# threshold_baseline, ois_p0 and baseline_risk inherit from one another
# (v0.5.1), so the bundled analysis.R has to pin all three: emitting only the
# resolved baseline_risk would let the re-run inherit the SoF baseline into the
# OIS and the threshold conversion, which is a different number whenever the
# reviewer asked for a pooling method or a named risk group.

# Re-evaluate the grade_meta() call the bundle wrote, against the same analysis.
regrade_from_script <- function(script_path, ma) {
  exprs <- parse(file = script_path)
  is_grade <- vapply(exprs, function(e) {
    is.call(e) && identical(as.character(e[[1]]), "<-") &&
      is.call(e[[3]]) && identical(as.character(e[[3]][[1]]), "grade_meta")
  }, logical(1))
  env <- new.env(parent = environment(grade_meta))
  assign("ma", ma, envir = env)
  suppressWarnings(eval(exprs[is_grade][[1]][[3]], envir = env))
}

test_that("the bundled analysis.R reproduces the rating's control-arm risk", {
  ma <- make_meta_for_bundle()
  # One value, given to one of the three, plus a SoF baseline that is
  # deliberately a different population.
  g <- suppressWarnings(grade_meta(
    ma,
    small_values = "desirable", study_design = "RCT", outcome_name = "Test",
    threshold = 0.05, threshold_scale = "ard", threshold_baseline = 0.25,
    baseline_risk = 0.40
  ))
  out_dir <- tempfile(); dir.create(out_dir)
  zip_path <- export_bundle(ma, g, output_dir = out_dir,
                            bundle_name = "control_risk_bundle",
                            include = c("script"))
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  script_path <- file.path(unz_dir, "analysis.R")

  again <- regrade_from_script(script_path, ma)

  expect_equal(again$control_risk$used$threshold_baseline,
               g$control_risk$used$threshold_baseline)
  expect_equal(again$control_risk$used$ois_p0, g$control_risk$used$ois_p0)
  expect_equal(again$control_risk$used$baseline_risk,
               g$control_risk$used$baseline_risk)
  expect_equal(again$threshold_internal, g$threshold_internal)
  expect_equal(again$certainty, g$certainty)
})

test_that("a pooling method for the table does not re-derive the OIS baseline", {
  skip_if_not_installed("metafor")
  skip_if_not_installed("lme4")

  ma <- make_meta_for_bundle()
  # The one case the widened fallback could have broken: baseline_risk resolves
  # to a GLMM-pooled number, the other two to the crude one. The script emits
  # three literals, so nothing inherits on the re-run.
  g <- suppressWarnings(grade_meta(
    ma,
    small_values = "desirable", study_design = "RCT", outcome_name = "Test",
    threshold = 0.05, threshold_scale = "ard", baseline_risk = "metaprop"
  ))
  out_dir <- tempfile(); dir.create(out_dir)
  zip_path <- export_bundle(ma, g, output_dir = out_dir,
                            bundle_name = "metaprop_bundle",
                            include = c("script"))
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)

  again <- regrade_from_script(file.path(unz_dir, "analysis.R"), ma)

  expect_equal(again$control_risk$used$ois_p0, g$control_risk$used$ois_p0)
  expect_equal(again$control_risk$used$threshold_baseline,
               g$control_risk$used$threshold_baseline)
  expect_equal(again$baseline_risk, g$baseline_risk)
  expect_equal(again$threshold_internal, g$threshold_internal)
  expect_equal(again$certainty, g$certainty)
})

# ---- the outcome direction survives the round trip --------------------------
# The bug that made small_values required: export_bundle() wrote
# `small_values = NULL` whenever the caller had not routed the argument through
# grade_args, so the bundled script re-ran the OIS on the other side of the
# modest RRR and documented a different analysis from the one it came from.

test_that("a bundle exported without grade_args still states the direction", {
  ma <- make_meta_for_bundle()
  # "undesirable" is the side the old NULL fallback got wrong: the events are
  # the desirable thing, so the OIS alternative rate is p0 * (1 + rrr).
  g <- suppressWarnings(grade_meta(
    ma, study_design = "RCT", outcome_name = "Response",
    small_values = "undesirable", threshold_type = "null", ois_p0 = 0.20))
  out_dir <- tempfile(); dir.create(out_dir)
  zip_path <- export_bundle(ma, g, output_dir = out_dir,
                            bundle_name = "direction_bundle",
                            include = c("script"))
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  script_path <- file.path(unz_dir, "analysis.R")

  script <- paste(readLines(script_path), collapse = "\n")
  expect_match(script, "small_values            = 'undesirable'", fixed = TRUE)
  expect_false(grepl("small_values            = NULL", script, fixed = TRUE))

  again <- regrade_from_script(script_path, ma)
  expect_identical(again$small_values, g$small_values)
  expect_equal(again$certainty, g$certainty)
  # The domain the wrong side would have moved: same OIS, same judgment.
  impre <- function(x) {
    x$domain_assessments[x$domain_assessments$domain == "Imprecision", ]
  }
  expect_equal(impre(again)$judgment, impre(g)$judgment)
  # The OIS is powered against p0 * (1 + rrr) in both runs. Before this change
  # the re-run read `small_values = NULL` and used p0 * (1 - rrr) instead, so
  # the two target sample sizes disagreed.
  expect_match(impre(again)$notes, "modest relative risk increase", fixed = TRUE)
  expect_match(impre(again)$notes, "ois_p1 = 0.2400", fixed = TRUE)
  ois_target <- function(x) {
    regmatches(x, regexpr("target N=[0-9]+", x))
  }
  expect_identical(ois_target(impre(again)$notes), ois_target(impre(g)$notes))
})

# ---- .arg_lit() origin validation ------------------------------------------
# Regression: an unrecognised origin used to fall through to the plain-value
# branch, which cannot handle a list, and returned the "NULL" fallback. The
# bundled analysis.R then silently dropped the argument and reproduced a
# different analysis.

test_that(".arg_lit round-trips every recognised origin", {
  expect_equal(.arg_lit(list(origin = "null")), "NULL")
  expect_equal(.arg_lit(list(origin = "column", col = "rob_d")), "data$rob_d")
  expect_equal(.arg_lit(list(origin = "scalar", value = "undesirable")),
               shQuote("undesirable"))
  expect_equal(.arg_lit(list(origin = "scalar", value = TRUE)), "TRUE")
  expect_equal(.arg_lit(list(origin = "scalar", value = 0.25)), "0.25")
  expect_equal(.arg_lit(list(origin = "vector", value = c("no", "very_serious"))),
               "c('no', 'very_serious')")
  # Plain values and absent specs keep their old behaviour
  expect_equal(.arg_lit(NULL, fallback = "0.05"), "0.05")
  expect_equal(.arg_lit("yes"), shQuote("yes"))
})

test_that(".arg_lit aborts on an unknown origin instead of emitting NULL", {
  expect_error(.arg_lit(list(origin = "value", value = "desirable")),
               regexp = "Unknown argument spec origin")
  expect_error(.arg_lit(list(origin = "value", value = "desirable")),
               regexp = "null, column, scalar, vector", fixed = TRUE)
  expect_error(.arg_lit(list(origin = 42L, value = 1)),
               regexp = "Unknown argument spec origin")
})

test_that("export_bundle surfaces a typo'd grade_args origin", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all low",
                                    outcome_name = "Test",
                                    threshold_type = "null"))
  out_dir <- tempfile(); dir.create(out_dir)
  expect_error(
    export_bundle(ma, g, output_dir = out_dir, bundle_name = "bad_origin",
                  include = c("script"),
                  grade_args = list(
                    small_values = list(origin = "value", value = "desirable")
                  )),
    regexp = "Unknown argument spec origin"
  )
})

# ---- generated-script syntax check -----------------------------------------

test_that(".check_script_parses accepts valid R and aborts on broken R", {
  expect_true(.check_script_parses("x <- c(1, 2)\nsummary(x)\n"))
  expect_error(.check_script_parses("grade_meta(\n  rob = c(1, 2\n"),
               regexp = "not syntactically valid R")
  expect_error(.check_script_parses("grade_meta(\n  rob = c(1, 2\n"),
               regexp = "bug in pmatools")
})

test_that(".render_analysis_script refuses to write an unparseable script", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all low",
                                    outcome_name = "Test",
                                    threshold_type = "null"))
  out_path <- tempfile(fileext = ".R")

  # Stand in for a future literalisation bug: the renderer must propagate the
  # syntax-check failure and leave no half-written analysis.R behind.
  local_mocked_bindings(
    .check_script_parses = function(rendered) {
      rlang::abort(paste0(
        "The generated analysis.R is not syntactically valid R and would not ",
        "be reproducible."
      ))
    }
  )
  expect_error(
    .render_analysis_script(ma, g, ma_args = list(), grade_args = list(),
                            per = 1000, prediction = FALSE,
                            convert_smd_to_or = FALSE, baseline_risk = NULL,
                            threshold_label = NULL, out_path = out_path),
    regexp = "not syntactically valid R"
  )
  expect_false(file.exists(out_path))
})

# ---- Summary of Findings layout (style=) ------------------------------------
# Regression: export_bundle() had no `style` argument, so a caller rendering the
# BMJ layout on screen could only export the GRADEpro one, and the bundled
# analysis.R hardcoded a styleless sof_table() call that reproduced GRADEpro
# whatever the bundle held.

grade_for_style <- function(...) {
  suppressWarnings(grade_meta(make_meta_for_bundle(), study_design = "RCT",
                              rob = "no",
                              rob_rationale = "Consensus RoB2: all domains low risk",
                              indirectness = "no",
                              outcome_name = "Test", threshold_type = "null",
                              small_values = "desirable",
                              ...))
}

# Text of every paragraph and table cell of a .docx, in document order.
docx_text <- function(path) {
  s <- officer::docx_summary(officer::read_docx(path))
  paste(s$text[!is.na(s$text)], collapse = "\n")
}

# Unzip a bundle and return the extraction directory.
unbundle <- function(zip_path) {
  d <- tempfile(); dir.create(d)
  zip::unzip(zip_path, exdir = d)
  d
}

bundle_with_style <- function(g, name, ...) {
  ma <- g$meta
  out_dir <- tempfile(); dir.create(out_dir)
  unbundle(export_bundle(ma, g, output_dir = out_dir, bundle_name = name,
                         include = c("script", "grade_table"), ...))
}

test_that("export_bundle writes the SoF layout it was asked for", {
  g <- grade_for_style()

  bmj <- docx_text(file.path(bundle_with_style(g, "style_bmj", style = "bmj"),
                             "sof_table.docx"))
  expect_match(bmj, "Outcome and follow-up", fixed = TRUE)
  expect_match(bmj, "Difference", fixed = TRUE)
  expect_no_match(bmj, "Risk with control", fixed = TRUE)

  gp <- docx_text(file.path(bundle_with_style(g, "style_gp", style = "gradepro"),
                            "sof_table.docx"))
  expect_match(gp, "Risk with control", fixed = TRUE)
  expect_no_match(gp, "Outcome and follow-up", fixed = TRUE)
})

test_that("export_bundle defaults to the BMJ layout, as the set method does", {
  g   <- grade_for_style()
  dir <- bundle_with_style(g, "style_default")
  expect_match(docx_text(file.path(dir, "sof_table.docx")),
               "Outcome and follow-up", fixed = TRUE)
  expect_match(paste(readLines(file.path(dir, "analysis.R"), warn = FALSE),
                     collapse = "\n"),
               'style = "bmj"', fixed = TRUE)
})

test_that("the bundled analysis.R carries the style that produced the bundle", {
  g <- grade_for_style()
  for (st in c("bmj", "gradepro")) {
    txt <- paste(readLines(file.path(
      bundle_with_style(g, paste0("style_script_", st), style = st),
      "analysis.R"), warn = FALSE), collapse = "\n")
    # Both the SoF table and the appendix report must be regenerated in the
    # exported layout, or re-running the script yields a different bundle.
    expect_match(txt, paste0('sof_table(g, style = "', st, '"'), fixed = TRUE)
    expect_match(txt, paste0('style       = "', st, '"'), fixed = TRUE)
    expect_false(is.null(tryCatch(parse(text = txt), error = function(e) NULL)))
  }
})

test_that("follow_up and unit reach the BMJ table and the bundled script", {
  g   <- grade_for_style()
  dir <- bundle_with_style(g, "style_followup", style = "bmj",
                           follow_up = "Follow-up: 12 months",
                           unit      = "days")

  expect_match(docx_text(file.path(dir, "sof_table.docx")),
               "Follow-up: 12 months", fixed = TRUE)
  txt <- paste(readLines(file.path(dir, "analysis.R"), warn = FALSE),
               collapse = "\n")
  expect_match(txt, 'follow_up = "Follow-up: 12 months"', fixed = TRUE)
  expect_match(txt, 'unit = "days"', fixed = TRUE)
  expect_false(is.null(tryCatch(parse(text = txt), error = function(e) NULL)))
})

test_that("follow_up and unit fall back to the rated object", {
  # grade_meta() takes neither, but grade_meta_multi() stores both on the object
  # it rates, so a set member exported on its own keeps its follow-up line.
  g <- grade_for_style()
  g$follow_up <- "Follow-up: longest reported"
  g$unit      <- "points"

  dir <- bundle_with_style(g, "style_followup_obj", style = "bmj")
  expect_match(docx_text(file.path(dir, "sof_table.docx")),
               "Follow-up: longest reported", fixed = TRUE)
  expect_match(paste(readLines(file.path(dir, "analysis.R"), warn = FALSE),
                     collapse = "\n"),
               'follow_up = "Follow-up: longest reported"', fixed = TRUE)
})

test_that("an apostrophe in follow_up still yields a parseable analysis.R", {
  # shQuote()'s single-quoted literal would leave this unparseable and the
  # bundle would abort in .check_script_parses().
  g   <- grade_for_style()
  dir <- bundle_with_style(g, "style_apostrophe", style = "bmj",
                           follow_up = "Follow-up: patient's last visit")
  txt <- paste(readLines(file.path(dir, "analysis.R"), warn = FALSE),
               collapse = "\n")
  expect_false(is.null(tryCatch(parse(text = txt), error = function(e) NULL)))
  expect_match(txt, "patient's last visit", fixed = TRUE)
})

# ---- caller footnotes (sof_notes=) ------------------------------------------
# Without these the bundler could not carry an annotation it cannot derive
# itself (a host application's rare-event alert, a scope caveat), which is what
# forced such callers to write sof_table.docx outside export_bundle().

test_that("sof_add_notes appends footer lines and drops unusable ones", {
  g  <- grade_for_style()
  ft <- sof_table(g, style = "bmj")
  n0 <- nrow(ft$footer$dataset)

  ft2 <- sof_add_notes(ft, c("First note.", "Second note."))
  expect_equal(nrow(ft2$footer$dataset), n0 + 2L)

  # Nothing usable -> the table is returned untouched rather than gaining a
  # blank footer line.
  for (empty in list(NULL, character(0), NA_character_, "", c(NA, ""))) {
    expect_equal(nrow(sof_add_notes(ft, empty)$footer$dataset), n0)
  }
  expect_error(sof_add_notes("not a flextable", "x"), regexp = "must be a flextable")
})

test_that("sof_notes reach the exported docx and the bundled script", {
  g <- grade_for_style()
  notes <- c("Event rates below 1%: analyse risk differences directly.",
             "Not an official GRADE Working Group assessment.")
  dir <- bundle_with_style(g, "notes_bundle", style = "bmj", sof_notes = notes)

  txt <- docx_text(file.path(dir, "sof_table.docx"))
  for (nt in notes) expect_match(txt, nt, fixed = TRUE)

  script <- paste(readLines(file.path(dir, "analysis.R"), warn = FALSE),
                  collapse = "\n")
  expect_match(script, "sof <- sof_add_notes(sof, c(", fixed = TRUE)
  for (nt in notes) expect_match(script, nt, fixed = TRUE)
  expect_false(is.null(tryCatch(parse(text = script), error = function(e) NULL)))
})

test_that("a bundle without notes renders no sof_add_notes call", {
  g   <- grade_for_style()
  dir <- bundle_with_style(g, "notes_absent", style = "bmj")
  expect_no_match(paste(readLines(file.path(dir, "analysis.R"), warn = FALSE),
                        collapse = "\n"),
                  "sof_add_notes", fixed = TRUE)
})

test_that("a note containing quotes still yields a parseable analysis.R", {
  g   <- grade_for_style()
  dir <- bundle_with_style(g, "notes_quotes", style = "bmj",
                           sof_notes = "The panel's \"important\" threshold.")
  script <- paste(readLines(file.path(dir, "analysis.R"), warn = FALSE),
                  collapse = "\n")
  expect_false(is.null(tryCatch(parse(text = script), error = function(e) NULL)))
  expect_match(docx_text(file.path(dir, "sof_table.docx")),
               'The panel\'s "important" threshold.', fixed = TRUE)
})

test_that("export_bundle rejects an unknown style instead of silently exporting one", {
  g <- grade_for_style()
  out_dir <- tempfile(); dir.create(out_dir)
  expect_error(
    export_bundle(g$meta, g, output_dir = out_dir, bundle_name = "bad_style",
                  include = c("script"), style = "grade_pro"),
    regexp = "should be one of"
  )
})

test_that("export_bundle includes rare-event artifacts when supplied", {
  d <- ingest_data(system.file("extdata", "rare_events_mock.csv", package = "pmatools"),
                   format = "long")
  rare <- run_rare_ma(d, effect_scale = "OR")
  ma <- rare$primary
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Rare Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  zip_path <- export_bundle(ma, g,
                            output_dir = out_dir,
                            bundle_name = "rare_bundle",
                            include = c("results"),
                            rare = rare)

  files <- zip::zip_list(zip_path)$filename
  expect_true("rare_event_diagnostics.csv" %in% files)
  expect_true("rare_event_method_table.csv" %in% files)
  expect_true("rare_event_method_forest.pdf" %in% files)
  # Plots ship as PDF only; the PNG copy was dropped in 0.5.1.
  expect_false(any(grepl("\\.png$", files)))
})

test_that("export_bundle script reruns rare-event methods when rare object supplied", {
  d <- ingest_data(system.file("extdata", "rare_events_mock.csv", package = "pmatools"),
                   format = "long")
  rare <- run_rare_ma(d, effect_scale = "OR")
  ma <- rare$primary
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Rare Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  zip_path <- export_bundle(ma, g,
                            output_dir = out_dir,
                            bundle_name = "rare_script_bundle",
                            include = c("script"),
                            rare = rare)

  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  script <- readLines(file.path(unz_dir, "analysis.R"), warn = FALSE)
  expect_true(any(grepl("run_rare_ma", script, fixed = TRUE)))
  expect_true(any(grepl("rare_event_method_forest.pdf", script, fixed = TRUE)))
})

test_that("legacy export_bundle(ma = ) named call works with a deprecation warning", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  # The warning fires once per session, so reset the rlang counter to keep this
  # test independent of the order the tests run in.
  rlang::reset_warning_verbosity("export_bundle_ma_arg")

  expect_warning(
    zip_path <- export_bundle(ma = ma, grade = g,
                              output_dir = out_dir,
                              bundle_name = "legacy_named",
                              include = c("data", "results")),
    regexp = "deprecated"
  )

  expect_true(file.exists(zip_path))
  files <- zip::zip_list(zip_path)$filename
  expect_true("data_long.csv" %in% files)
  expect_true("results.txt" %in% files)
})

test_that("legacy ma = call dispatches on a pmatools object too", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                    small_values = "desirable",
                                    rob_rationale = "Consensus RoB2: all domains low risk",
                                    indirectness = "no",
                                    outcome_name = "Test", threshold_type = "null"))
  out_dir <- tempfile()
  dir.create(out_dir)

  rlang::reset_warning_verbosity("export_bundle_ma_arg")

  expect_warning(
    zip_path <- export_bundle(ma = g,
                              output_dir = out_dir,
                              bundle_name = "legacy_grade",
                              include = c("results")),
    regexp = "deprecated"
  )
  expect_true(file.exists(zip_path))
})

test_that("export_bundle errors when no object is passed at all", {
  expect_error(export_bundle(output_dir = tempdir()))
})

# ---------------------------------------------------------------------------
# results.txt after a Core GRADE 4 Fig 2 low-RoB refit
# ---------------------------------------------------------------------------

# Not dominated (50% < 55%) and the low-RoB estimate lands in a different zone,
# so Fig 2 recommends "use low risk of bias studies only" and grade_meta()
# refits on the 3 low-RoB studies. tau.preset = 0 keeps the weights exact.
make_refit_grade <- function() {
  ma <- meta::metagen(TE = c(1.2, 0.02, 0.02, 0.02),
                      seTE = sqrt(1 / c(400, 400 / 3, 400 / 3, 400 / 3)),
                      studlab = c("High-1", "Low-1", "Low-2", "Low-3"),
                      sm = "RR", tau.preset = 0)
  g <- suppressWarnings(grade_meta(
    ma, study_design = "RCT",
    rob = c("very_serious", "no", "no", "no"),
    rob_rationale = "Consensus RoB2: study 1 high risk",
    indirectness = "no",
    small_values = "undesirable",
    threshold = 1.05, threshold_scale = "ratio",
    outcome_name = "Refit test"
  ))
  list(ma = ma, g = g)
}

read_bundle_results <- function(zip_path) {
  unz_dir <- tempfile(); dir.create(unz_dir)
  zip::unzip(zip_path, exdir = unz_dir)
  readLines(file.path(unz_dir, "results.txt"), warn = FALSE)
}

test_that("results.txt names the analysis set when grade_meta refit on low RoB", {
  fx <- make_refit_grade()
  skip_if_not(isTRUE(fx$g$rob_refit), "fixture did not trigger the low-RoB refit")

  out_dir <- tempfile(); dir.create(out_dir)
  # The all-studies object, as the Shiny app passes it: the summary block and
  # the certainty assessment below it then describe different analyses.
  zip_path <- export_bundle(fx$ma, fx$g,
                            output_dir = out_dir,
                            bundle_name = "refit_bundle",
                            include = c("results"))
  txt <- read_bundle_results(zip_path)

  expect_false(any(grepl("^\\[ Meta-analysis summary \\]$", txt)))
  expect_true(any(grepl("[ Meta-analysis summary - all studies (4 studies; NOT the analysis rated below) - Sensitivity analysis including high risk of bias studies ]",
                        txt, fixed = TRUE)))
  expect_true(any(grepl("[ Meta-analysis summary - low risk of bias studies only (3 of 4 studies; rated below) ]",
                        txt, fixed = TRUE)))

  # Both blocks are present, and the rated one comes before the certainty
  # assessment it belongs to.
  i_full  <- grep("- all studies", txt, fixed = TRUE)
  i_rated <- grep("- low risk of bias studies only", txt, fixed = TRUE)
  i_grade <- grep("[ Certainty assessment", txt, fixed = TRUE)
  expect_length(i_full, 1L)
  expect_length(i_rated, 1L)
  expect_lt(i_full, i_rated)
  expect_lt(i_rated, i_grade[1])
})

test_that("results.txt prints one qualified block when the rated analysis is passed", {
  fx <- make_refit_grade()
  skip_if_not(isTRUE(fx$g$rob_refit), "fixture did not trigger the low-RoB refit")

  out_dir <- tempfile(); dir.create(out_dir)
  # export_bundle(g) hands .write_results_txt() the refit object itself, so
  # there is only one estimate to report -- but it still must be labelled.
  zip_path <- export_bundle(fx$g,
                            output_dir = out_dir,
                            bundle_name = "refit_bundle_rated",
                            include = c("results"))
  txt <- read_bundle_results(zip_path)

  expect_false(any(grepl("^\\[ Meta-analysis summary \\]$", txt)))
  expect_true(any(grepl("[ Meta-analysis summary - low risk of bias studies only (3 of 4 studies; rated below) ]",
                        txt, fixed = TRUE)))
  expect_length(grep("[ Meta-analysis summary", txt, fixed = TRUE), 1L)
})

test_that("results.txt keeps the unqualified heading with no refit", {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                   small_values = "desirable",
                                   rob_rationale = "Consensus RoB2: all domains low risk",
                                   indirectness = "no",
                                   outcome_name = "Test", threshold_type = "null"))
  expect_false(isTRUE(g$rob_refit))

  out_dir <- tempfile(); dir.create(out_dir)
  zip_path <- export_bundle(ma, g,
                            output_dir = out_dir,
                            bundle_name = "no_refit_bundle",
                            include = c("results"))
  txt <- read_bundle_results(zip_path)

  expect_true(any(grepl("^\\[ Meta-analysis summary \\]$", txt)))
  expect_length(grep("[ Meta-analysis summary", txt, fixed = TRUE), 1L)
})

# ---- grade_args names are matched exactly ----------------------------------
#
# `$` on a list partial-matches. Before these tests, a bundle carrying only an
# `inconsistency_ci_diff` spec rendered that spec's value into the script's
# `inconsistency =` slot as well, so the "reproducible" analysis.R issued a
# manual Inconsistency override the reviewer never made.

render_script_txt <- function(ma, g, grade_args = list(), ma_args = list()) {
  out_path <- tempfile(fileext = ".R")
  .render_analysis_script(ma, g, ma_args = ma_args, grade_args = grade_args,
                          per = 1000, prediction = FALSE,
                          convert_smd_to_or = FALSE, baseline_risk = NULL,
                          threshold_label = NULL, out_path = out_path)
  paste(readLines(out_path, warn = FALSE), collapse = "\n")
}

# The single line the generated grade_meta() call devotes to `arg`, e.g.
#   "  inconsistency           = NULL,"
arg_line <- function(txt, arg) {
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  hit <- grep(paste0("^\\s*", arg, "\\s*="), lines)
  if (length(hit) == 0L) return(NA_character_)
  paste(trimws(lines[hit]), collapse = " ~~ ")
}

grade_args_fixture <- function() {
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(ma, study_design = "RCT", rob = "no",
                                   small_values = "desirable",
                                   rob_rationale = "Consensus RoB2: all low",
                                   indirectness = "no",
                                   outcome_name = "Test",
                                   threshold_type = "null"))
  list(ma = ma, g = g)
}

test_that("an inconsistency_ci_diff spec does not leak into inconsistency", {
  f <- grade_args_fixture()
  txt <- render_script_txt(
    f$ma, f$g,
    grade_args = list(inconsistency_ci_diff = list(origin = "scalar",
                                                   value = 0.4))
  )

  expect_match(txt, "inconsistency_ci_diff            = 0.4", fixed = TRUE)
  # ... and the scalar Inconsistency override stays at grade_meta()'s default.
  expect_equal(arg_line(txt, "inconsistency"), "inconsistency           = NULL,")
})

test_that("supplying a long grade_args name never answers for its prefix", {
  f <- grade_args_fixture()
  legal <- .grade_arg_names()

  # Every (short, long) pair in the registry where `$` would partial-match.
  pairs <- do.call(rbind, lapply(legal, function(short) {
    longs <- setdiff(legal[startsWith(legal, short)], short)
    if (length(longs) == 0L) return(NULL)
    data.frame(short = short, long = longs, stringsAsFactors = FALSE)
  }))
  expect_true(nrow(pairs) > 10L)   # registry sanity: the hazard is widespread

  # The baseline render is the documented fallback for every argument: NULL for
  # most, but object-derived for `indirectness` and `threshold`. Comparing
  # against it therefore asserts the right thing for those two as well.
  base_txt <- render_script_txt(f$ma, f$g)

  for (i in seq_len(nrow(pairs))) {
    short <- pairs$short[i]
    long  <- pairs$long[i]
    base_line <- arg_line(base_txt, short)
    # A registry name the template does not render (nothing to leak into).
    if (is.na(base_line)) next

    spec <- list(list(origin = "scalar", value = 0.4321))
    names(spec) <- long
    txt <- render_script_txt(f$ma, f$g, grade_args = spec)

    expect_equal(arg_line(txt, short), base_line,
                 info = paste0("grade_args$", long, " leaked into ", short))
  }
})

test_that("an unknown grade_args name aborts instead of being dropped", {
  f <- grade_args_fixture()
  expect_error(
    render_script_txt(f$ma, f$g,
                      grade_args = list(inconsistancy = list(origin = "scalar",
                                                             value = "yes"))),
    regexp = "inconsistancy"
  )
  expect_error(
    render_script_txt(f$ma, f$g,
                      grade_args = list(inconsistancy = list(origin = "scalar",
                                                             value = "yes"))),
    regexp = "Unknown grade_args name"
  )
  # The abort points at the argument that was meant.
  expect_error(
    render_script_txt(f$ma, f$g,
                      grade_args = list(inconsistancy = list(origin = "scalar",
                                                             value = "yes"))),
    regexp = "inconsistency"
  )
  # Unnamed specs cannot be matched either.
  expect_error(
    render_script_txt(f$ma, f$g,
                      grade_args = list(list(origin = "scalar", value = "yes"))),
    regexp = "must be named"
  )
  out_dir <- tempfile(); dir.create(out_dir)
  expect_error(
    export_bundle(f$ma, f$g, output_dir = out_dir,
                  bundle_name = "bad_name", include = c("script"),
                  grade_args = list(inconsistancy = list(origin = "scalar",
                                                         value = "yes"))),
    regexp = "Unknown grade_args name"
  )
})

# ---- threshold_baseline round-trip -----------------------------------------

test_that("the script pins the reviewer's threshold_baseline, not a re-derived one", {
  # Pooled control-arm risk here is 60/180 = 0.333; the reviewer anchors the
  # absolute threshold to 0.12 instead, so re-deriving it on re-run would
  # rescale the threshold and can change the rating.
  ma <- make_meta_for_bundle()
  g <- suppressWarnings(grade_meta(
    ma,
    small_values = "desirable", study_design = "RCT", rob = "no",
    rob_rationale = "Consensus RoB2: all low",
    indirectness = "no", outcome_name = "Test",
    threshold_type = "mid", threshold = 0.05,
    threshold_scale = "ard", threshold_baseline = 0.12
  ))
  expect_equal(g$threshold_baseline, 0.12)

  txt <- render_script_txt(ma, g)

  # The rendered text actually carries the reviewer's value ...
  expect_match(txt, "threshold_baseline      = 0.12", fixed = TRUE)

  # ... and re-issuing the generated grade_meta() call reproduces the rating.
  script_path <- tempfile(fileext = ".R")
  writeLines(txt, script_path)
  exprs <- parse(file = script_path)
  is_grade_call <- vapply(exprs, function(e) {
    is.call(e) && identical(e[[1]], as.name("<-")) &&
      is.call(e[[3]]) && identical(e[[3]][[1]], as.name("grade_meta"))
  }, logical(1))
  expect_equal(sum(is_grade_call), 1L)

  env <- new.env(parent = environment())
  env$ma <- ma
  suppressWarnings(eval(exprs[is_grade_call][[1]], envir = env))
  g2 <- env$g

  expect_equal(g2$threshold_baseline, g$threshold_baseline)
  expect_equal(g2$threshold_internal, g$threshold_internal)
  expect_equal(g2$certainty, g$certainty)
  expect_equal(g2$domain_assessments$judgment, g$domain_assessments$judgment)
})

test_that("threshold_baseline stays NULL when the rating never resolved one", {
  f <- grade_args_fixture()   # threshold_type = "null", no ARD threshold
  expect_null(f$g$threshold_baseline)
  expect_equal(arg_line(render_script_txt(f$ma, f$g), "threshold_baseline"),
               "threshold_baseline      = NULL,")
})

test_that("the multi-outcome script carries threshold_baseline through", {
  raw <- rbind(
    data.frame(studlab = c("A", "B", "C"), outcome = "Mortality",
               treat = "experimental", n = c(50, 60, 70), event = c(10, 15, 20),
               mean = NA_real_, sd = NA_real_, stringsAsFactors = FALSE),
    data.frame(studlab = c("A", "B", "C"), outcome = "Mortality",
               treat = "control", n = c(50, 60, 70), event = c(15, 20, 25),
               mean = NA_real_, sd = NA_real_, stringsAsFactors = FALSE)
  )
  d  <- suppressMessages(ingest_data(raw, format = "long"))
  ml <- suppressWarnings(run_ma_multi(d, sm = list("Mortality" = "OR")))
  set <- suppressWarnings(grade_meta_multi(
    ml,
    common = list(study_design = "RCT", rob = "no",
                  rob_rationale = "Consensus RoB2: all low",
                  indirectness = "no",
                  threshold_type = "mid", threshold = 0.05,
                  threshold_scale = "ard", threshold_baseline = 0.12, small_values = "desirable")
  ))

  out_path <- tempfile(fileext = ".R")
  .render_analysis_script_multi(set, per = 1000, prediction = FALSE,
                                style = "bmj", out_path = out_path)
  txt <- paste(readLines(out_path, warn = FALSE), collapse = "\n")

  expect_match(txt, "threshold_baseline", fixed = TRUE)
  expect_match(txt, "threshold_baseline = 0.12", fixed = TRUE)
})

# --- every bundled table fits its page (0.5.2) -------------------------------
#
# The BMJ table with its plain-language column was 10.3 in wide and the
# GRADEpro table with domain columns 11.3 in, on a landscape page with about
# 9 in between the margins: the right-hand columns were cut off in Word.

docx_layout <- function(path) {
  ex <- tempfile(); dir.create(ex)
  zip::unzip(path, files = "word/document.xml", exdir = ex)
  xml <- paste(readLines(file.path(ex, "word", "document.xml"), warn = FALSE),
               collapse = "")
  grids <- regmatches(xml, gregexpr("<w:tblGrid>.*?</w:tblGrid>", xml))[[1]]
  list(
    orient = regmatches(xml, gregexpr('(?<=w:orient=")[a-z]+', xml,
                                      perl = TRUE))[[1]],
    widths = vapply(grids, function(g) {
      sum(as.numeric(regmatches(g, gregexpr('(?<=w:w=")[0-9]+', g,
                                            perl = TRUE))[[1]])) / 1440
    }, numeric(1), USE.NAMES = FALSE))
}

test_that("every table in the bundle is landscape and within the margins", {
  g <- grade_for_style()
  for (style in c("bmj", "gradepro")) {
    d <- bundle_with_style(g, paste0("fit_", style), style = style)
    for (f in c("sof_table.docx", "grade_table.docx")) {
      lay <- docx_layout(file.path(d, f))
      expect_identical(lay$orient, "landscape", info = paste(style, f))
      expect_true(all(lay$widths <= .docx_text_width("landscape") + 0.01),
                  info = paste(style, f))
    }
  }
})

test_that(".ft_fit_width narrows a wide table and leaves a narrow one alone", {
  wide <- flextable::width(flextable::flextable(data.frame(a = 1, b = 2)),
                           width = 6)
  fitted <- .ft_fit_width(wide, "landscape")
  expect_equal(sum(dim(fitted)$widths), .docx_text_width("landscape"))
  # Proportions are kept: both columns were equal and stay equal.
  expect_equal(dim(fitted)$widths[[1]], dim(fitted)$widths[[2]])

  narrow <- flextable::width(flextable::flextable(data.frame(a = 1)),
                             width = 2)
  expect_identical(dim(.ft_fit_width(narrow, "portrait"))$widths,
                   dim(narrow)$widths)
})

test_that("a data frame wrapped in an argument spec renders as one literal", {
  # The app sends indirectness_subdomains as list(value = <data.frame>,
  # origin = "scalar"). It used to render as one string per cell, which
  # stopped analysis.R from being written at all.
  pico <- data.frame(
    subdomain = c("Population", "Intervention", "Comparison", "Outcome"),
    judgment  = c(rep("no_difference", 3), "similar_definition"),
    rationale = NA_character_
  )
  lit <- pmatools:::.multi_arg_lit(list(value = pico, origin = "scalar"))
  expect_length(lit, 1L)
  back <- eval(parse(text = lit))
  expect_equal(back$subdomain, pico$subdomain)
  expect_equal(back$judgment, pico$judgment)
})
