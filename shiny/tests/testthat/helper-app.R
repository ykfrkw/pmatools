# helper-app.R - make the app's pure helpers available to the tests.
#
# There is no package here, so nothing can be library()'d. The files below are
# sourced straight out of R/, in the order app.R sources them, and every one of
# them only DEFINES things at source time - no Shiny session is created, no
# reactive is touched.
#
# The six files after R/ui_helpers.R are what came out of it when it was split
# by role: the multi-outcome bank, the provenance signatures and input
# registry, the judgment badges and flowcharts, the forest / funnel display
# panels, the column-role and analysis-set helpers, and the Summary of Findings
# presentation. They are all pure and the suite calls into all six directly, so
# they are on the list for the same reason R/ui_helpers.R always was. They keep
# app.R's relative order among themselves and sit immediately after the file
# they were carved out of, so that a helper moving between the seven never
# changes what the suite has loaded.
#
# R/step3_pubias.R is on the list for neither half: it defines
# step3_pubias_server() and .effective_pubias_k() and nothing else, and no test
# calls either. It is sourced anyway so that the helper keeps loading the same
# set of files app.R does - a file left off the list is a file whose parse
# errors and top-level name collisions the suite would stop noticing.
#
# R/step1_data.R, R/step2_ma.R and R/step3_grade.R are on the list for their
# UI halves only: step1_ui(), step2_ui() and step3_ui() are pure functions of
# `state` and can be rendered to HTML and inspected (see test-step1-input.R,
# test-step2-layout.R and test-confirm-checkbox.R). The step1_input*.R,
# step1_table_check.R and step2_layout.R files they build on are pure. Their
# other halves, step1_server(), step2_server() and step3_server(), are merely
# defined here and never called - like R/step4_export.R, whose server
# functions need `input` /
# `output` / `session` / `state` and a Shiny test harness this app does not
# have.
#
# Sourcing a file for one half of it is only safe because nothing in it runs
# at source time and no top-level name collides with one already sourced;
# test-vendor-collisions.R is the standing guard on the second half of that.

# testthat::test_dir() sets the working directory to tests/testthat before
# sourcing helpers, so walking up from getwd() lands on the app root -- which
# is shiny/ now that the app is a subdirectory of the package repo, not the
# repo root. tests/testthat.R starts its own walk from the script path
# instead, because it runs before test_dir() has set anything.
PMA_APP_ROOT <- local({
  d <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(d, "app.R"))) {
    up <- dirname(d)
    if (identical(up, d)) stop("could not find app.R above ", getwd())
    d <- up
  }
  d
})

# The five files the package's old R/utils.R was split into, which the running
# app gets from the staged copy under R/_pmatools/. judgment_display.R reads
# GRADE_LEVEL_SOURCE_WORDING / .grade_level_wording()
# (R/grade_vocabulary.R) so the app's badges and the Evidence Profile cannot
# word the same judgment differently, and it reaches the Core GRADE DOIs
# through .core_grade_doi_url() (R/house_style.R) for the same reason; without
# them every badge test would fail on a missing object rather than on a wrong
# label. The other three ride along because they were sourced as one file
# before the split and nothing here should depend on which of the five a
# helper ended up in. Both locations are tried and neither is required: a
# checkout with no staged bundle still has ../../R relative to shiny/, and the
# guard keeps the helper usable in a tree where the sources are laid out some
# third way.
#
# R/multi_outcome.R rides along for PMATOOLS_DISPLAY_ATTR and the set
# constructor: the app's export helpers write that attribute and build a
# pmatools_set out of the banked outcomes, so without it their tests would
# fail on a missing object rather than on a wrong bundle.
#
# R/data_ingest.R rides along because Step 1 is built ON it: step1_data.R
# calls ingest_data() on every load, so a test of that step has to see the
# same canonical frame the app does rather than one hand-built beside it.
#
# R/not_reported.R rides along because pma_outcomes_list() and the modal
# helpers are built ON it: `.is_not_reported()`, `.rated_outcomes()` and
# `not_reported_outcome()` decide which saved rows survive normalisation, and
# an app-side re-implementation of that class check is exactly the drift the
# other three entries are here to prevent.
# R/rare_step3.R and R/rare_events.R ride along for the same reason as the
# four above: the Configuration tab's rare-event block (.rare_method_block()
# in R/step3_threshold.R) prints rare_method_statement() and
# PMA_RARE_NO_CC_NOTE verbatim, and .rare_method_label() reads the method
# labels off .rare_method_specs() so the app and the fitted suite cannot name
# the same method two ways. Without them a test of that block would fail on a
# missing object rather than on wrong copy.
#
# R/domain_imprecision.R joined the list in 0.5.1 for exactly that reason. The
# four-clinical-questions block (R/step3_threshold.R) and the question footnote
# (R/sof_display.R) both name the worse side of the threshold through
# .threshold_worse_sign(), and both quote PMA_NO_MARGIN_PLACEHOLDER verbatim,
# so that the side the app echoes is the side Imprecision tested and the reason
# on screen is the reason in the package's own abort. Sourced, not
# re-implemented: a second reading of `small_values` in the app would be free to
# disagree with the rating it describes.
#
# R/sm_names.R joined in 0.9.1: step3_grade.R reads every `$sm` through
# .sm_of(), so {meta}'s "ROM" is read as pmatools' "RoM".
#
# R/rating_target.R joined in 0.13.0: .pooled_te() and the two sides of a
# threshold (.thr_lower() / .thr_upper()) are read by the publication-bias
# tiles, the margin banner and the rare-event crossing note.
#
# R/forest_accessibility.R joined in 0.12.1 with R/plot_forest.R (for
# .resolve_arm_labels() and .nzchar1(), which it reads) and R/forest_layout.R
# (which plot_forest.R and rare_events.R call into): the "Show data as table"
# block (pma_forest_a11y_table() in R/plot_panels.R) prints the package's own
# .forest_study_table() rows, so its test must see that function, not a stub.
for (.stem in c("grade_vocabulary.R", "house_style.R", "domain_row.R",
                "meta_quantities.R", "effect_scales.R",
                "multi_outcome.R", "data_ingest.R",
                "not_reported.R", "rare_events.R", "rare_step3.R",
                "domain_imprecision.R", "sm_names.R", "rating_target.R",
                "forest_layout.R", "plot_forest.R",
                "forest_accessibility.R")) {
  for (.f in c(file.path(PMA_APP_ROOT, "R", "_pmatools", .stem),
               file.path(dirname(PMA_APP_ROOT), "R", .stem))) {
    if (file.exists(.f)) {
      source(.f)
      break
    }
  }
}
rm(.stem)

# R/app_shell.R (the page shell: splash, header, banner, tour stops) is pure
# chrome like R/ui_helpers.R and is tested by test-app-shell.R.
for (.f in c("R/ui_helpers.R", "R/app_shell.R",
             "R/outcome_bank.R", "R/outcome_provenance.R",
             "R/judgment_display.R", "R/plot_panels.R", "R/column_roles.R",
             "R/sof_display.R", "R/educational_copy.R", "R/step3_threshold.R",
             "R/step3_imprecision.R", "R/step3_pubias.R", "R/step3_reason.R",
             "R/step3_verdict.R", "R/step3_summary_panel.R",
             "R/glossary.R", "R/step3_evidence.R",
             "R/step3_evidence_answers.R", "R/step3_evidence_ui.R",
             "R/step3_domain_page.R", "R/step3_domain_page_server.R",
             "R/step3_node_cards.R",
             "R/step3_node_answers.R",
    "R/step3_node_attribution.R",
             "R/step1_input.R", "R/step1_table_check.R", "R/step1_input_ui.R",
             "R/step2_layout.R", "R/step1_data.R",
             "R/step2_ma.R", "R/step3_grade.R",
             "R/flowchart_nodes.R", "R/session_codec.R", "R/session_io.R",
             "R/session_rebuild.R", "R/session_summary.R",
             "R/session_server.R")) {
  source(file.path(PMA_APP_ROOT, .f))
}
rm(.f)

# ----- The whole vendored package, for the tests that need a REAL rating ---
#
# The loop above sources the eleven vendored files the app's own helpers are
# built ON, into the global environment, exactly as app.R does. This is a
# different need: pma_question_of() and pma_question_note() take a RATED
# OBJECT, and the round-trip they must satisfy is
# question -> grade_meta() -> question. A hand-built stub proves the branch
# table and nothing about whether grade_meta() stores what the branch table
# reads, which is the half that actually breaks.
#
# So the whole of R/_pmatools/ is sourced into an environment of its own, the
# way app.R sources it into the session, and grade_meta() is called out of
# there. Deliberately NOT added to the loop above: sourcing thirty-nine files
# into the global environment would put every package internal in front of
# every app test, and test-vendor-collisions.R exists because that is a silent
# override rather than an error. Here the package is behind one name and
# nothing in it can shadow anything.
#
# Memoised, because it is thirty-nine files and two test files want it. NULL
# when there is no staged bundle, which the callers skip on rather than fail:
# `Rscript shiny/stage_bundle.R` is the fix and the skip message says so.
pma_vendored_pkg <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    dir <- file.path(PMA_APP_ROOT, "R", "_pmatools")
    if (!dir.exists(dir)) return(NULL)
    env <- new.env(parent = globalenv())
    for (f in list.files(dir, pattern = "[.][Rr]$", full.names = TRUE)) {
      sys.source(f, envir = env)
    }
    cached <<- env
    env
  }
})
