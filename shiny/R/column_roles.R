# column_roles.R - which column filled which role, and which studies survived
#
# Split out of ui_helpers.R. Three subjects, one file, because all three are
# the app telling the reviewer WHAT IT IS ACTUALLY ANALYSING rather than what
# they believe they asked for:
#
#   - Step 2's required fields and column mapping: the answers Run analysis
#     cannot proceed without, and the set of mapping selects that varies with
#     the outcome type.
#   - Step 1's canonical column roles. PMA_ROLE_LABELS names the roles the
#     analysis reads, in the order ingest_data() resolves them, and
#     pma_analysis_columns() narrows that list to the ones a loaded frame
#     carries -- which is what step1_data.R hides the rest of the preview
#     against. pma_load_summary() states what was loaded, as the sentence the
#     Step 1 banner carries.
#   - The risk-of-bias analysis set (Core GRADE Guide Fig 7-2). When the flowchart
#     reaches "use low risk of bias studies only", pmatools refits on that
#     subset and reports it through an R-level message() that never reaches a
#     browser. These helpers put the dropped studies on screen instead, pick
#     the analysis every Step 3 display after Risk of Bias is drawn from
#     (pma_presented_meta()), build the collapsible all-studies sensitivity
#     block, and turn the reviewer's manual answers to the flowchart's two
#     decision nodes into grade_meta() arguments
#     (pma_rob_flowchart_args()) - the answers that decide which studies the
#     analysis keeps.
#
# THE RULE FOR A NEW HELPER: it belongs here when it describes the INPUT to an
# analysis - the columns, the fields, the studies - rather than the analysis's
# result. A helper about the pooled estimate belongs elsewhere; a helper about
# which rows went into it belongs here.
#
# Pure: a data frame or a GRADE object in, a character vector, a data.frame or
# HTML out, no reactives. The Step 2 helpers are pure for a specific reason -
# step2_server() holds the reactive that decides whether the required-field
# marks are ARMED, so the rule they are painted from stays testable on its own.
#
# Callers: R/step1_data.R (the preview's column set and load banner),
# R/step2_ma.R (the required-field marks) and R/step3_grade.R (the
# analysis-set indicator and banner).

# ----- Step 2 required fields ---------------------------------------------
# Which of the two required Step 2 fields are still blank. Pure, so the rule
# the marks are painted from is testable without a session; step2_server()
# holds the reactive that calls it and decides whether the marks are ARMED
# (see PMA_STEP2_REQUIRED and the two-tier CSS in www/shadcn.css).
PMA_STEP2_REQUIRED <- c("outcome_name", "small_values")

pma_step2_required_unset <- function(outcome_name, small_values) {
  unset <- character(0)
  nm <- outcome_name
  if (is.null(nm) || length(nm) != 1L || is.na(nm) ||
      !nzchar(trimws(as.character(nm)))) {
    unset <- c(unset, "outcome_name")
  }
  sv <- small_values
  if (is.null(sv) || length(sv) != 1L || is.na(sv) ||
      !nzchar(as.character(sv))) {
    unset <- c(unset, "small_values")
  }
  unset
}

# ----- Step 2 column mapping ----------------------------------------------
# The mapping selects are required too, but the set of them is not fixed: a
# binary outcome needs `event`, a continuous one `mean` and `sd`. They ride on
# the same `pma_required_fields` message as the two fields above -- the client
# paints them with the same two-tier mark, and (once ARMED) opens the accordion
# panel hiding any that is blank, so pressing Run analysis can never leave the
# reviewer looking at a collapsed panel with no idea what is wrong.
#
# ALL is what the message declares it manages, and stays fixed on purpose: the
# client caches per-id flags, so an id dropped from the list would keep its
# last mark rather than losing it when the outcome type changes.
PMA_STEP2_MAPPING_ALL <- c("col_studlab", "col_treat", "col_n",
                           "col_event", "col_mean", "col_sd")

pma_step2_mapping_required <- function(outcome_type) {
  measure <- if (identical(outcome_type, "continuous")) {
    c("col_mean", "col_sd")
  } else {
    "col_event"
  }
  c("col_studlab", "col_treat", "col_n", measure)
}

# `values` is a named list of the current select values, keyed by input id.
pma_step2_mapping_unset <- function(outcome_type, values) {
  required <- pma_step2_mapping_required(outcome_type)
  is_blank <- function(id) {
    v <- values[[id]]
    is.null(v) || length(v) != 1L || is.na(v) ||
      !nzchar(trimws(as.character(v)))
  }
  required[vapply(required, is_blank, logical(1))]
}

# --------------------------------------------------------------------------
# Canonical column roles (Step 1)
# --------------------------------------------------------------------------
# The roles the analysis reads, in the order detect_column_roles() resolves
# them -- which is the order ingest_data() uses. This survives as the single
# source of that order and of the human labels; its only reader now is
# pma_analysis_columns() below, which uses the NAMES to decide which preview
# columns Step 1 shows. The labels are kept with them so a role cannot be
# added here without a name for it.
PMA_ROLE_LABELS <- c(
  studlab      = "Study",
  treat        = "Arm",
  n            = "Sample size",
  event        = "Events",
  mean         = "Mean",
  sd           = "SD",
  outcome      = "Outcome",
  rob          = "Risk of bias",
  indirectness = "Indirectness",
  subgroup     = "Subgroup",
  score_type   = "Score type"
)

# The columns the analysis actually reads, in role order, restricted to those
# the data carries. Everything else is context the reviewer brought along.
pma_analysis_columns <- function(data) {
  intersect(names(PMA_ROLE_LABELS), names(data))
}

# What was loaded, as a sentence. Replaces the monospace "Status: 36 rows, 18
# studies (long format)." line -- same facts, in the banner that says them.
pma_load_summary <- function(data) {
  rows    <- nrow(data)
  studies <- length(unique(as.character(data$studlab)))
  if (!"outcome" %in% names(data)) {
    return(sprintf("%d rows, %d studies, long format.", rows, studies))
  }
  units <- length(unique(paste(data$studlab, data$outcome, sep = "\r")))
  sprintf("%d rows, %d studies, %d study-outcomes, long format.",
          rows, studies, units)
}

# --------------------------------------------------------------------------
# Risk-of-bias analysis set (Core GRADE Guide Fig 7-2)
# --------------------------------------------------------------------------
# pmatools 0.5 refits the meta-analysis on the low risk-of-bias subset when
# the flowchart reaches "use low risk of bias studies only" (rob_refit =
# TRUE, the default). Every domain, the rating target, the baseline risk and
# the Summary of Findings then rest on that restricted estimate, so the
# pooled effect shown in Step 3 can differ from the one computed in Step 2.
# The package reports this through an R-level message() that never reaches
# the browser; the helpers below put the same facts on screen.
#
# Returns NULL whenever the analysis rests on all studies, so every caller
# can render nothing at all rather than an empty container.
pma_analysis_set_info <- function(g) {
  if (is.null(g)) return(NULL)
  if (!identical(g$rob_analysis_set %||% "all", "low_only")) return(NULL)

  meta_full <- g$meta_full %||% g$meta
  meta_used <- g$meta
  if (is.null(meta_used) || is.null(meta_full)) return(NULL)

  # $rob_refit is FALSE when the restriction was recommended but skipped
  # (fewer than two low risk-of-bias studies, or update.meta() failed). The
  # recommendation still stands, but $meta is then the full analysis.
  refit <- isTRUE(g$rob_refit)

  studlab_full <- as.character(meta_full$studlab %||% character(0))
  studlab_used <- as.character(meta_used$studlab %||% character(0))
  dropped <- if (refit) setdiff(studlab_full, studlab_used) else character(0)

  .k <- function(m, lab) {
    k <- suppressWarnings(as.integer(m$k %||% NA_integer_))
    if (is.na(k)) length(lab) else k
  }
  .eff <- function(m) {
    out <- tryCatch(format_effect(m, g$outcome_type, prediction = FALSE),
                    error = function(e) NA_character_)
    if (is.null(out) || length(out) != 1 || is.na(out)) "not estimable"
    else gsub("\n", "; ", out)
  }

  list(
    refit      = refit,
    k_full     = .k(meta_full, studlab_full),
    k_used     = .k(meta_used, studlab_used),
    dropped    = dropped,
    effect_all = .eff(meta_full),
    effect_low = if (refit) .eff(meta_used) else NULL
  )
}

# The label of the all-studies analysis after a refit. The package's own
# constant when the staged sources carry it, so the app and the exported
# tables cannot word it differently; the literal is the same string.
pma_rob_sensitivity_label <- function() {
  if (exists("PMA_ROB_SENSITIVITY_LABEL", inherits = TRUE)) {
    get("PMA_ROB_SENSITIVITY_LABEL", inherits = TRUE)
  } else {
    "Sensitivity analysis including high risk of bias studies"
  }
}

# The analysis every Step 3 display after Risk of Bias is drawn from: the
# low-RoB refit when Core GRADE Guide Fig 7-2 restricted the evidence and the
# refit happened, otherwise `fallback` (the Step 2 analysis, state$ma). This
# is the analysis grade_meta() rated every later domain on, so a forest or a
# funnel drawn from anything else shows studies the rating excluded.
pma_presented_meta <- function(g, fallback = NULL) {
  if (!is.null(g) && identical(g$rob_analysis_set, "low_only") &&
      isTRUE(g$rob_refit) && inherits(g$meta, "meta")) {
    return(g$meta)
  }
  fallback
}

# What identifies an analysis for change detection between two RE-RATINGS of
# the same Step 2 analysis. Beyond the studies and the pooled estimates it
# carries every model setting a forest or funnel draws (which model is shown,
# the tau2 estimator, the random-effects CI method, the CI level), so a
# change of any of them is a change of analysis.
pma_meta_signature <- function(m) {
  if (is.null(m)) return(NULL)
  pick <- c("sm", "k", "random", "common", "method", "method.tau",
            "method.random.ci", "hakn", "level", "level.ma", "prediction",
            "tau2", "TE.random", "seTE.random", "lower.random",
            "upper.random", "TE.common", "seTE.common", "lower.common",
            "upper.common")
  c(list(studlab = as.character(m$studlab), TE = m$TE, seTE = m$seTE),
    stats::setNames(lapply(pick, function(nm) m[[nm]]), pick))
}

# Whether the presented analysis has to be replaced. Always when the Step 2
# analysis itself changed (`ma_changed`): the identity of state$ma is the
# authority there, and no signature can be trusted to see every setting.
# Otherwise - a re-rating of the same analysis - only when the analysis to
# present differs, so a rationale keystroke does not redraw every plot.
pma_presented_meta_changed <- function(current, nxt, ma_changed) {
  if (isTRUE(ma_changed)) return(TRUE)
  if (xor(is.null(current), is.null(nxt))) return(TRUE)
  !identical(pma_meta_signature(current), pma_meta_signature(nxt))
}

# The collapsible all-studies block on the Final certainty tab is a STATIC
# <details> in step3_ui() (a renderUI would rebuild it, and collapse it, on
# every re-rating, and its imageOutput would not re-bind cleanly). These two
# fill its summary line and its sentence; both are NULL unless the estimate
# is the low-RoB refit, because only then is there a second analysis to
# show - and it is shown there, labelled, and nowhere as the result.
pma_rob_sensitivity_summary <- function(g) {
  info <- pma_analysis_set_info(g)
  if (is.null(info) || !isTRUE(info$refit)) return(NULL)
  paste0("Sensitivity analysis: including high risk of bias studies (",
         info$k_full, " studies)")
}

pma_rob_sensitivity_text <- function(g) {
  info <- pma_analysis_set_info(g)
  if (is.null(info) || !isTRUE(info$refit)) return(NULL)
  sprintf(paste0("%s. Not the analysis rated: the certainty rating, the ",
                 "Summary of Findings and every domain after Risk of ",
                 "Bias rest on the %d low risk of bias studies. All ",
                 "%d studies: %s."),
          pma_rob_sensitivity_label(), info$k_used, info$k_full,
          # The package's own formatting of the all-studies result, so the
          # block and the SoF footnote cannot word it differently.
          g$rob_sensitivity$effect %||% info$effect_all)
}

# ----- Manual answers to the two Fig 7-2 decision nodes ------------------
# The Risk of Bias tab offers "Auto (computed: ...) / Yes / No" beside the
# flowchart for "Is the evidence dominated by high risk of bias studies?" and
# "Are there substantial differences in estimate of effect between high and
# low risk of bias studies?". A non-Auto choice needs the shared rationale,
# exactly like the scalar override beside it; without one the answers are
# not sent (the scalar override's .override_or_ignore() behaviour), so
# grade_meta() never sees an answer it would abort on.
PMA_ROB_NODE_CHOICE_VALUES <- c("auto", "yes", "no")

# "yes" -> TRUE, "no" -> FALSE, anything else (auto, NULL, "") -> NULL.
pma_rob_node_value <- function(choice) {
  if (is.null(choice) || length(choice) != 1L || is.na(choice)) return(NULL)
  switch(as.character(choice), yes = TRUE, no = FALSE, NULL)
}

# The radio labels are fixed. The computed answer is NOT written into them:
# relabelling a radio from the server means re-sending its selection, which
# reverts a click made while a re-rating is in flight and pushes one
# outcome's answer into the next outcome's freshly built widget. It is shown
# in its own output beside each radio instead (pma_rob_node_computed_text()).
PMA_ROB_NODE_CHOICE_NAMES <- c("Auto (use the computed answer)", "Yes", "No")

# The computed answer to one node, as the line beside its radio. `computed`
# is TRUE / FALSE, NA (the node was not reached) or NULL (nothing rated
# yet); `bypassed` is TRUE while the scalar RoB override replaces the
# flowchart, in which case nothing was computed and nothing is answered.
pma_rob_node_computed_text <- function(computed, bypassed = FALSE) {
  word <- if (isTRUE(bypassed)) {
    "flowchart bypassed (rating overridden)"
  } else if (is.null(computed) || length(computed) != 1L) {
    "not yet computed"
  } else if (is.na(computed)) {
    "not reached"
  } else if (isTRUE(computed)) "Yes" else "No"
  sprintf("Computed answer: %s", word)
}

# The grade_meta() arguments the two choices and the rationale stand for.
# `bypassed` is TRUE while the scalar rob override is in force: it replaces
# the flowchart, so there is no node to answer and nothing is sent.
#
# Returns list(args = <named list, empty when nothing is sent>, status =
# "none" | "applied" | "rationale_missing" | "bypassed"). Only the arguments
# actually set are named in `args`, which is what pma_grade_arg_specs()
# expects (an argument the reviewer did not set must be absent).
pma_rob_flowchart_args <- function(dominated_choice, substantial_choice,
                                   rationale, bypassed = FALSE) {
  dom <- pma_rob_node_value(dominated_choice)
  sub <- pma_rob_node_value(substantial_choice)
  if (is.null(dom) && is.null(sub)) {
    return(list(args = list(), status = "none"))
  }
  if (isTRUE(bypassed)) return(list(args = list(), status = "bypassed"))
  rat <- if (is.null(rationale) || length(rationale) == 0L) "" else
    trimws(as.character(rationale)[1])
  if (is.na(rat) || !nzchar(rat)) {
    return(list(args = list(), status = "rationale_missing"))
  }
  args <- list()
  if (!is.null(dom)) args$rob_dominated <- dom
  if (!is.null(sub)) args$rob_substantial_difference <- sub
  args$rob_flowchart_rationale <- rat
  list(args = args, status = "applied")
}

# One-line state notice for the persistent Step 3 indicator. Self-contained:
# it reads the rated object only, so it is unaffected by anything the sticky
# certainty badge / summary do.
pma_analysis_set_indicator <- function(g) {
  info <- pma_analysis_set_info(g)
  if (is.null(info)) return(NULL)
  htmltools::div(
    class = "pma-analysis-set",
    htmltools::span(class = "pma-analysis-set-label", "Analysis set"),
    if (info$refit) {
      sprintf("low risk-of-bias studies only (%d of %d studies)",
              info$k_used, info$k_full)
    } else {
      sprintf(paste0("all %d studies; the recommended low risk-of-bias ",
                     "restriction could not be applied"), info$k_full)
    }
  )
}

# Full explanatory banner for the Risk of Bias and Final certainty tabs.
# Excluded study labels are folded into a <details> once the list grows past
# eight, so a large meta-analysis cannot push the rest of the tab off screen.
pma_analysis_set_banner <- function(g) {
  info <- pma_analysis_set_info(g)
  if (is.null(info)) return(NULL)

  rule <- paste0(
    "Core GRADE Guide Fig 7-2 recommends restricting the analysis to low ",
    "risk-of-bias studies when they and the high risk-of-bias studies give ",
    "substantially different estimates (a difference that matters and that ",
    "the test for subgroup differences does not leave to chance, or the ",
    "reviewer's own answer on the Risk of Bias tab).")

  if (!info$refit) {
    return(pma_banner(
      htmltools::strong("Restriction recommended but not applied. "),
      rule,
      sprintf(paste0(" Here the restriction could not be carried out (fewer ",
                     "than two low risk-of-bias studies remained, or the ",
                     "refit failed), so every number shown in Step 3 is ",
                     "still the all-studies analysis of %d studies: %s."),
              info$k_full, info$effect_all)
    ))
  }

  estimate_row <- function(label, value) {
    htmltools::div(
      class = "pma-analysis-set-estimate",
      htmltools::span(class = "pma-analysis-set-estimate-label", label),
      htmltools::span(class = "pma-analysis-set-estimate-value", value)
    )
  }
  dropped_list <- htmltools::span(
    class = "pma-analysis-set-studies",
    paste(info$dropped, collapse = ", "))

  pma_banner(
    htmltools::strong("Analysis restricted to low risk-of-bias studies. "),
    rule,
    sprintf(paste0(" Every domain judgment, the rating target, the forest ",
                   "and funnel plots after Risk of Bias, the Summary of ",
                   "Findings and the export therefore rest on %d of %d ",
                   "studies, not on the pooled estimate reported in Step 2. ",
                   "The control-group risk on the Configuration tab (the ",
                   "threshold conversion, the OIS event rate and the ",
                   "baseline risk of the absolute effects) stays the ",
                   "all-studies risk: it converts the threshold the risk of ",
                   "bias flowchart itself compares against, so it cannot ",
                   "depend on that flowchart's answer. The all-studies ",
                   "analysis is shown only as a sensitivity analysis."),
            info$k_used, info$k_full),
    htmltools::div(
      class = "pma-analysis-set-compare",
      estimate_row(sprintf("Rated: low risk of bias only (%d)", info$k_used),
                   info$effect_low),
      estimate_row(sprintf(paste0("Sensitivity analysis: including high ",
                                  "risk of bias studies (%d)"), info$k_full),
                   info$effect_all)
    ),
    if (length(info$dropped)) {
      htmltools::div(
        class = "pma-analysis-set-dropped",
        sprintf("%d %s excluded from the estimate above: ",
                length(info$dropped),
                if (length(info$dropped) == 1) "study" else "studies"),
        if (length(info$dropped) > 8) {
          htmltools::tags$details(
            class = "pma-analysis-set-details",
            htmltools::tags$summary("Show the excluded study labels"),
            dropped_list)
        } else {
          dropped_list
        }
      )
    }
  )
}
