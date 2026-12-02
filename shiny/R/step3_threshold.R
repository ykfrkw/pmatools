# step3_threshold.R - pure helpers behind the Step 3 Configuration tab
#
# Split out of step3_grade.R, which had grown past four thousand lines. Every
# function here is pure: it reads its arguments (and file-scope constants) and
# nothing else - no `input`, no `output`, no `session`, no `state`. That is what
# makes them testable without Shiny, and it is the property to preserve when
# adding to this file. Sourced BEFORE R/step3_grade.R (see local_files in
# app.R), though R only needs the definitions to exist by call time.
#
# What it reads: the answers the Configuration tab holds - a question, a
# summary measure, a threshold, a control-arm risk, a display unit - plus
# EDU_COPY (R/educational_copy.R), the clinical-question vocabulary
# (R/ui_helpers.R) and three staged pmatools helpers it must not second-guess
# (.threshold_worse_sign(), PMA_NO_MARGIN_PLACEHOLDER, rare_method_statement()).
# What it produces: grade_meta() arguments, converted thresholds, copy strings
# and the tab's HTML blocks. R/step3_grade.R is the only caller of most of it;
# R/sof_display.R calls pma_question_of() to name a question in a footnote.
#
# THE FOUR CLINICAL QUESTIONS live in their own block below, between the
# absolute-scale conversion and the directed conversion, because the question
# is what decides which threshold the conversion is even for. A helper that
# maps between a question and grade_meta() arguments or the copy on screen
# belongs there; one that reads a rated object to build a Summary of Findings
# sentence belongs in R/sof_display.R instead.
#
# THE INDIRECTNESS HELPERS (the worst-case fold, the legacy-answer upgrade,
# the override gate, the "very close" reason fallback and the per-answer
# Core GRADE examples block) sit together further down. A helper that decides
# what one of the four Fig 8-2 radios sends, or renders copy beside them,
# belongs there.
#
# THE RULE SET (pmatools 0.8) has its own short block after the publication-
# bias wizard helpers: the choice between the Core GRADE Guide and the 0.5.x
# BMJ 2025 rules, the "some concerns" fold it implies and the tab section that
# offers it. A helper that only reads which rule set is in force belongs there.

# ----- Why is there no analysis? ------------------------------------------
#
# When Step 2 cannot run, `ma()` sets state$ma to NULL and records WHAT WAS
# MISSING in state$ma_blocked, a character vector of human labels. Step 3 then
# has to explain itself instead of printing "Run analysis and configure
# domains." at a reviewer who did run one and then emptied a required field.
#
# Three Step 3 outputs say it (final_certainty, sof_preview,
# cert_incomplete_banner) and a fourth reads the identity subset
# (outcome_name_echo), so the sentence is built here, once, rather than four
# times. Pure: labels in, string out, no session.

# The Step 2 outcome-identity fields, spelled exactly as ma() records them in
# state$ma_blocked. Kept beside the message builder because these two are the
# only things that must agree on the wording; step2_ma.R reads this constant
# rather than repeating the strings.
STEP2_IDENTITY_FIELD_LABELS <- c(
  outcome_name = "Outcome name",
  small_values = "Direction (smaller = favorable?)"
)

# Readable names for the column-mapping selectors, so a blocked message can
# name a missing column the way the Step 2 label does rather than by its
# canonical data-frame name.
STEP2_COLUMN_FIELD_LABELS <- c(
  studlab = "Study label column",
  treat   = "Arm / treatment column",
  n       = "Sample size column",
  event   = "Events column",
  mean    = "Mean column",
  sd      = "SD column"
)

# Canonical column name -> the label a blocked message prints. An unmapped
# name is passed through rather than dropped, so a new required column shows
# up as itself instead of vanishing from the sentence.
step2_column_labels <- function(cols) {
  if (is.null(cols) || !length(cols)) return(character(0))
  cols <- as.character(cols)
  lab <- unname(STEP2_COLUMN_FIELD_LABELS[cols])
  ifelse(is.na(lab), cols, lab)
}

step3_blocked_fields <- function(blocked) {
  if (is.null(blocked)) return(character(0))
  blocked <- as.character(blocked)
  blocked <- blocked[!is.na(blocked) & nzchar(blocked)]
  unique(blocked)
}

# The subset of state$ma_blocked that names an outcome-identity field, i.e.
# something the reviewer answers in Step 2's first card rather than in the
# column mapping. output$outcome_name_echo uses it to stop printing a stale
# outcome name as though it were still in force.
step3_blocked_identity <- function(blocked) {
  intersect(step3_blocked_fields(blocked), unname(STEP2_IDENTITY_FIELD_LABELS))
}

# The one sentence. NULL when nothing is recorded, which callers read as
# "no analysis has been attempted" and answer with their idle placeholder.
step3_blocked_message <- function(blocked) {
  fields <- step3_blocked_fields(blocked)
  if (!length(fields)) return(NULL)
  paste0("No analysis. Step 2 is missing: ", paste(fields, collapse = ", "),
         ". Go back to Step 2 and complete it.")
}

# --------------------------------------------------------------------------
# The per-N display unit
# --------------------------------------------------------------------------
# ONE setting for the whole app, owned by the Configuration tab
# (input$per). It changes how event rates are DISPLAYED and what
# sof_table(per =) / export_bundle(per =) are given. It changes nothing the
# rating is computed from.
#
# Internal storage stays per-1,000 throughout: threshold_abs_state(),
# threshold_baseline_state(), .threshold_grade_args() and ois_p0_value() all
# keep their /1000 arithmetic. Only the number on screen, its label and the
# two export arguments move. That is what keeps a reviewer's switch from 1,000
# to 100 from silently re-scaling a threshold they already justified in
# writing.
# Two of these four are for rare events. Core GRADE 7 presents absolute
# effects per 1,000, which is the right unit for an outcome that happens; it is
# the wrong one for an outcome that does not. At a control-arm event rate of
# 0.05% the table prints "0 per 1,000" against "0 per 1,000" and a difference
# of "0 per 1,000" - three zeros where the whole finding should be - so the
# unit has to be able to grow with the rarity of the event
# (shiny/SPEC.md 3.4.14).
#
# Ascending, and read in order by step3_rare_per_seed(): the seed is the
# SMALLEST unit at which the control-arm risk still has a figure to show.
STEP3_PER_UNITS <- c(100L, 1000L, 10000L, 100000L)
STEP3_PER_DEFAULT <- 1000L

# ACCEPTED is not OFFERED, and the split is the point.
#
# STEP3_PER_UNITS above is what step3_per_unit() will ACCEPT: narrowing it
# would make a seeded 10,000 fail validation and snap back to 1,000, and since
# app.R routes state$display$per through the same function, the exported
# denominator would then disagree with the one on screen.
#
# What the radio OFFERS is this shorter list. 10,000 and 100,000 answer a
# question only a rare-event analysis asks, and a reviewer pooling ordinary
# event rates should not have to read past them to find the two units they
# actually pick between.
STEP3_PER_UNITS_COMMON <- c(100L, 1000L)

# The units the radio should show. `rare` is whether the analysis on screen is
# flagged rare; `selected` is the unit currently in force.
#
# `selected` is in the list whatever it is. An analysis can stop being rare -
# a column remapped, a study dropped - while 10,000 is still the unit in
# force, and a radio rendered without its own selected value shows no
# selection at all and pushes a different unit back to the server on the next
# rebuild.
step3_per_units_offered <- function(rare = FALSE,
                                    selected = STEP3_PER_DEFAULT) {
  units <- if (isTRUE(rare)) STEP3_PER_UNITS else STEP3_PER_UNITS_COMMON
  sort(unique(c(units, step3_per_unit(selected))))
}

# Labels for the radio, built from the units rather than written out beside
# them: a unit added above and not here would be silently unofferable.
step3_per_choices <- function(units = STEP3_PER_UNITS) {
  stats::setNames(
    as.character(units),
    sprintf("%s patients", format(units, big.mark = ",", scientific = FALSE,
                                  trim = TRUE)))
}

# The per-N unit a rare-event analysis should OPEN on.
#
# `event_rate_c` is rare_event_diagnostics()'s control-arm event rate, which is
# the rate every absolute number on Step 3 is built from - the baseline risk,
# the threshold's conversion, and the "with intervention" row of the Summary of
# Findings. Pick the smallest offered unit at which that rate still rounds to a
# whole event, so the smaller of the two arm risks keeps a significant figure
# instead of collapsing to zero.
#
# Never smaller than the default: a rare outcome is not a reason to move from
# 1,000 to 100, and the reviewer's own choice is honoured by the caller (see
# the seeding observer in step3_grade.R), which only applies this while the
# unit is still the default.
step3_rare_per_seed <- function(event_rate_c, default = STEP3_PER_DEFAULT,
                                units = STEP3_PER_UNITS) {
  default <- step3_per_unit(default)
  if (is.null(event_rate_c) || length(event_rate_c) != 1L ||
      !is.numeric(event_rate_c) || !is.finite(event_rate_c) ||
      event_rate_c <= 0) {
    return(default)
  }
  candidates <- sort(units[units >= default])
  ok <- candidates[event_rate_c * candidates >= 1]
  if (!length(ok)) return(max(candidates))
  min(ok)
}

# A radioButtons() value arrives as a character. sof_table() wants a number,
# and validation is cheap enough to do at every boundary.
step3_per_unit <- function(x) {
  v <- suppressWarnings(as.integer(round(as.numeric(x))))
  if (length(v) != 1L || is.na(v) || !v %in% STEP3_PER_UNITS) {
    return(STEP3_PER_DEFAULT)
  }
  v
}

# per-1,000 -> the chosen unit, and back. Both are plain rescalings; they
# exist so no call site writes `* per / 1000` by hand and gets the direction
# wrong.
step3_to_per <- function(v_per1000, per) {
  per <- step3_per_unit(per)
  if (is.null(v_per1000) || length(v_per1000) != 1L ||
      !is.numeric(v_per1000) || !is.finite(v_per1000)) {
    return(NA_real_)
  }
  v_per1000 * per / 1000
}
step3_from_per <- function(v_per, per) {
  per <- step3_per_unit(per)
  if (is.null(v_per) || length(v_per) != 1L || !is.numeric(v_per) ||
      !is.finite(v_per)) {
    return(NA_real_)
  }
  v_per * 1000 / per
}

# Round a per-1,000 value so that it is a WHOLE NUMBER OF EVENTS in the
# chosen unit. "15.6 events per 100 patients" is not a thing a reviewer can
# read off a trial, and the box used to offer one decimal at per = 1,000 and
# would have offered two at per = 100.
#
# Note the cost, which is real: at per = 100 the grid is ten times coarser, so
# a control-group risk of 156 per 1,000 becomes 160 per 1,000 (16 per 100).
# shiny/SPEC.md states this rather than leaving a reviewer to discover it.
step3_quantise_per1000 <- function(v_per1000, per = STEP3_PER_DEFAULT) {
  per <- step3_per_unit(per)
  if (is.null(v_per1000) || length(v_per1000) != 1L ||
      !is.numeric(v_per1000) || !is.finite(v_per1000)) {
    return(NA_real_)
  }
  round(v_per1000 * per / 1000) * 1000 / per
}

# THE formatter. Every "per 1,000" string in Step 3 goes through it, so a
# reviewer who switches the unit does not find one box relabelled and three
# notes still claiming per 1,000.
step3_per_label <- function(v_per1000, per = STEP3_PER_DEFAULT,
                            digits = 0L) {
  per <- step3_per_unit(per)
  unit <- format(per, big.mark = ",", scientific = FALSE, trim = TRUE)
  v <- step3_to_per(v_per1000, per)
  if (is.na(v)) return(sprintf("not set (per %s)", unit))
  sprintf("%s per %s",
          formatC(v, format = "f", digits = digits, big.mark = ","),
          unit)
}

# Just the unit, for a widget label or the tail of a sentence.
step3_per_unit_label <- function(per = STEP3_PER_DEFAULT) {
  sprintf("per %s", format(step3_per_unit(per), big.mark = ",",
                           scientific = FALSE, trim = TRUE))
}

# --------------------------------------------------------------------------
# Indirectness: the worst-case fold, and when a rationale is owed
# --------------------------------------------------------------------------
# The overall Indirectness radio ships PRESELECTED to STEP3_INDIR_DEFAULT_LEVEL
# (step3_grade.R). Before that it shipped blank, and blank was the way a
# reviewer said "accept the fold of the four PICO answers" - so the rationale
# gate could key on "is anything selected at all?" and be right. Preselecting
# turns that blank into a real answer, and a gate that still asked "is anything
# selected?" would demand a written reason for a default nobody chose.
#
# So the gate has to compare the overall rating against the fold itself, which
# is what these two do. Pure, and therefore testable without a session: the
# server reactives are only the wiring that maps the four radios onto levels.
STEP3_INDIR_DEFAULT_LEVEL <- "not_serious"

# Severity order of the GRADE levels a fold can produce. Written out rather
# than derived from .grade_level_downgrade(), because this file is sourced
# before the vendored package and must not depend on it.
#
# The previous ordering vector spelled the levels "no" / "some_concerns" /
# "serious", which is the vocabulary 0.5.1 replaced. Every level the PICO
# answers actually produce ("not_serious" / "serious" / "very_serious") missed
# it, so a fold over four answers containing a "No" (very serious) returned
# NULL and the domain was reported as folding to "not serious".
STEP3_INDIR_LEVEL_SEVERITY <- c(
  not_serious       = 0L,
  serious           = 1L,
  very_serious      = 2L,
  extremely_serious = 3L
)

# The most severe of the levels the answered subdomains map to, or NULL when
# nothing recognisable was answered. Mirrors .indirectness_worst_case() in
# R/domain_indirectness.R, so the app can tell a restatement of the automatic
# judgment from a real override without a second grade_meta() call.
step3_indir_worst_case <- function(levels) {
  if (is.null(levels) || !length(levels)) return(NULL)
  levels <- as.character(levels)
  known  <- names(STEP3_INDIR_LEVEL_SEVERITY)
  levels <- levels[!is.na(levels) & levels %in% known]
  if (!length(levels)) return(NULL)
  unname(levels[which.max(STEP3_INDIR_LEVEL_SEVERITY[levels])])
}

# The pre-Fig-8-2 answers (pmatools' own "Is the evidence sufficiently
# direct?" scale) mapped onto the Fig 8-2 choice that rates the same level.
# Population / Intervention / Comparison follow the package's own route map
# (INDIRECTNESS_LEGACY_TO_PIC); Outcome has no such map in the package,
# because the legacy scale never said whether the outcome was a surrogate, so
# the app picks the surrogate choice of the same level, and "yes" the
# not-a-surrogate one. Level-preserving is the requirement; the route is a
# best guess the reviewer can see and change.
STEP3_INDIR_LEGACY_PIC <- c(
  yes          = "no_difference",
  probably_yes = "similar",
  probably_no  = "dissimilar",
  no           = "very_dissimilar"
)
#
# "probably_yes" on Outcome lands on "similar_definition", not on
# "surrogate_very_close" as it did before 3.8.0: a very close surrogate now
# needs a written reason (step3_indir_outcome_effective() below), so a
# restored answer put there would be rated down once until the reviewer wrote
# one - and the upgrade's one requirement is that it keeps the level.
STEP3_INDIR_LEGACY_OUTCOME <- c(
  yes          = "similar_definition",
  probably_yes = "similar_definition",
  probably_no  = "surrogate_close",
  no           = "surrogate_far"
)

# One remembered answer, upgraded if it is a legacy value on one of the four
# subdomain radios. Every other id, and every non-legacy value, passes
# through untouched.
step3_indir_upgrade_answer <- function(id, value) {
  if (is.null(value) || length(value) != 1L || is.na(value)) return(value)
  key <- as.character(value)
  if (identical(id, "indir_outcome")) {
    hit <- STEP3_INDIR_LEGACY_OUTCOME[key]
  } else if (id %in% c("indir_population", "indir_intervention",
                       "indir_comparator")) {
    hit <- STEP3_INDIR_LEGACY_PIC[key]
  } else {
    return(value)
  }
  if (is.na(hit)) value else unname(hit)
}

# TRUE when the overall rating on screen departs from the fold and therefore
# owes a written reason. An unanswered overall owes nothing, and neither does
# one that restates the fold - which is exactly the case the preselected
# default lands in while all four PICO answers are "Yes".
step3_indir_rationale_required <- function(overall, worst = NULL) {
  overall <- if (is.null(overall) || length(overall) != 1L || is.na(overall)) {
    ""
  } else {
    as.character(overall)
  }
  if (!nzchar(overall)) return(FALSE)
  auto <- if (is.null(worst) || length(worst) != 1L || is.na(worst) ||
              !nzchar(as.character(worst))) {
    STEP3_INDIR_DEFAULT_LEVEL
  } else {
    as.character(worst)
  }
  !identical(overall, auto)
}

# ----- A "very close" surrogate needs a written reason --------------------
# pmatools 0.9 aborts on an Outcome row answered "surrogate_very_close" with
# no `rationale` (R/domain_indirectness.R: Core GRADE gives no worked example
# of such a surrogate, only Fig 8-2's footnote). The app must never send that
# row, so until a reason is written it sends the strict alternative the
# package's error names - "surrogate_close", rate down once - and says so
# beside the radio. Choosing the stricter answer, not dropping the row, is
# deliberate: an unexplained "not rated down" is exactly what the gate exists
# to refuse.
STEP3_INDIR_VERY_CLOSE          <- "surrogate_very_close"
STEP3_INDIR_VERY_CLOSE_FALLBACK <- "surrogate_close"

# The Outcome answer actually sent, from the radio and its reason box.
# Returns list(judgment, rationale, fell_back): `rationale` is the trimmed
# reason for a very close surrogate and NA otherwise (a reason typed and then
# hidden by changing the answer is not sent), and `fell_back` is TRUE when
# "very close" was chosen without one. Every other answer passes through.
step3_indir_outcome_effective <- function(answer, rationale = NULL) {
  reason <- if (is.null(rationale) || length(rationale) != 1L ||
                is.na(rationale)) {
    ""
  } else {
    trimws(as.character(rationale))
  }
  is_very_close <- length(answer) == 1L && !is.na(answer) &&
    identical(as.character(answer), STEP3_INDIR_VERY_CLOSE)
  if (!is_very_close) {
    return(list(judgment = answer, rationale = NA_character_,
                fell_back = FALSE))
  }
  if (!nzchar(reason)) {
    return(list(judgment = STEP3_INDIR_VERY_CLOSE_FALLBACK,
                rationale = NA_character_, fell_back = TRUE))
  }
  list(judgment = STEP3_INDIR_VERY_CLOSE, rationale = reason,
       fell_back = FALSE)
}

# ----- Core GRADE's own worked examples, per Fig 8-2 answer ---------------
# One collapsed block under each of the four questions, built from
# EDU_COPY$domains$indirectness$examples (R/educational_copy.R holds the
# words and says where they come from). `element` is "population",
# "intervention", "comparison" or "outcome". An answer Core GRADE gives no
# example for says so rather than being left out, because the absence is
# itself what the reviewer needs to know - for "very close" it is the reason
# the reason box exists.
step3_indir_examples_details <- function(element,
                                         copy = EDU_COPY$domains$indirectness$examples) {
  entries <- copy[[element]]
  if (is.null(entries)) return(NULL)
  entry_block <- function(entry) {
    body <- if (length(entry$items)) {
      htmltools::tags$ul(lapply(entry$items, htmltools::tags$li))
    } else {
      htmltools::p(htmltools::em(copy$none))
    }
    htmltools::tagList(
      htmltools::p(htmltools::strong(entry$heading),
                   style = "margin: 0.5rem 0 0.15rem;"),
      body,
      if (!is.null(entry$note)) htmltools::p(entry$note)
    )
  }
  extra <- if (identical(element, "outcome")) {
    htmltools::tagList(
      htmltools::p(htmltools::strong(copy$outcome_table2_heading),
                   style = "margin: 0.5rem 0 0.15rem;"),
      htmltools::tags$ul(lapply(copy$outcome_table2, htmltools::tags$li)),
      htmltools::p(copy$outcome_surrogate_test)
    )
  }
  htmltools::tags$details(
    class = "pma-edit-details",
    htmltools::tags$summary(class = "pma-edit-summary", copy$title),
    htmltools::div(
      class = "pma-edit-body",
      lapply(entries, entry_block),
      extra,
      htmltools::p(class = "pma-card-subtitle", copy$source)
    )
  )
}

# --------------------------------------------------------------------------
# Publication bias: which Fig 9-1 node is being asked
# --------------------------------------------------------------------------
# DERIVED from the answers, never stored as a free-running cursor. Changing an
# earlier answer therefore re-derives everything downstream instead of leaving
# the wizard parked on a node the algorithm no longer reaches.
#
# The chain below is assess_pubias()'s own evaluation order
# (R/domain_pubias.R). Core GRADE Guide Fig 9-1 (formerly Core GRADE 4 Fig 5)
# opens with "Did the studies show an important effect?", which pmatools
# computes from the pooled estimate and the threshold and never asks here:
# `important_effect` carries that computed answer in, and "no" ends the chart
# before the first question. Then Q1, terminal on "yes"; then the pmatools
# registry-coverage input, terminal only on "yes" (which short-circuits the
# package); then Fig 5's Q2 feasibility gate, which is computed and never asked
# (the study count, or a rare-event analysis - see
# step3_pubias_statistical()); then Q3 or Q4.
#
# `reopen` is a breadcrumb click. It wins over the derivation, and only for a
# node that is actually reachable - so re-opening Q1 and answering "yes" does
# not strand the reviewer on a Q3 that no longer exists.
STEP3_PUBIAS_NODES <- c("q1", "extra", "q3", "q4", "result")

# A radio is "answered" when it carries a non-empty value, so every node's
# widget starts with NOTHING selected and no answer can be confused with an
# unreached node.
#
# The visual-override select still needs an explicit "I looked and I accept the
# test" VALUE, because on that node the honest answer "leave it to Egger"
# would otherwise be a blank. The registry question no longer needs one: it
# used to offer a third "leave it to the Figure 5 nodes" option alongside a
# "no" that forced rate-down 1 on its own, and 0.5.1 made "no" mean exactly
# what deferring meant - carry on down the chart.
STEP3_PUBIAS_USE_EGGER <- "egger"

.pubias_answered <- function(v) {
  !is.null(v) && length(v) == 1L && !is.na(v) && nzchar(as.character(v))
}
.pubias_chr <- function(v) {
  if (!.pubias_answered(v)) "" else as.character(v)[1]
}

# Egger's verdict as the answer the Q3 node would have carried, so the chart
# can be lit from it. NA is what an infeasible or failed test reports, and it
# has to read as "no answer" rather than as FALSE - a test that could not run
# is not a symmetric funnel.
.pubias_egger_answer <- function(egger_asymmetric) {
  if (is.null(egger_asymmetric) || length(egger_asymmetric) != 1L ||
      !is.logical(egger_asymmetric) || is.na(egger_asymmetric)) {
    return("")
  }
  if (isTRUE(egger_asymmetric)) "yes" else "no"
}

step3_pubias_node <- function(small_industry = NULL,
                              registry_complete = NULL,
                              funnel_asymmetry = NULL,
                              unpublished = NULL,
                              k = 0L,
                              reopen = NULL,
                              rare_flow = FALSE,
                              important_effect = "yes") {
  # Q0 answered no: nothing is asked, the chart has already concluded.
  if (identical(.pubias_chr(important_effect), "no")) return("result")
  path <- step3_pubias_reachable(small_industry, registry_complete, k,
                                 rare_flow = rare_flow)
  if (!is.null(reopen) && length(reopen) == 1L && !is.na(reopen) &&
      as.character(reopen) %in% path) {
    return(as.character(reopen))
  }

  if (!.pubias_answered(small_industry)) return("q1")
  # Fig 5 node 1 is terminal on "yes": nothing after it can undo the concern.
  if (identical(.pubias_chr(small_industry), "yes")) return("result")

  if (!.pubias_answered(registry_complete)) return("extra")
  # Terminal on "yes" only, which is what short-circuits assess_pubias(). "no"
  # decides nothing by itself and falls through to the Figure 5 nodes.
  if (identical(.pubias_chr(registry_complete), "yes")) return("result")

  # Q2 is not a question - k and the sparsity of the data decide it. See
  # step3_pubias_k_line().
  if (isTRUE(step3_pubias_statistical(k, rare_flow))) {
    if (!.pubias_answered(funnel_asymmetry)) return("q3")
  } else {
    if (!.pubias_answered(unpublished)) return("q4")
  }
  "result"
}

# Q0, computed. The answer assess_pubias() recorded as the `important_effect`
# fact of the last rating, and the line printed under the chart. Before any
# rating exists - or when the rating predates the node - the answer is "yes",
# which is what assess_pubias() itself assumes when it cannot tell, so the
# wizard never hides a question the rating will go on to use.
#
# Reads the rated object's `domain_facts` list directly rather than calling
# domain_facts(): this file is pure and takes no dependency on that accessor.
#
# Under the pmatools 0.5.x rule set the node is not asked at all (Core GRADE 4
# Fig 5 does not have it), and the answer is "not_asked" whether or not a
# rating exists yet: saying "assumed yes" there would claim a node the rating
# will never evaluate. The fact's own "not asked" value is checked BEFORE the
# leading-"no" test below, which it would otherwise satisfy.
step3_pubias_important_effect <- function(grade = NULL,
                                          rule_set = STEP3_RULE_SET_DEFAULT) {
  facts <- tryCatch(grade$domain_facts[["Publication bias"]],
                    error = function(e) NULL)
  value <- if (is.data.frame(facts)) {
    facts$value[facts$key == "important_effect"]
  } else character(0)
  is_not_asked_fact <- length(value) == 1L && !is.na(value) &&
    startsWith(value, "not asked")
  if (step3_rule_set_is_legacy(rule_set) || is_not_asked_fact) {
    return(list(answer = "not_asked", line = paste0(
      "Important effect: not asked - the BMJ 2025 Core GRADE series rule set ",
      "(pmatools 0.5.x) has no such node, so the chart starts at the next ",
      "question")))
  }
  if (length(value) != 1L || is.na(value) || !nzchar(value)) {
    return(list(answer = "yes", line = paste0(
      "Important effect: assumed yes until the outcome is rated (computed ",
      "from the pooled estimate and the threshold)")))
  }
  answer <- if (startsWith(value, "no")) "no" else "yes"
  list(answer = answer, line = paste0("Important effect: ", value))
}

# Q2, computed. k >= 10 routes to the statistical branch, below it to the
# registry question. Same rule as assess_pubias(). Every k gate in the app
# (the wizard, Egger, trim-and-fill, the missing-results forest, the
# evidence tiles) reads this one constant.
STEP3_PUBIAS_MIN_K <- 10L
#
# `rare_flow` is the SECOND way the answer can be "not feasible", and it is
# the same answer rather than a new one. Fig 5's Q2 asks whether a statistical
# analysis is feasible; k < 10 is the usual reason it is not, and sparse binary
# data is the other - Egger's regression of the effect on its standard error
# couples the two through the cell counts and acquires a false-positive rate
# that has nothing to do with publication bias. So a rare-event analysis takes
# the branch the figure already draws for "Egger is not available to you",
# whatever k is. NO NODE IS ADDED to Fig 5 (shiny/SPEC.md 3.4.14).
step3_pubias_statistical <- function(k, rare_flow = FALSE) {
  if (isTRUE(rare_flow)) return(FALSE)
  k <- suppressWarnings(as.numeric(k))
  if (length(k) != 1L || is.na(k)) return(FALSE)
  k >= STEP3_PUBIAS_MIN_K
}

# The one-line automatic step the breadcrumb shows in place of a Q2 screen.
# Names the step rather than numbering it: the wizard prints no question
# numbers, because the chart beside it puts a pmatools node between Fig 5's
# Q1 and Q2 and the numbering matched neither.
#
# The rare-event line names k as well as the reason, because a reviewer looking
# at 14 studies and a registry question needs to see that the study count was
# not what decided it.
step3_pubias_k_line <- function(k, rare_flow = FALSE) {
  k <- suppressWarnings(as.numeric(k))
  if (length(k) != 1L || is.na(k)) k <- 0
  if (step3_pubias_statistical(k, rare_flow)) {
    sprintf("Statistical analysis feasible - k = %g >= 10, funnel / Egger", k)
  } else if (isTRUE(rare_flow)) {
    sprintf(paste0("Statistical analysis not feasible - rare-event analysis ",
                   "(k = %g); Egger's test loses validity on sparse binary ",
                   "data, so Figure 9-1's registry route is taken"), k)
  } else {
    sprintf("Statistical analysis not feasible - k = %g < 10, registry route",
            k)
  }
}

# "Question 2 of 3" for the node now on screen, or NULL for anything that is
# not a question (the terminal "result", or a node the current answers have
# taken off the path).
#
# The TOTAL is only printed once the answers settle the route, i.e. once
# "result" has joined the reachable path. Before that the reviewer's own next
# answer decides whether two more questions follow - Q1 = "yes" ends the wizard
# after one - so a total taken from the path so far would always equal the
# current index and would tell every reviewer they were on the last question.
step3_pubias_question_line <- function(node, path) {
  if (is.null(node) || length(node) != 1L || is.na(node)) return(NULL)
  questions <- setdiff(as.character(path), "result")
  at <- match(as.character(node), questions)
  if (is.na(at)) return(NULL)
  if (!"result" %in% as.character(path)) return(sprintf("Question %d", at))
  sprintf("Question %d of %d", at, length(questions))
}

# The nodes the CURRENT answers put on the path, in wizard order. Drives the
# breadcrumb (which links only the answered ones) and gates `reopen`, so a
# breadcrumb click can never strand the reviewer on a node the algorithm no
# longer reaches.
step3_pubias_reachable <- function(small_industry = NULL,
                                   registry_complete = NULL,
                                   k = 0L,
                                   rare_flow = FALSE,
                                   important_effect = "yes") {
  if (identical(.pubias_chr(important_effect), "no")) return("result")
  out <- "q1"
  if (!.pubias_answered(small_industry)) return(out)
  if (identical(.pubias_chr(small_industry), "yes")) return(c(out, "result"))
  out <- c(out, "extra")
  if (!.pubias_answered(registry_complete)) return(out)
  if (identical(.pubias_chr(registry_complete), "yes")) {
    return(c(out, "result"))
  }
  c(out, if (step3_pubias_statistical(k, rare_flow)) "q3" else "q4", "result")
}

# The figure ids the answers so far have LIT, for the chart that sits above the
# wizard (inst/figures/pubias.svg, ids catalogued as .PUBIAS_FIG5_NODE_IDS in
# R/domain_pubias.R).
#
# Why this is not pma_flow_path_ids(): that reads the `flow_path` fact, which
# does not exist until grade_meta() has RATED the domain. The chart's job here
# is the opposite one - it is a progress indicator shown from the first node,
# so it has to light up from the answers alone, before any rating exists.
#
# Two vocabularies meet here. The wizard's node keys (q1 / extra / q3 / q4 /
# result) are not the figure's ids, and the mapping is not one-to-one: `extra`
# is the pmatools registry node, and the k gate is the figure's q2, which the
# wizard never asks. Hence a pure function with tests rather than inline logic.
#
# Nothing the reviewer answers is lit until it is answered: an unlit question
# says "you have not started". The entry node, Q0 ("Did the studies show an
# important effect?"), is the exception because nobody answers it - it is
# computed, like Q2 - so it and its edge are lit from the start, and on "no"
# the chart is lit to its leaf before any question is asked.
#
# STEP3_PUBIAS_USE_EGGER is an answer, not a blank: it says "I looked, and I
# accept the automated test". It used to stop the trail at pma-pubias-node-q3
# because this function had no p value, so a reviewer who accepted Egger saw a
# chart that looked unfinished for the rest of the assessment.
# `egger_asymmetric` is that p value's verdict, passed in by the caller (the
# reactive that runs metabias() for the callout) rather than computed here -
# the function stays pure and side-effect free, which is what makes it
# unit-testable. NULL or NA still stops at the node, because then the leaf
# genuinely is not decided.
step3_pubias_flow_ids <- function(small_industry = NULL,
                                  registry_complete = NULL,
                                  funnel_asymmetry = NULL,
                                  unpublished = NULL,
                                  k = 0L,
                                  egger_asymmetric = NULL,
                                  rare_flow = FALSE,
                                  important_effect = "yes") {
  if (identical(.pubias_chr(important_effect), "no")) {
    return(c("pma-pubias-node-q0", "pma-pubias-edge-q0-no",
             "pma-pubias-leaf-nodown-q0"))
  }
  # Not asked (the 0.5.x rule set): nothing of Q0 is lit, and the route starts
  # at the first question, exactly as assess_pubias() records it.
  ids <- if (identical(.pubias_chr(important_effect), "not_asked")) {
    character(0)
  } else {
    c("pma-pubias-node-q0", "pma-pubias-edge-q0-yes")
  }
  if (!.pubias_answered(small_industry)) return(ids)

  ids <- c(ids, "pma-pubias-node-q1")
  if (identical(.pubias_chr(small_industry), "yes")) {
    return(c(ids, "pma-pubias-edge-q1-yes", "pma-pubias-leaf-down1-q1"))
  }
  ids <- c(ids, "pma-pubias-edge-q1-no", "pma-pubias-node-registry")

  if (!.pubias_answered(registry_complete)) return(ids)
  registry <- .pubias_chr(registry_complete)
  if (identical(registry, "yes")) {
    return(c(ids, "pma-pubias-edge-registry-yes",
             "pma-pubias-leaf-nodown-registry"))
  }
  # "no" carries on down the chart. The Q2 gate below it is computed rather
  # than asked, so lighting its node AND the edge out of it is the only way
  # the reviewer sees which branch was chosen for them - by the study count,
  # or, on a rare-event analysis, by the sparsity of the data.
  ids <- c(ids, "pma-pubias-edge-registry-no", "pma-pubias-node-q2")
  if (step3_pubias_statistical(k, rare_flow)) {
    ids <- c(ids, "pma-pubias-edge-q2-yes", "pma-pubias-node-q3")
    asymmetry <- .pubias_chr(funnel_asymmetry)
    if (identical(asymmetry, STEP3_PUBIAS_USE_EGGER)) {
      asymmetry <- .pubias_egger_answer(egger_asymmetric)
    }
    if (identical(asymmetry, "yes")) {
      return(c(ids, "pma-pubias-edge-q3-yes", "pma-pubias-leaf-down1-q3"))
    }
    if (identical(asymmetry, "no")) {
      return(c(ids, "pma-pubias-edge-q3-no", "pma-pubias-leaf-nodown-q3"))
    }
    return(ids)
  }

  ids <- c(ids, "pma-pubias-edge-q2-no", "pma-pubias-node-q4")
  documented <- .pubias_chr(unpublished)
  if (identical(documented, "yes")) {
    return(c(ids, "pma-pubias-edge-q4-yes", "pma-pubias-leaf-down1-q4"))
  }
  if (identical(documented, "no")) {
    return(c(ids, "pma-pubias-edge-q4-no", "pma-pubias-leaf-nodown-q4"))
  }
  ids
}

# ----- The rule set (pmatools 0.8) ----------------------------------------
#
# Which rules grade_meta() rates under: the Core GRADE Guide (default), or the
# BMJ 2025 Core GRADE series rules pmatools 0.5.x applied, kept so a review
# rated with 0.5.x can be re-run as it was. Review-wide, like the "some
# concerns" fold - it is a property of the review, not of one outcome - so it
# is mirrored in state$rule_set and not registered per outcome in
# R/outcome_provenance.R.
#
# The ids are grade_meta()'s own rule_set values, spelled out here rather than
# read off the staged package so this file stays loadable without it.
STEP3_RULE_SET_DEFAULT <- "core_grade_guide"
STEP3_RULE_SET_LEGACY  <- "core_grade_bmj_2025"
STEP3_RULE_SET_CHOICES <- c(
  "Core GRADE Guide (current)"                  = STEP3_RULE_SET_DEFAULT,
  "BMJ 2025 Core GRADE series (pmatools 0.5.x)" = STEP3_RULE_SET_LEGACY
)

# A selectInput value, or the default for anything it cannot be.
step3_rule_set_value <- function(value) {
  if (is.null(value) || length(value) != 1L || is.na(value) ||
      !value %in% STEP3_RULE_SET_CHOICES) {
    return(STEP3_RULE_SET_DEFAULT)
  }
  as.character(value)
}

step3_rule_set_is_legacy <- function(rule_set) {
  identical(step3_rule_set_value(rule_set), STEP3_RULE_SET_LEGACY)
}

# The "some concerns" fold a rule set implies, which the Risk of Bias radio is
# moved to when the reviewer picks that rule set. The reviewer can still move
# the radio afterwards; the rule set only chooses where it starts.
step3_rule_set_some_concerns <- function(rule_set) {
  if (step3_rule_set_is_legacy(rule_set)) "high" else "low"
}

# The Configuration tab's Rule set section. Static (built by step3_ui(), not
# a renderUI), because the choice is review-wide and must survive the
# per-outcome rebuild of output$threshold_panel; `selected` is seeded from
# state$rule_set for the same reason the "some concerns" radio is.
step3_rule_set_block <- function(selected = STEP3_RULE_SET_DEFAULT) {
  .config_section(
    "Rule set",
    shiny::selectInput("rule_set", "Rate certainty with",
                       choices  = STEP3_RULE_SET_CHOICES,
                       selected = step3_rule_set_value(selected),
                       width    = "100%"),
    .config_note(
      "Keep the Core GRADE Guide unless you are re-running a review that ",
      "was rated with pmatools 0.5.x. The BMJ 2025 rules change three things: ",
      "risk of bias adds the 0.5.x direction-of-bias check (beyond Core ",
      "GRADE), studies rated 'some concerns' count as high risk of bias ",
      "(changeable on the Risk of Bias tab), and publication bias does not ",
      "ask whether the studies showed an important effect. Indirectness, ",
      "inconsistency and imprecision rate the same under both. The ",
      "flowcharts stay the Core GRADE Guide's figures.")
  )
}

# Map a suggest_threshold() return onto the two threshold reactiveVals used by
# the Configuration tab.
#
# pmatools >= 0.5 leads with the ABSOLUTE candidate for binary ratio measures
# (OR/RR/HR): the top level is threshold_user 0.05 / threshold_scale "ard", and
# the ratio-scale value (e.g. 1.25 for OR) sits in $threshold_ratio. Other
# measures return a flat list whose $threshold_scale is "ratio" (RoM), "ard"
# (ARD) or "te_scale" (SMD, MD); unsupported measures return NULL.
#
# Returns list(relative =, absolute1000 =): `relative` feeds threshold_state()
# (the ratio / te-scale input) and `absolute1000` feeds threshold_abs_state()
# (events per 1,000). Either element is NA when the object offers no candidate
# on that scale.
step3_threshold_suggestions <- function(s) {
  out <- list(relative = NA_real_, absolute1000 = NA_real_)
  if (!is.list(s)) return(out)

  .candidate <- function(cand) {
    if (!is.list(cand)) return(NULL)
    v <- cand$threshold_user
    if (is.null(v) || length(v) != 1L || !is.numeric(v) ||
        !is.finite(v) || v <= 0) {
      return(NULL)
    }
    list(value = v, scale = cand$threshold_scale %||% "")
  }

  cands <- list(.candidate(s),
                .candidate(s$threshold_absolute),
                .candidate(s$threshold_ratio))
  for (cand in cands) {
    if (is.null(cand)) next
    if (identical(cand$scale, "ard")) {
      if (is.na(out$absolute1000)) out$absolute1000 <- 1000 * cand$value
    } else if (is.na(out$relative)) {
      out$relative <- cand$value
    }
  }
  out
}

# Should the on-screen widget be re-pushed from its reactiveVal, and to what?
#
# BUG FIX: the Configuration boxes could show the PREVIOUS outcome's number
# while the app rated against the current one. output$threshold_panel seeds
# every widget from its reactiveVal under isolate(), but app.R's provenance
# guard resets those reactiveVals AFTER the panel has already flushed - that
# observer is created later than step3_server's outputs, so it runs later in
# the same flush. The re-created widget therefore carries the old value, and
# Shiny's client suppresses the re-send of a value the server already holds,
# so no input event ever corrects it. Confirmed by instrumenting both sides:
# after switching the event column the box read 74.3 per 1,000 while
# threshold_baseline_state() held 127.0, and the rating used 127.0. A reviewer
# reading a baseline risk off the screen and accepting it was accepting a
# number the app was not using.
#
# The caller keys the observer on the reactiveVal, NOT on the input, which is
# what makes the two guards below safe: emptying a box does not change the
# state, so a cleared field is never refilled behind the reviewer's back.
#
# Returns the value to push, or NULL to leave the widget alone.
step3_widget_sync_value <- function(state_value, input_value,
                                    tolerance = 1e-8) {
  if (is.null(state_value) || length(state_value) != 1L ||
      !is.numeric(state_value) || !is.finite(state_value)) {
    # An unseeded (NA) state is not a correction to make. The panel falls back
    # to the pooled control-group risk / the suggestion on purpose while the
    # seeding observers catch up (their order is not guaranteed), so pushing
    # NA here would blank a box that is showing the right number.
    return(NULL)
  }
  if (!is.null(input_value) && length(input_value) == 1L &&
      is.numeric(input_value) && !is.na(input_value) &&
      isTRUE(all.equal(as.numeric(input_value), as.numeric(state_value),
                       tolerance = tolerance))) {
    # Already agrees - normally because the reviewer has just typed it.
    # Re-pushing an identical value would move the caret to the end of the box
    # while they are still editing it.
    return(NULL)
  }
  as.numeric(state_value)
}

# Does this analysis have an absolute (event-rate) scale at all?
#
# BUG FIX: the Configuration panel used to branch on `sm %in% c("OR", "RR")`,
# so a binary outcome analysed as ARD, RD or HR fell through to the
# continuous branch and lost the absolute-scale interface entirely - even
# though its control-arm event data is exactly what that interface needs.
# The question is about the outcome, not about the summary measure, so the
# class of the meta object decides: metabin always carries event.c / n.c,
# metacont never does. `outcome_type` (the Step 2 radio, mirrored into
# input$outcome_type) is only the fallback for the pre-analysis state.
step3_is_binary_outcome <- function(obj, outcome_type = NULL) {
  if (!is.null(obj)) {
    if (inherits(obj, "metabin")) return(TRUE)
    if (inherits(obj, "metacont")) return(FALSE)
    # Rare-event engines return objects that are not metabin but still carry
    # arm-level counts; those are binary too.
    if (!is.null(obj$event.c) && !is.null(obj$n.c) &&
        length(obj$event.c) > 0 && length(obj$n.c) > 0) {
      return(TRUE)
    }
  }
  identical(outcome_type, "binary")
}

# Pooled control-group risk, with the fallback made visible.
#
# The number the reviewer sees is a meta::metaprop random-effects pooled
# proportion (GLMM, logit link, back-transformed) via the vendored
# .compute_control_risk(). That function falls back to the crude
# sum(event.c) / sum(n.c) with a warning when the GLMM fails; the warning is
# captured here rather than swallowed, so the UI can say which of the two it
# is actually showing. A crude ratio must never be presented as pooled.
#
# Up to pmatools 0.5.0 the input had to be sanitised to complete
# (event.c, n.c) pairs before calling in, because .compute_control_risk()
# dropped NA events but not the matching denominators and metaprop() then
# errored on every such dataset. pmatools 0.5.1 filters both vectors on one
# complete-case predicate, so the meta object is now passed through untouched.
# `keep` survives only to report how many studies the estimate rests on.
#
# Known limitation, stated not fixed: .compute_control_risk() returns a bare
# scalar and discards metaprop's confidence interval, so the uncertainty in
# the pooled control risk cannot be shown alongside it.
step3_control_risk <- function(meta_obj) {
  out <- list(value = NA_real_, method = "none", crude = NA_real_,
              k_used = 0L, k_dropped = 0L)
  if (is.null(meta_obj)) return(out)
  ec <- meta_obj$event.c
  nc <- meta_obj$n.c
  if (is.null(ec) || is.null(nc) || length(ec) != length(nc) ||
      length(nc) == 0) {
    return(out)
  }
  keep <- !is.na(ec) & !is.na(nc) & nc > 0
  if (!any(keep)) return(out)
  out$k_used    <- sum(keep)
  out$k_dropped <- sum(!keep)
  crude <- .compute_control_risk(meta_obj, method = "simple")
  out$crude <- if (is.null(crude)) NA_real_ else crude

  fell_back <- FALSE
  val <- withCallingHandlers(
    tryCatch(.compute_control_risk(meta_obj, method = "metaprop"),
             error = function(e) NULL),
    warning = function(w) {
      if (grepl("metaprop", conditionMessage(w), fixed = TRUE)) {
        fell_back <<- TRUE
      }
      invokeRestart("muffleWarning")
    }
  )
  if (is.null(val) || length(val) != 1L || !is.finite(val) ||
      val <= 0 || val >= 1) {
    return(out)
  }
  out$value  <- val
  out$method <- if (fell_back) "simple_fallback" else "metaprop"
  out
}

# Event rate <-> ratio at a fixed control-group risk. Kept at file scope
# because the equivalence table, the directed conversion and the notes all
# need the same two maps; OR works on the odds, everything else on the risk.
step3_ratio_from_p1 <- function(sm, p0, p1) {
  if (identical(sm, "OR")) (p1 / (1 - p1)) / (p0 / (1 - p0)) else p1 / p0
}
step3_p1_from_ratio <- function(sm, p0, ratio) {
  if (identical(sm, "OR")) {
    odds <- (p0 / (1 - p0)) * ratio
    odds / (1 + odds)
  } else {
    p0 * ratio
  }
}

# Both directions of the absolute threshold, plus the mirror of the increase
# side.
#
# The rating algorithm works on the log scale with a symmetric
# +/- threshold_internal, so whichever ratio it is given, the opposite side
# it applies is that ratio inverted. Inverting the increase-side ratio T does
# NOT give the ratio implied by p0 - ard: e.g. RR with p0 = 0.18 and
# ard = 0.05 gives T = 0.23 / 0.18 = 1.278 on the increase side, whose mirror
# 1 / 1.278 = 0.782 implies p1 = 0.141, an absolute difference of -0.039
# rather than -0.050. The gap is larger for OR. `mirror_*` below is that
# mirror of the increase side; step3_directed_threshold() decides which of
# the two sides the app makes exact.
#
# Returns NULL unless p0 and the threshold are usable. `down_ok` is FALSE
# when p0 - ard would leave the (0, 1) interval, in which case only the
# increase side and the mirror are meaningful.
step3_ard_equivalence <- function(sm, abs1000, base1000) {
  if (is.null(abs1000) || is.null(base1000)) return(NULL)
  if (length(abs1000) != 1L || length(base1000) != 1L) return(NULL)
  if (is.na(abs1000) || is.na(base1000)) return(NULL)
  if (!is.finite(abs1000) || !is.finite(base1000)) return(NULL)
  p0  <- base1000 / 1000
  ard <- abs1000 / 1000
  if (p0 <= 0 || p0 >= 1 || ard <= 0) return(NULL)
  p1_up <- p0 + ard
  if (p1_up >= 1) return(NULL)
  p1_dn <- p0 - ard

  .ratio  <- function(p1)    step3_ratio_from_p1(sm, p0, p1)
  # Invert a ratio back to an event rate at the same p0 (the side the
  # algorithm mirrors).
  .invert <- function(ratio) step3_p1_from_ratio(sm, p0, ratio)

  ratio_up     <- .ratio(p1_up)
  mirror_ratio <- 1 / ratio_up
  mirror_p1    <- .invert(mirror_ratio)

  list(
    sm            = sm,
    p0            = p0,
    ard           = ard,
    p1_up         = p1_up,
    ratio_up      = ratio_up,
    down_ok       = p1_dn > 0,
    p1_dn         = p1_dn,
    ratio_dn      = if (p1_dn > 0) .ratio(p1_dn) else NA_real_,
    mirror_ratio  = mirror_ratio,
    mirror_p1     = mirror_p1,
    mirror_ard    = mirror_p1 - p0,
    # RR / OR equivalents of the increase side, shown side by side so the
    # reader can see how much the choice of summary measure matters.
    rr_up         = p1_up / p0,
    or_up         = (p1_up / (1 - p1_up)) / (p0 / (1 - p0))
  )
}

# --------------------------------------------------------------------------
# The four clinical questions
# --------------------------------------------------------------------------
# Core GRADE 2 rates certainty IN A CLAIM. Until 0.5.1 the app asked one claim
# of every analysis - is the effect clinically important? - and a review asking
# about superiority, equivalence or non-inferiority had no way to say so. The
# vocabulary is PMA_CLINICAL_QUESTIONS (R/ui_helpers.R); what is here is the
# translation, in both directions, and the copy policy that follows from it.
#
# Nothing below is a new methodological rule. Each question picks existing
# grade_meta() arguments:
#
#   question               threshold_type  rating_target             sides
#   superiority            "null"          NULL (Fig 2 derives it)   both
#   important_superiority  "mid"           NULL (Fig 2 derives it)   both
#   equivalence            "mid"           "little_to_no_difference" both
#   non_inferiority        "mid"           "little_to_no_difference" worse_only
#
# plus `plain_language_frame`, which is presentation only, and
# `rating_target_rationale`, which the package makes mandatory whenever the
# target is pinned. `important_superiority` is the default and reproduces the
# pre-0.5.1 rating byte for byte.
#
# EVERY FUNCTION HERE IS PURE, like everything else in this file: the question
# comes in as a string, the copy comes out as strings. The reactiveVal that
# holds the reviewer's answer, the radio that sets it, the reseed observer and
# the Next gate are R/step3_grade.R's, and they call into these -
# pma_question_gate_copy() for what the gate says when the threshold is
# missing, pma_question_beyond_margin_copy() for the amber banner. Those two
# are here rather than inline in the server body for one reason: they are the
# strings the "no MID on screen" audit has to be able to see without starting
# a session (test-step3-threshold.R).
#
# THE ADMISSION RULE for this block: a function belongs here when it maps
# BETWEEN the question and something the package or the screen already
# understands - arguments, a heading, a label, a note. A function that reads a
# rated object to build a SUMMARY OF FINDINGS sentence does not; that is
# pma_question_note() in R/sof_display.R, beside the rare-event alert it sits
# next to on the page.

# The five grade_meta() arguments each question picks. Always five names, with
# NULL where the question does not set one, so a caller can c() the result into
# an argument list without branching on the question - which is the whole point
# of having it: grade_obj() in R/step3_grade.R must not grow a four-way `if`
# over something the mapping table already answers.
pma_question_grade_args <- function(question) {
  question <- pma_clinical_question(question)
  pinned   <- question %in% c("equivalence", "non_inferiority")
  list(
    threshold_type = if (identical(question, "superiority")) "null" else "mid",
    rating_target  = if (pinned) "little_to_no_difference" else NULL,
    rating_target_rationale = if (pinned) {
      unname(PMA_QUESTION_RATIONALE[[question]])
    } else {
      NULL
    },
    threshold_sides = if (identical(question, "non_inferiority")) {
      "worse_only"
    } else {
      "both"
    },
    plain_language_frame = if (pinned) question else NULL
  )
}

# One of PMA_CLINICAL_QUESTIONS, or the default. Anything unrecognised - NULL
# before the radio has rendered, a stale value restored from an outcome banked
# by an older build - resolves to the default rather than aborting, because
# the default is the pre-0.5.1 behaviour and falling back to it is the only
# answer that cannot silently change a rating.
pma_clinical_question <- function(question) {
  q <- as.character(question)
  if (length(q) != 1L || is.na(q) || !q %in% PMA_CLINICAL_QUESTIONS) {
    return(PMA_CLINICAL_QUESTION_DEFAULT)
  }
  q
}

# The inverse: which question did this rated object answer?
#
# Read in this order, and the order is load-bearing:
#
#   1. threshold_sides == "worse_only" is non-inferiority and nothing else.
#      It is the only question that asks a one-sided threshold question, so it
#      identifies itself without help.
#   2. plain_language_frame names the family the Summary of Findings sentence
#      was drawn from, and the two margin questions are the only things that
#      set it.
#   3. threshold_type == "null" is superiority: the rating was against the null.
#   4. rating_target == "non_null_effect", auto-derived, is the same fact
#      recovered from the other side, for an object that carries no
#      threshold_type at all.
#   5. everything else is the default, which is what a pre-0.5.1 object is.
#
# rating_target is deliberately NOT read as evidence of EQUIVALENCE, and that
# is the one judgment in this function. A pinned "little_to_no_difference" with
# threshold_type = "mid" is exactly what an equivalence question looks like -
# and also exactly what a legitimate pre-0.5.1 manual override looks like.
# Inferring equivalence from it would reinterpret somebody's override as a
# question they never asked, and reword their Summary of Findings sentence to
# match. plain_language_frame exists so that the two can be told apart.
pma_question_of <- function(g) {
  if (is.null(g) || !is.list(g)) return(PMA_CLINICAL_QUESTION_DEFAULT)

  .one <- function(x) {
    x <- as.character(x)
    if (length(x) != 1L || is.na(x)) NULL else x
  }

  if (identical(.one(g$threshold_sides), "worse_only")) return("non_inferiority")

  frame <- .one(g$plain_language_frame)
  if (identical(frame, "non_inferiority")) return("non_inferiority")
  if (identical(frame, "equivalence"))     return("equivalence")

  if (identical(.one(g$threshold_type), "null")) return("superiority")
  if (is.null(.one(g$threshold_type)) &&
      identical(.one(g$rating_target), "non_null_effect") &&
      isTRUE(g$rating_target_auto)) {
    return("superiority")
  }

  PMA_CLINICAL_QUESTION_DEFAULT
}

# The rationale the two margin questions hand to grade_meta(). A CONSTANT, and
# that is the decision rather than an economy.
#
# The package makes rating_target_rationale mandatory because pinning the
# target overrides the Core GRADE 2 Fig 2 derivation, and an override wants a
# written reason (.check_override_rationale(), R/domain_row.R). But the
# reviewer here is not overruling a derivation on a hunch: they are answering a
# DIFFERENT QUESTION, and the reason is the same every time - Fig 2 derives its
# target from the point estimate, which is a reading of these data, and an
# equivalence or non-inferiority claim is fixed in the protocol before any data
# are read. Asking a reviewer to retype that per outcome does not make the
# record more auditable; it trains them to type anything, and then the one
# rationale that should have been specific is "n/a" too.
#
# NA_character_ for the two questions that pin nothing, so a lookup by question
# can never yield a rationale for a rating that was not overridden.
#
# NO APOSTROPHES. These strings are written out as string literals in the
# exported bundle's analysis.R, where an apostrophe inside a single-quoted
# argument is a syntax error rather than a typo.
PMA_QUESTION_RATIONALE <- c(
  superiority           = NA_character_,
  important_superiority = NA_character_,
  equivalence = paste0(
    "The review asks an equivalence question, so certainty is rated in the ",
    "claim that the difference is unimportant in either direction. Core GRADE ",
    "2 Fig 2 derives the rating target from the pooled point estimate, which ",
    "answers a different question about these data; the target is therefore ",
    "pinned to little or no difference. The equivalence threshold is the ",
    "protocol value, not a reading of this evidence."
  ),
  non_inferiority = paste0(
    "The review asks a non-inferiority question, so certainty is rated in the ",
    "claim that the intervention is not worse than the comparator by more ",
    "than the threshold. Core GRADE 2 Fig 2 derives the rating target from ",
    "the pooled point estimate, which answers a different question about ",
    "these data; the target is therefore pinned to little or no difference. ",
    "The threshold and the side it is tested on are protocol values, not ",
    "readings of this evidence."
  )
)

# The Decision-threshold box, per question: its heading, the label on the
# numeric input, the body copy under it, and whether the box may be prefilled.
#
# `sm` is the summary measure, because the label and the two superiority help
# bodies are measure-specific. `per` is the display unit of the absolute box
# (R/step3_threshold.R's STEP3_PER_UNITS), named in the margin help so a
# reviewer switching from 1,000 to 100 does not read a note that still says
# per 1,000. `small_values` is Step 2's direction answer, and it is optional
# only because this runs before Step 2 can have been answered: supplied, the
# non-inferiority help NAMES the worse side, which is the whole reason a
# one-sided test is safe to offer. A one-sided test whose side the reviewer
# cannot see on screen is a silent exit (shiny/SPEC.md 2.3).
#
# `prefill` is TRUE for the two superiority questions and FALSE for the two
# margin ones. suggest_threshold() offers a placeholder for a threshold of
# clinical importance, which belongs to the outcome; a margin belongs to the
# review's own question. Prefilling one does not save a lookup, it answers the
# question - and a reviewer who starts on the default and switches to
# non-inferiority would otherwise inherit that placeholder as their margin,
# which is the exact failure the no-default decision exists to prevent.
step3_threshold_copy <- function(question, sm, small_values = NULL) {
  question <- pma_clinical_question(question)
  sm       <- as.character(sm %||% "")[1]
  copy     <- EDU_COPY$config_tab

  heading <- unname(copy$question_headings[[question]])

  # The two superiority questions keep the existing label and the existing
  # per-measure help verbatim, which is what makes the default question
  # byte-identical to the pre-0.5.1 tab. The fallbacks are the ones
  # output$threshold_panel already used for an unmapped measure.
  base_label <- EDU_COPY$threshold_labels[[sm]] %||%
    "Threshold for clinical importance"
  # `[[` on a named CHARACTER vector errors for a name it does not hold, where
  # `[[` on a list returns NULL, so the two lookups on this line cannot be
  # written the same way. An unmapped measure has to reach a fallback rather
  # than abort: output$threshold_panel renders for whatever Step 2 produced.
  unit <- unname(copy$question_threshold_units[sm])
  if (is.na(unit)) unit <- "on the effect scale of this analysis"

  label <- switch(
    question,
    equivalence     = sprintf("Equivalence threshold (%s)", unit),
    non_inferiority = sprintf("Non-inferiority threshold (%s)", unit),
    base_label
  )

  # step3_worse_side_sentence() is empty when Step 2 has not recorded a
  # direction yet, so the parts are filtered before joining rather than pasted
  # blind: a dropped sentence must not leave a double space behind it.
  .sentences <- function(...) {
    parts <- c(...)
    paste(parts[nzchar(trimws(parts))], collapse = " ")
  }

  help <- switch(
    question,
    important_superiority = EDU_COPY$threshold_help[[sm]] %||% "",
    superiority           = EDU_COPY$question_help$superiority,
    # The scale sentence and PMA_NO_MARGIN_PLACEHOLDER's rationale both failed
    # shiny/SPEC.md 3.4.11's "delete first" test and are gone. The scale is
    # already on the input label above ("Equivalence threshold (as a risk ratio
    # above 1)") and in the threshold_mode radio, which is the same redundancy
    # the control-group risk box's note was deleted for (SPEC 3.4.11). The
    # rationale for offering no default is provenance -- "where this number
    # comes from" -- which that rule deletes outright; it survives in
    # PMA_NO_MARGIN_PLACEHOLDER and in SPEC 4.7a, where a reader looking for it
    # will land. What a reviewer cannot answer the box without is the one
    # sentence that stayed in the deck: enter what the protocol specifies.
    equivalence = .sentences(
      EDU_COPY$question_help$equivalence,
      EDU_COPY$question_help$margin_source
    ),
    non_inferiority = .sentences(
      EDU_COPY$question_help$non_inferiority,
      step3_worse_side_sentence(small_values),
      EDU_COPY$question_help$margin_source
    )
  )

  list(heading = heading, label = label, help = help,
       prefill = question %in% c("superiority", "important_superiority"))
}

# Which side of the threshold is the worse one, in words, for the reviewer who
# has to check it against what they answered in Step 2.
#
# The sign comes from .threshold_worse_sign() (R/domain_imprecision.R, staged
# under R/_pmatools/) rather than from a second reading of `small_values` here:
# the imprecision domain tests the side that function names, and an app echoing
# a side of its own would be free to disagree with the rating it is describing.
#
# An unanswered direction is said to be unanswered. The package's fallback in
# that case is the +1 reading, but printing "higher values are worse" off a
# question nobody has answered is the silent exit this sentence exists to
# close.
step3_worse_side_sentence <- function(small_values) {
  answered <- is.character(small_values) && length(small_values) == 1L &&
    !is.na(small_values) && small_values %in% c("desirable", "undesirable")
  if (!answered) {
    return(paste0(
      "Which side is the worse one follows from Step 2's direction answer, ",
      "and that answer is still missing - go back and record whether smaller ",
      "values of this outcome are favorable."))
  }
  if (.threshold_worse_sign(small_values) > 0) {
    paste0(
      "Step 2 records that smaller values of this outcome are favorable, so ",
      "HIGHER values are the worse ones and the threshold is tested on the ",
      "higher-value side.")
  } else {
    paste0(
      "Step 2 records that smaller values of this outcome are unfavorable, ",
      "so LOWER values are the worse ones and the threshold is tested on the ",
      "lower-value side.")
  }
}

# Everything the Next gate and its two status surfaces say about a MISSING
# threshold, per question. One function rather than four, for the reason
# pma_question_grade_args() is one function: the four sentences have to agree
# about whether a threshold is required at all, and four independent lookups
# are four chances for them not to.
#
# Fields:
#   required       is a threshold required before the five domains are rated?
#                  FALSE for superiority and TRUE for the other three. This is
#                  the one field that is not copy, and it is here because the
#                  three strings below are only reachable when it is TRUE - a
#                  blocker sentence beside a question that does not block would
#                  be the worst of the four failures.
#   blocker        the config_blockers() line. Lower case and imperative, like
#                  its neighbours: they are joined into "Still to do: a; b".
#   status         the leading sentence of output$config_status when the
#                  threshold is missing. Ends with a space: it is pasted in
#                  front of the "Still to do" line.
#   no_rating      no_rating_reason()'s text, read on the Final certainty tab
#                  and above the Summary of Findings preview, where the
#                  reviewer is looking at the absence of a rating rather than
#                  at the control that would fix it - so it names the tab.
#
# SUPERIORITY RETURNS NULL FOR ALL THREE STRINGS, and that is the point of the
# function. It rates against the null, so it needs no threshold, and every one
# of the four gate sites has to know it: a blocker locks a Next the reviewer
# has nothing left to do at, and an early return in grade_obj() produces no
# rating at all for the one question that legitimately has no number to enter.
#
# The important_superiority strings are the pre-0.5.1 ones, character for
# character. It is the default question, so a reviewer who never opens the
# radio must see the tab they saw before - including when they have emptied
# the box.
pma_question_gate_copy <- function(question) {
  question <- pma_clinical_question(question)
  if (identical(question, "superiority")) {
    return(list(required = FALSE, blocker = NULL, status = NULL,
                no_rating = NULL))
  }
  if (identical(question, "important_superiority")) {
    return(list(
      required = TRUE,
      blocker  = "enter a decision threshold above zero",
      status   = paste0(
        "No decision threshold is set, so no certainty rating is computed: ",
        "three of the five domains are judged against it. "),
      no_rating = paste0(
        "The decision threshold is empty. Risk of Bias, Inconsistency and ",
        "Imprecision are all judged against it, so no rating is computed ",
        "until it is set on the Configuration tab.")))
  }
  # The two margin questions. The wording differs from the superiority one in
  # what it says the threshold IS: there, a threshold three domains are judged
  # against, and a reviewer without one can go and look for a published value.
  # Here it is the claim being rated - so the app cannot suggest a number, and
  # the sentence says where the number comes from instead of leaving the
  # reviewer to wonder why nothing was offered.
  named <- if (identical(question, "equivalence")) {
    "equivalence threshold"
  } else {
    "non-inferiority threshold"
  }
  list(
    required = TRUE,
    blocker  = paste0("enter the ", named, " above zero"),
    status   = paste0(
      "No ", named, " is set, so no certainty rating is computed: the ",
      "threshold is the claim being rated, and there is no default for one. "),
    no_rating = paste0(
      "The ", named, " is empty. It is the claim the certainty rating is a ",
      "rating in, so no rating is computed until it is set on the ",
      "Configuration tab. There is no default for one - enter the margin ",
      "your protocol specifies."))
}

# The amber banner on the Configuration tab when the pooled estimate already
# lies beyond the margin. NULL for the two superiority questions, which have no
# margin to lie beyond, and for a question the caller has not established the
# condition for.
#
# A LEGITIMATE STATE, not an error, which is why it is a banner and not a
# blocker: an equivalence review is entitled to find that the two arms are not
# equivalent. What it is not entitled to is a reader who mistakes the finding
# for its opposite, and that reader is easy to produce. Certainty is rated in
# the equivalence claim, so evidence pointing firmly AWAY from equivalence
# rates the equivalence claim DOWN - and "Low certainty" then reads as
# "equivalence is uncertain" when what the data say is "non-equivalence is
# reasonably clear". The banner is the only place that distinction is made on
# screen.
#
# Nothing is computed here: the caller compares the pooled estimate with the
# converted threshold (both of which it already has) and this supplies the
# words. `headline` is bolded by the banner, `detail` follows it.
pma_question_beyond_margin_copy <- function(question) {
  question <- pma_clinical_question(question)
  if (!question %in% c("equivalence", "non_inferiority")) return(NULL)

  if (identical(question, "equivalence")) {
    return(list(
      headline = "The pooled estimate lies beyond the equivalence threshold.",
      detail = paste0(
        "This evidence points away from equivalence rather than towards it. ",
        "The rating below is still a rating in the equivalence claim, so read ",
        "a low certainty as non-equivalence being reasonably clear, not as ",
        "equivalence being uncertain. The Imprecision note records the rating ",
        "target Core GRADE 2 Fig 2 would have derived from the point ",
        "estimate.")))
  }
  list(
    headline = paste0(
      "The pooled estimate lies beyond the non-inferiority threshold on the ",
      "worse side."),
    detail = paste0(
      "This evidence points towards the intervention being worse than the ",
      "comparator by more than the threshold. The rating below is still a ",
      "rating in the non-inferiority claim, so read a low certainty as ",
      "inferiority being reasonably clear, not as non-inferiority being ",
      "uncertain. The Imprecision note records the rating target Core GRADE ",
      "2 Fig 2 would have derived from the point estimate."))
}

# --------------------------------------------------------------------------
# Directed conversion of the absolute threshold
# --------------------------------------------------------------------------
# grade_meta() takes one scalar threshold and every domain judges against the
# symmetric band +/- threshold_internal, so exactly one of the two sides can
# be exact on the absolute scale. Which one matters is settled by where the
# pooled effect lies: that is the crossing Risk of Bias, Inconsistency and
# Imprecision actually turn on. So the app converts the absolute threshold on
# that side and passes the result as threshold_scale = "ratio", instead of
# handing pmatools the ARD (which always converts on the increase side).
#
# Effects closer to the null than this tolerance on the TE (log) scale have no
# meaningful direction; the increase side is then made exact by convention and
# the UI says so.
STEP3_TE_NULL_TOL <- 1e-6

step3_threshold_direction <- function(te_point) {
  if (is.null(te_point) || length(te_point) != 1L || !is.numeric(te_point) ||
      is.na(te_point) || !is.finite(te_point)) {
    return("unavailable")
  }
  if (abs(te_point) <= STEP3_TE_NULL_TOL) return("indeterminate")
  if (te_point < 0) "decrease" else "increase"
}

# Pooled TE of a meta object, on the TE (log) scale. Mirrors the vendored
# .pooled_te() but is defined here so the app does not depend on an internal.
step3_pooled_te <- function(obj) {
  if (is.null(obj)) return(NA_real_)
  te <- if (isTRUE(obj$random)) obj$TE.random else obj$TE.common
  if (is.null(te) || length(te) == 0L || !all(is.finite(te))) {
    te <- if (isTRUE(obj$random)) obj$TE.common else obj$TE.random
  }
  if (is.null(te) || length(te) == 0L) return(NA_real_)
  as.numeric(te)[1]
}

# The ratio to pass to grade_meta(threshold =, threshold_scale = "ratio").
#
# `eq` is step3_ard_equivalence(); `direction` is step3_threshold_direction().
# Returns NULL when `eq` is unusable. Fields:
#   ratio        value to pass; always > 1, so threshold_internal =
#                log(ratio) > 0 as pmatools requires. On the decrease side
#                that is 1 / T_down, i.e. threshold_internal = |log(T_down)|.
#   exact_side   "increase" or "decrease" - the side that is exact per 1,000
#   exact_ratio  the equivalent effect measure on the exact side (< 1 when
#                the exact side is the decrease side)
#   exact_p1 / exact_ard     event rate and absolute difference it implies
#   approx_ratio / approx_p1 / approx_ard   the mirrored, opposite side
#   caveat       why the requested direction was not honoured, or NA
step3_directed_threshold <- function(eq, direction = "increase") {
  if (is.null(eq)) return(NULL)
  sm <- eq$sm
  p0 <- eq$p0
  caveat <- NA_character_
  want_down <- identical(direction, "decrease")

  # Edge case 1: p0 - ard <= 0. The decrease-side conversion is undefined
  # (no event rate is `ard` per 1,000 below the control-group risk), so the
  # increase side is used and the decrease side stays the mirrored value.
  if (want_down && !isTRUE(eq$down_ok)) {
    caveat <- sprintf(paste0(
      "The pooled effect is below the null, but the threshold (%g per 1,000) ",
      "is not smaller than the control-group risk (%g per 1,000), so no event ",
      "rate lies that far below it and the decrease-side conversion is ",
      "undefined. The increase side is used instead; the decrease side ",
      "remains the mirrored approximation."),
      1000 * eq$ard, 1000 * p0)
    want_down <- FALSE
  }
  # Edge case 2: the pooled effect sits on the null (or is unavailable), so
  # neither side is the one that decides the judgments.
  if (identical(direction, "indeterminate")) {
    caveat <- paste0(
      "The pooled effect is at (or indistinguishable from) the null, so ",
      "neither direction is the one the judgments turn on. The increase side ",
      "is made exact by convention.")
  } else if (identical(direction, "unavailable")) {
    caveat <- paste0(
      "The pooled effect is not available, so the direction could not be ",
      "read from it. The increase side is made exact by convention.")
  }

  exact_ratio <- if (want_down) eq$ratio_dn else eq$ratio_up
  if (is.null(exact_ratio) || !is.finite(exact_ratio) || exact_ratio <= 0) {
    return(NULL)
  }
  ratio_arg    <- if (exact_ratio < 1) 1 / exact_ratio else exact_ratio
  approx_ratio <- 1 / exact_ratio
  approx_p1    <- step3_p1_from_ratio(sm, p0, approx_ratio)
  exact_p1     <- step3_p1_from_ratio(sm, p0, exact_ratio)

  list(
    sm           = sm,
    p0           = p0,
    ard          = eq$ard,
    direction    = direction,
    exact_side   = if (want_down) "decrease" else "increase",
    approx_side  = if (want_down) "increase" else "decrease",
    ratio        = ratio_arg,
    exact_ratio  = exact_ratio,
    exact_p1     = exact_p1,
    exact_ard    = exact_p1 - p0,
    approx_ratio = approx_ratio,
    approx_p1    = approx_p1,
    approx_ard   = approx_p1 - p0,
    caveat       = caveat
  )
}

# One sentence stating, in absolute terms, the threshold that was used and
# which side of it is exact. This replaces the pmatools $threshold_note that
# threshold_scale = "ard" used to produce: with threshold_scale = "ratio" the
# package no longer knows the absolute value, so the app has to say it, or the
# Evidence Profile footnote and the domain notes would lose the provenance.
step3_threshold_note <- function(dir) {
  if (is.null(dir)) return(NULL)
  sm <- dir$sm
  note <- sprintf(paste0(
    "Absolute threshold %g per 1,000 at a baseline risk %g per 1,000, ",
    "converted on the %s side, where it is exact (equivalent %s %.3f: ",
    "%.0f -> %.0f per 1,000, %+.0f per 1,000). Domains judge against the ",
    "symmetric band +/- log(%.3f), so the %s side is the mirrored value ",
    "%s %.3f, implying %+.0f per 1,000 rather than %+.0f"),
    1000 * dir$ard, 1000 * dir$p0, dir$exact_side, sm, dir$exact_ratio,
    1000 * dir$p0, 1000 * dir$exact_p1, 1000 * dir$exact_ard,
    dir$ratio, dir$approx_side, sm, dir$approx_ratio,
    1000 * dir$approx_ard, -1000 * dir$exact_ard)
  if (!is.na(dir$caveat)) note <- paste0(note, ". ", sub("[.]$", "", dir$caveat))
  note
}

# Append a sentence to ONE domain's notes, in the " | " style the vendored
# .append_domain_note() uses across the whole table. Needed because the app
# now writes the threshold note itself (see grade_obj()).
step3_append_domain_note <- function(d, domain, note) {
  if (is.null(d) || is.null(note) || !length(note) || !nzchar(note)) return(d)
  idx <- which(d$domain == domain)
  if (!length(idx)) return(d)
  d$notes[idx] <- ifelse(is.na(d$notes[idx]), note,
                         paste0(d$notes[idx], " | ", note))
  d
}

# --------------------------------------------------------------------------
# Configuration-tab presentation
# --------------------------------------------------------------------------
# Lifted out of step3_server() unchanged. They were closures only by accident
# of where they were written: each reads its arguments, the constants above,
# and EDU_COPY / the PMA_ALERT_* palette from ui_helpers.R. None of them
# touches input, output, session or state, so keeping them inside a 2,900-line
# server body bought nothing.

# Responder-conversion state (continuous outcomes). The control-group
# proportion has no auto value: Core GRADE 6 says only that the rate is
# "chosen from the context", and nothing in pmatools proposes a default.
# 20 percent is therefore an app convention and is labelled as one until
# the reviewer confirms or replaces it.
RESPONDER_P0_DEFAULT <- 0.20

# .mic_note() was deleted here. It warned the reviewer not to equate the
# decision threshold with a Minimally Important Change - a term this project
# is retiring. The API is threshold / threshold_type / threshold_scale, and
# this was the last place the UI still named MIC at all.

# Section heading + note helpers, so the Configuration blocks look alike.
.config_section <- function(title, ...) {
  htmltools::div(
    style = paste(
      "border: 1px solid hsl(var(--border)); border-radius: 8px;",
      "padding: 0.75rem 1rem; margin-bottom: 1rem;"),
    htmltools::h5(title, style = "margin: 0 0 0.5rem; font-size: 1rem;"),
    ...
  )
}
.config_note <- function(...) {
  htmltools::p(class = "pma-card-subtitle", style = "margin-bottom: 0.5rem;",
               ...)
}
.warn_badge <- function(text) {
  htmltools::span(
    class = "pma-badge",
    style = sprintf(paste0("background: %s; color: %s; border: 1px solid %s;",
                           " white-space: nowrap; margin-left: 0.4rem;"),
                    PMA_ALERT_BG, PMA_ALERT_FG, PMA_ALERT_FG),
    text)
}
.ok_badge <- function(text) {
  htmltools::span(
    class = "pma-badge",
    style = paste0("background: hsl(var(--muted)); ",
                   "color: hsl(var(--muted-foreground)); ",
                   "white-space: nowrap; margin-left: 0.4rem;"),
    text)
}

# ----- Configuration tab: which analysis is being rated ------------------
# FIRST on the tab when the rare-event workflow is in force, above the
# control-group risk, because it qualifies everything under it: state$ma IS
# state$rare$primary in that mode, so all five domains are already rated on a
# sparse-data fit and Step 3 said so nowhere. A reader of the Summary of
# Findings cannot tell a beta-binomial estimate from an inverse-variance one -
# both arrive as an odds ratio with a 95% interval, and only one of them is
# valid on data this sparse.
#
# It is a statement, not a question. Nothing here is answered, nothing here
# rates anything, and the method is changed where it was chosen (Step 2).
#
# `diag` is the pma_rare_diagnostics object; NULL is tolerated so the block
# still renders from the method alone.
.rare_method_block <- function(method_id, effect_scale = "OR", diag = NULL) {
  statement <- rare_method_statement(method_id, effect_scale)
  if (is.na(statement)) {
    statement <- paste0(
      "The pooled estimate rated below comes from the rare-event workflow, ",
      "not from the regular pairwise analysis.")
  }
  rate <- if (is.list(diag)) diag$event_rate_overall else NULL
  counts <- if (is.list(diag) && length(rate) == 1L && is.finite(rate)) {
    sprintf(paste0("%d of %d studies have events in both arms; %d have a ",
                   "zero-event arm; %d events in total, at an overall event ",
                   "rate of %.2f%%."),
            diag$both_arms_events_k %||% 0L, diag$k %||% 0L,
            diag$zero_cell_k %||% 0L, diag$total_events %||% 0L,
            100 * rate)
  } else {
    NULL
  }
  .config_section(
    htmltools::tagList("Analysis being rated",
                       .warn_badge("rare-event workflow")),
    htmltools::p(style = "margin: 0 0 0.5rem;",
                 htmltools::strong(statement)),
    if (!is.null(counts)) .config_note(counts),
    # Core GRADE says nothing about continuity corrections, and that is
    # precisely why this has to be said: a 0.5 added to each cell of a
    # zero-event study biases the estimate toward the null, and its ABSENCE
    # leaves no trace anywhere in the output.
    .config_note(PMA_RARE_NO_CC_NOTE),
    .config_note(
      "Change the method in Step 2, where the sensitivity suite and its ",
      "forest plot are. It is recorded on this outcome and travels into the ",
      "exported record.")
  )
}

.source_badge <- function(src) {
  if (identical(src, "core_grade_6")) {
    return(.ok_badge("source: Core GRADE 6"))
  }
  .warn_badge("source: pmatools convention, not Core GRADE")
}

# ----- Configuration tab: responder conversion block (continuous) ------
# Core GRADE 6 ranks three presentations of a continuous outcome and
# recommends the mean difference and the responder proportion together.
# The responder proportion is still derived through Chinn's formula rather than
# Core GRADE 6's own procedure, and that departure is stated on screen; the
# recitation of what Core GRADE 6 ranks
# (EDU_COPY$config_tab$continuous_intro) is not, because a reviewer answered
# nothing with it.
#
# The presentations are offered as a three-way choice (input$sof_presentation),
# defaulting to the effect itself: the effect, the responder proportion, or
# both together, which is the pairing Core GRADE 6 recommends and which used to
# be unavailable here - the block offered an either/or and said so. NONE of the
# three changes the certainty rating: the conversion reaches sof_table() and
# nothing else, while Imprecision is rated on the SMD/MD against the threshold
# set in the section rendered just above this block.
#
# `p0` is the seed for the proportion box, passed in by the caller from the
# reactiveVal that owns it - the widget must not re-assert the constant on
# every rebuild, or a proportion the reviewer replaced and justified is thrown
# away whenever the panel re-renders. RESPONDER_P0_DEFAULT stays the default
# argument so the block still stands alone, and the two conditionalPanel
# conditions below deliberately keep comparing against the CONSTANT: what
# obliges a rationale is departing from the app convention, not departing from
# whatever happens to be seeded.
.responder_block <- function(sm, p0 = RESPONDER_P0_DEFAULT) {
  convertible <- sm %in% c("SMD", "MD")
  if (!convertible) {
    return(.config_section(
      "Presentation of this outcome",
      # continuous_departure describes the CHOICE between the two
      # presentations, and there is no choice on this branch. The italic note
      # below states this measure's own departure, and states it exactly.
      htmltools::p(
        class = "pma-card-subtitle", style = "font-style: italic;",
        sprintf(paste0(
          "The responder conversion is defined on the standardized mean ",
          "difference only, so the Summary of Findings table reports the %s ",
          "itself, and the certainty rating reads the decision threshold ",
          "above either way."), sm))
    ))
  }
  # The badge is its own output on purpose: if this renderUI depended on
  # the confirmation state, ticking the box (or typing a rationale) would
  # rebuild the panel and reset the very widget being used.
  .config_section(
    htmltools::tagList(
      "Presentation of this outcome",
      shiny::uiOutput("responder_p0_badge", inline = TRUE)),
    .config_note(EDU_COPY$config_tab$continuous_departure),
    .config_note(EDU_COPY$config_tab$chinn_caveat),
    # A radio rather than a tick-box. The conversion used to be a checkbox that
    # was on by default, which read as though the rating REQUIRED a binary
    # presentation. It does not: grade_meta() never sees the conversion,
    # Imprecision is rated on the SMD/MD against the threshold below either
    # way, and this choice only reaches sof_table(). Presenting the options as
    # an explicit choice says so, and the choice is still on screen either way.
    #
    # 'both' is the default because it is what Core GRADE 6 recommends. It does
    # cost the reviewer a responder proportion they have to stand behind, and
    # that is the argument the other way -- a default that demands an
    # assumption is how the assumption stops being examined. What answers it is
    # that the demand is not silent: the proportion defaults to the app
    # convention and the Configuration tab's Next stays shut until the reviewer
    # either confirms that figure or replaces it with a reason, in a box that
    # says REQUIRED until it is ticked (pma_confirm_checkbox()). The assumption
    # is examined once per outcome, by construction.
    shiny::radioButtons("sof_presentation",
      "How should the Summary of Findings table present this outcome?",
      choices = stats::setNames(
        c("effect", "responder", "both"),
        c(sprintf("The %s itself, on its own scale", sm),
          paste0("The proportion of responders, converted with Chinn's ",
                 "formula (Core GRADE 6 option 2)"),
          sprintf(paste0("Both, on two rows of one outcome: the %s on its own ",
                         "scale above and the proportion of responders below ",
                         "(what Core GRADE 6 recommends)"), sm))),
      selected = "both"),
    # Every input below belongs to the responder conversion, which both
    # 'responder' and 'both' run. Testing only 'responder' would leave a
    # reviewer on 'both' with no way to enter the proportion the conversion
    # cannot proceed without.
    shiny::conditionalPanel(
      paste0("input.sof_presentation == 'responder' || ",
             "input.sof_presentation == 'both'"),
      shiny::numericInput("baseline_risk_chinn",
        paste0("Proportion of control patients meeting the threshold of ",
               "clinical interest"),
        value = if (length(p0) == 1L && is.numeric(p0) && is.finite(p0)) {
          p0
        } else {
          RESPONDER_P0_DEFAULT
        },
        min = 0.01, max = 0.99, step = 0.01),
      .config_note(EDU_COPY$config_tab$responder_default),
      # This is not a risk and Core GRADE has no notion of baseline risk
      # for a continuous outcome, so it does not reuse the binary label.
      shiny::conditionalPanel(
        sprintf("input.baseline_risk_chinn != %s", RESPONDER_P0_DEFAULT),
        shiny::textAreaInput("responder_p0_rationale",
          "Rationale (required when the default is replaced)",
          rows = 2, width = "100%",
          placeholder = paste0(
            "e.g., 31 percent of control participants met the 50 percent ",
            "reduction criterion in the three trials that reported it; ",
            "taken from the placebo arm of Jones 2019."))
      ),
      # The other half of the pair above, and a gate on the Configuration
      # tab's Next exactly as `threshold_confirm` is - so it is built with the
      # same pma_confirm_checkbox() rather than a bare checkboxInput(). As a
      # bare box it read as one more note in a column of notes, which is the
      # whole reason reviewers walked past it and then could not find what was
      # holding the Next button shut.
      shiny::conditionalPanel(
        sprintf("input.baseline_risk_chinn == %s", RESPONDER_P0_DEFAULT),
        pma_confirm_checkbox("responder_p0_confirm",
          paste0("I have considered this rate and accept 20 percent ",
                 "(200 per 1,000) for this outcome"))
      ),
      shiny::textInput("threshold_label",
        "Definition of the threshold of clinical interest (free text)",
        placeholder = "e.g., >=50 percent reduction in PHQ-9 from baseline"),
      shiny::uiOutput("chinn_direction_echo")
    )
  )
}

# Live equivalent-effect display for the absolute mode. Shows BOTH
# directions; the caller emboldens the one that is exact.
#
# It used to spell the conversion out underneath as well - a paragraph naming
# the symmetric log band and the side it was applied on, and a second one
# deriving the mirrored value on the other side. Both are gone: the two lines
# below already show what the threshold becomes in each direction, which is
# the thing a reviewer reads this block for, and the derivation behind them is
# not a decision anyone makes here.
#
# `caveat` survives that deletion because it is not part of the derivation. It
# fires only when the requested direction could NOT be honoured, and an app
# that quietly converts on the opposite side to the one the pooled effect lies
# is exactly the silent exit this codebase does not allow.
.equiv_lines <- function(eq, dir = NULL, per = STEP3_PER_DEFAULT) {
  sm <- eq$sm
  .lbl <- function(p) step3_per_label(1000 * p, per)
  up <- sprintf("Increase: %s -> %s, equivalent %s %.3f",
                .lbl(eq$p0), .lbl(eq$p1_up), sm, eq$ratio_up)
  dn <- if (isTRUE(eq$down_ok)) {
    sprintf("Decrease: %s -> %s, equivalent %s %.3f",
            .lbl(eq$p0), .lbl(eq$p1_dn), sm, eq$ratio_dn)
  } else {
    "Decrease: not shown - the threshold exceeds the control-group risk."
  }
  if (is.null(dir) || is.na(dir$caveat)) {
    return(list(up = up, dn = dn, caveat = character()))
  }
  list(up = up, dn = dn, caveat = dir$caveat)
}
