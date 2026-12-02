# step3_verdict.R - the verdict card that opens each Step 3 domain tab
#
# Every domain tab opens on a verdict card - the judgment chip, ONE
# plain-language reason (R/step3_reason.R), an Auto / Manual badge and the
# reviewed state - with the rest of the reasoning moved, unchanged, into a
# "Why? Show the reasoning" <details> under it. This file owns the card and
# <details> shells, the pills, and the Auto / Manual decision.
#
# What it reads: the raw values of the override / manual-answer widgets named
# by STEP3_MODE_INPUT_IDS, the worst case of the Indirectness PICO answers,
# and - once the domain is rated - its domain_facts() table, whose `flow_path`
# says which nodes the route actually reached. What it produces: the list of
# reviewer inputs in force per domain, the mode built from it, and the static
# shells step3_ui() places. step3_server() fills them (verdict_reason_<key>,
# verdict_mode_<key>, verdict_review_<key>); R/step3_summary_panel.R reuses
# the badge and the mode for its rows.
#
# Depends on R/step3_reason.R (.step3_text(), .step3_has_fact()),
# R/judgment_display.R (pma_judgment_label(), pma_flow_path_ids()),
# R/column_roles.R (pma_rob_flowchart_args()), R/step3_imprecision.R
# (step3_large_effect_args()) and R/step3_threshold.R
# (step3_indir_rationale_required(), STEP3_PUBIAS_USE_EGGER).
# www/step3-ui.js keeps each Why? panel's open state.
#
# THE RULE FOR A NEW HELPER: it belongs here when it puts one domain's state
# on the card. Words about WHY a branch was taken belong in R/step3_reason.R;
# anything summarising several domains in R/step3_summary_panel.R; anything
# that chooses a judgment in the package. The mode helpers are pure, so
# tests/testthat/test-step3-verdict.R calls them without Shiny.

# The five rated domains, keyed by the PMA_DOMAIN_LABELS key and valued by the
# domain name grade_meta() writes into $domain_assessments.
STEP3_SUMMARY_DOMAINS <- c(
  rob           = "Risk of bias",
  inconsistency = "Inconsistency",
  indirectness  = "Indirectness",
  imprecision   = "Imprecision",
  pubias        = "Publication bias"
)

# Every input the Auto / Manual badge reads. step3_server() collects exactly
# these into the list step3_domain_manual_reasons() takes.
STEP3_MODE_INPUT_IDS <- c(
  "rob_override", "rob_override_rationale", "rob_dominated_answer",
  "rob_substantial_answer", "rob_flowchart_rationale",
  "incon_override", "incon_override_rationale", "subgroup_explained",
  "indirectness", "indir_rationale",
  "impre_override", "impre_override_rationale",
  "large_effect", "large_effect_rationale",
  "ois_events_override", "ois_n_override",
  "pubias_override", "pubias_override_rationale",
  "pubias_funnel_asymmetry", "pubias_fa_rationale"
)

.step3_in_force <- function(value, rationale) {
  nzchar(.step3_text(value)) && nzchar(.step3_text(rationale))
}

.step3_is_number <- function(x) {
  !is.null(x) && length(x) == 1L && !is.na(suppressWarnings(as.numeric(x)))
}

# Did the rated route reach `node`? Before a rating (no facts) nothing can be
# checked, so the answer is TRUE and the input alone decides.
.step3_reached <- function(facts, node) {
  if (!is.data.frame(facts)) return(TRUE)
  node %in% pma_flow_path_ids(facts)
}

# What the reviewer has put in force on one domain, as short phrases; empty
# means the domain is rated Auto. `inputs` is a named list of the
# STEP3_MODE_INPUT_IDS values; `indir_worst` the worst case of the four PICO
# answers; `facts` the domain's domain_facts() table once rated. An input
# counts only when it reached grade_meta() (a choice without its rationale is
# dropped there) AND the route reached the node it answers - a visual funnel
# judgment on a k < 10 route, or a large-effect answer when the interval
# crosses the threshold, changes nothing and is not reported.
step3_domain_manual_reasons <- function(key, inputs, indir_worst = NULL,
                                        facts = NULL) {
  v <- function(id) inputs[[id]]
  yn <- function(x) if (isTRUE(x) || identical(x, "yes")) "Yes" else "No"
  scalar <- function(sel, rat) {
    if (.step3_in_force(v(sel), v(rat))) {
      sprintf("overall judgment overridden (%s)", pma_judgment_label(v(sel)))
    }
  }
  rated <- is.data.frame(facts)
  out <- switch(key,
    rob = {
      out <- scalar("rob_override", "rob_override_rationale")
      flow <- pma_rob_flowchart_args(v("rob_dominated_answer"),
                                     v("rob_substantial_answer"),
                                     v("rob_flowchart_rationale"),
                                     bypassed = !is.null(out))
      dom <- flow$args$rob_dominated
      sub <- flow$args$rob_substantial_difference
      # The package records a manual answer as a fact only where it applied.
      if (!is.null(dom) && (!rated || .step3_has_fact(facts, "manual_dominance"))) {
        out <- c(out, sprintf("dominated node answered %s", yn(dom)))
      }
      if (!is.null(sub) && (!rated ||
          .step3_has_fact(facts, "manual_substantial_difference"))) {
        out <- c(out, sprintf("substantial-differences node answered %s",
                              yn(sub)))
      }
      out
    },
    inconsistency = {
      out <- scalar("incon_override", "incon_override_rationale")
      se <- .step3_text(v("subgroup_explained"))
      if (is.null(out) && se %in% c("yes", "no") &&
          .step3_reached(facts, "pma-incon-node-step3")) {
        out <- sprintf("subgroup question answered %s", yn(se))
      }
      out
    },
    indirectness = {
      sel <- .step3_text(v("indirectness"))
      if (step3_indir_rationale_required(sel, indir_worst) &&
          nzchar(.step3_text(v("indir_rationale")))) {
        sprintf("overall rating departs from the PICO answers (%s)",
                pma_judgment_label(sel))
      }
    },
    imprecision = {
      out <- scalar("impre_override", "impre_override_rationale")
      le <- step3_large_effect_args(v("large_effect"),
                                    v("large_effect_rationale"))
      if (is.null(out) && length(le$args) &&
          .step3_reached(facts, "pma-impre-node-large")) {
        out <- sprintf("large-effect node answered '%s'", le$args$large_effect)
      }
      if (is.null(scalar("impre_override", "impre_override_rationale")) &&
          (.step3_is_number(v("ois_events_override")) ||
           .step3_is_number(v("ois_n_override"))) &&
          .step3_reached(facts, "pma-impre-node-ois")) {
        out <- c(out, "OIS target overridden")
      }
      out
    },
    pubias = {
      out <- scalar("pubias_override", "pubias_override_rationale")
      fa <- .step3_text(v("pubias_funnel_asymmetry"))
      if (nzchar(fa) && !identical(fa, STEP3_PUBIAS_USE_EGGER) &&
          nzchar(.step3_text(v("pubias_fa_rationale"))) &&
          .step3_reached(facts, "pma-pubias-node-q3")) {
        out <- c(out, "funnel asymmetry judged visually instead of Egger's test")
      }
      out
    },
    NULL)
  as.character(out)
}

# Auto or Manual, with the sentence the badge's title and the visible line
# under it both carry.
step3_domain_mode <- function(reasons) {
  reasons <- as.character(reasons %||% character(0))
  if (!length(reasons)) {
    return(list(mode = "auto", label = "Auto",
                detail = "Rated by the algorithm; nothing is overridden."))
  }
  list(mode = "manual", label = "Manual",
       detail = paste0("Reviewer input in force: ",
                       paste(reasons, collapse = "; "), "."))
}

# ----- The verdict card on each domain tab ---------------------------------

# The reason line, plus - when Manual - what the reviewer put in force. The
# badge's title repeats that visible line; it never carries text of its own.
step3_verdict_reason_ui <- function(reason, mode) {
  htmltools::tagList(
    htmltools::p(class = "pma-verdict-reason", reason),
    if (identical(mode$mode, "manual")) {
      htmltools::p(class = "pma-verdict-manual", mode$detail)
    })
}

# The card's judgment badge and chip, or grey "not rated" ones while there is
# no rating or the domain's questions are unanswered - never the default level
# the package would assume.
step3_verdict_badge <- function(judgment, chip = FALSE) {
  if (!nzchar(.step3_text(judgment))) {
    return(htmltools::span(
      class = paste("pma-badge grade-unrated", if (chip) "pma-chip"),
      if (chip) "-" else "Not rated"))
  }
  if (chip) pma_downgrade_chip(judgment) else pma_judgment_badge(judgment)
}

step3_mode_badge <- function(mode) {
  htmltools::span(class = paste0("pma-mode-badge pma-mode-", mode$mode),
                  title = mode$detail, mode$label)
}

step3_review_pill <- function(reviewed) {
  if (isTRUE(reviewed)) {
    htmltools::span(class = "pma-review-pill pma-review-done",
                    htmltools::HTML("&#10003; Reviewed"))
  } else {
    htmltools::span(class = "pma-review-pill pma-review-todo",
                    "Not yet reviewed")
  }
}

# The verdict card's static shell. Its outputs are filled by step3_server();
# the id scheme is verdict_<part>_<key>.
step3_verdict_card <- function(key, badge_id, chip_id) {
  htmltools::div(
    class = "pma-verdict-card", id = paste0("verdict_card_", key),
    htmltools::div(
      class = "pma-accordion-title pma-verdict-head",
      htmltools::h4(class = "pma-domain-name", PMA_DOMAIN_LABELS[[key]]),
      shiny::uiOutput(badge_id, inline = TRUE),
      shiny::uiOutput(chip_id, inline = TRUE),
      shiny::uiOutput(paste0("verdict_mode_", key), inline = TRUE),
      shiny::uiOutput(paste0("verdict_review_", key), inline = TRUE)),
    shiny::uiOutput(paste0("verdict_reason_", key)))
}

# Everything that explains the verdict, collapsed. Static, so a re-rating
# refills the outputs inside without closing it; www/step3-ui.js also keeps
# its open state across a rebuild of the whole Step 3 body.
step3_why_details <- function(key, ...) {
  id <- paste0("why_", key)
  htmltools::tags$details(
    class = "pma-why", id = id, `data-pma-persist` = id,
    htmltools::tags$summary(class = "pma-why-summary",
                            "Why? Show the reasoning"),
    htmltools::div(class = "pma-why-body", ...))
}

