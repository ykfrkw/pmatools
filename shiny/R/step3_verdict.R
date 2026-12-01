# step3_verdict.R - the verdict card that opens each Step 3 domain tab
#
# Every domain tab used to open on a wall of text: the reference line, the
# threshold block, the facts list, the flowchart and its caption, and only
# then the questions. Each now opens on a verdict card - the judgment chip,
# ONE plain-language reason sentence, an Auto / Manual badge and the
# reviewed state - with the rest of the reasoning moved, unchanged, into a
# "Why? Show the reasoning" <details> under it. This file owns the card, the
# <details> shell, and the two pure helpers that fill the card: the reason
# sentence and the list of reviewer inputs in force.
#
# What it reads: a domain's judgment, its domain_facts() table and its notes
# from the rated object grade_obj() returns (R/step3_grade.R), the
# Indirectness subdomain answers the app sends, and the raw values of the
# override / manual-answer widgets named by STEP3_MODE_INPUT_IDS. What it
# produces: a sentence, a vector of short phrases, the Auto / Manual and
# reviewed pills, and the static shells step3_ui() places. step3_server()
# fills the shells (outputs verdict_reason_<key>, verdict_mode_<key>,
# verdict_review_<key>); R/step3_summary_panel.R reuses the badge and the
# mode for its rows.
#
# Depends on R/judgment_display.R (pma_judgment_label(), pma_flow_path_ids()),
# R/column_roles.R (pma_rob_flowchart_args()), R/step3_imprecision.R
# (step3_large_effect_args()), R/step3_threshold.R
# (step3_indir_rationale_required(), step3_indir_worst_case(),
# STEP3_PUBIAS_USE_EGGER) and the STEP3_INDIR_* tables at the top of
# R/step3_grade.R. www/step3-ui.js keeps each Why? panel's open state.
#
# THE RULE FOR A NEW HELPER: it belongs here when it explains, on the card,
# a domain rating that has already been made. NOTHING here may decide a
# level - the reason restates a fact or note the package recorded, and the
# badge only reports which reviewer inputs reached grade_meta(). A helper that
# summarises several domains at once belongs in R/step3_summary_panel.R; one
# that starts choosing a judgment belongs in the package. Everything except
# the three UI shells is pure, so tests/testthat/test-step3-verdict.R calls it
# without Shiny.

# The five rated domains, keyed by the PMA_DOMAIN_LABELS key and valued by the
# domain name grade_meta() writes into $domain_assessments.
STEP3_SUMMARY_DOMAINS <- c(
  rob           = "Risk of bias",
  inconsistency = "Inconsistency",
  indirectness  = "Indirectness",
  imprecision   = "Imprecision",
  pubias        = "Publication bias"
)

# The fact that carries each flowcharted domain's decision, in the package's
# own words. Publication bias has none and is read off its flow_path leaf.
STEP3_REASON_FACT <- c(
  "Risk of bias"  = "fig2_branch",
  "Inconsistency" = "zone_decision",
  "Imprecision"   = "fig4_path"
)

# One sentence per publication-bias leaf. The questions are Fig 9-1's, as
# R/domain_pubias.R documents them; the sentence only names the leaf reached.
STEP3_PUBIAS_LEAF_REASONS <- c(
  "pma-pubias-leaf-nodown-q0" = paste0(
    "The pooled estimate is not an important effect, so publication bias ",
    "cannot change the conclusion: do not rate down."),
  "pma-pubias-leaf-down1-q1" = paste0(
    "Most or all studies are small and industry sponsored: rate down one ",
    "level."),
  "pma-pubias-leaf-nodown-registry" = paste0(
    "The trial registries were judged complete: do not rate down."),
  "pma-pubias-leaf-down1-q3" = paste0(
    "The funnel plot is asymmetric: rate down one level."),
  "pma-pubias-leaf-nodown-q3" = paste0(
    "No convincing funnel-plot asymmetry: do not rate down."),
  "pma-pubias-leaf-down1-q4" = paste0(
    "Fewer than 10 studies, and unpublished studies were found: rate down ",
    "one level."),
  "pma-pubias-leaf-nodown-q4" = paste0(
    "Fewer than 10 studies, and no unpublished studies were found: do not ",
    "rate down.")
)

# Past this a sentence is no longer one line of a card; the full text is one
# click away under Why?.
STEP3_REASON_MAX_CHARS <- 220L

# Every input the Auto / Manual badge reads. step3_server() collects exactly
# these into the list step3_domain_manual_reasons() takes.
STEP3_MODE_INPUT_IDS <- c(
  "rob_override", "rob_override_rationale", "rob_dominated_answer",
  "rob_substantial_answer", "rob_flowchart_rationale",
  "incon_override", "incon_override_rationale",
  "indirectness", "indir_rationale",
  "impre_override", "impre_override_rationale",
  "large_effect", "large_effect_rationale",
  "ois_events_override", "ois_n_override",
  "pubias_override", "pubias_override_rationale",
  "pubias_funnel_asymmetry", "pubias_fa_rationale"
)

.step3_text <- function(x) {
  if (is.null(x) || length(x) == 0L) return("")
  x <- as.character(x)[1L]
  if (is.na(x)) "" else trimws(x)
}

# A recorded fact or note, as one sentence: the package's "->" becomes a
# colon (later ones ", then"), the first letter is capitalised, a full stop
# closes it, and a long one is cut at a word boundary.
step3_reason_sentence <- function(text, max_chars = STEP3_REASON_MAX_CHARS) {
  s <- .step3_text(text)
  if (!nzchar(s)) return("")
  s <- sub("\\s*->\\s*", ": ", s)
  s <- gsub("\\s*->\\s*", ", then ", s)
  s <- gsub("\\s+", " ", s)
  s <- paste0(toupper(substr(s, 1L, 1L)), substr(s, 2L, nchar(s)))
  if (nchar(s) > max_chars) {
    cut <- substr(s, 1L, max_chars)
    s <- paste0(sub("\\s+\\S*$", "", cut), " ...")
  }
  if (!grepl("[.!?]$", s) && !grepl("\\.\\.\\.$", s)) s <- paste0(s, ".")
  s
}

# The first sentence of a domain note, or "" - the fallback when no fact
# names the decision.
.step3_first_sentence <- function(notes) {
  s <- .step3_text(notes)
  if (!nzchar(s)) return("")
  first <- strsplit(s, "(?<=[.])\\s+(?=[A-Z])|\\s*\\|\\s*", perl = TRUE)[[1L]]
  first[[1L]]
}

.step3_fact_value <- function(facts, key) {
  if (is.null(facts) || !is.data.frame(facts) ||
      !all(c("key", "value") %in% names(facts))) {
    return("")
  }
  .step3_text(facts$value[facts$key == key])
}

# Indirectness has no decision fact: its reason is which PICO answer the
# worst-case fold landed on. `subdomains` is the data frame the app sends as
# indirectness_subdomains (subdomain, judgment = a Fig 8-2 answer code).
.step3_indir_reason <- function(subdomains) {
  if (is.null(subdomains) || !is.data.frame(subdomains) ||
      nrow(subdomains) == 0L) {
    return("Rated on the overall rating; no PICO answer was given.")
  }
  levels <- unname(STEP3_INDIR_ANSWER_TO_LEVEL[subdomains$judgment])
  worst  <- step3_indir_worst_case(levels)
  if (is.null(worst) || identical(worst, "not_serious")) {
    return("None of the four PICO answers raises a concern: do not rate down.")
  }
  hit <- which(levels == worst)
  answer_labels <- names(STEP3_INDIR_ANSWERS)[
    match(subdomains$judgment[hit], STEP3_INDIR_ANSWERS)]
  answer_labels <- sub("\\*? \\(reason required\\)$", "", answer_labels)
  parts <- paste0(subdomains$subdomain[hit], " (", answer_labels, ")")
  sprintf("Worst of the four PICO answers: %s.", paste(parts, collapse = "; "))
}

# The one sentence under a domain's verdict. `domain` is the grade_meta()
# domain name; `judgment` NULL means nothing is rated yet. A scalar override in
# force speaks for itself, in the reviewer's own words.
step3_domain_reason <- function(domain, judgment, facts = NULL, notes = NULL,
                                override_rationale = NULL,
                                indir_subdomains = NULL) {
  if (is.null(judgment) || !nzchar(.step3_text(judgment))) {
    return("Not rated yet: run the analysis and set a threshold.")
  }
  rationale <- .step3_text(override_rationale)
  if (nzchar(rationale)) {
    return(step3_reason_sentence(paste0("Set by the reviewer: ", rationale)))
  }
  from_fact <- if (identical(domain, "Indirectness")) {
    .step3_indir_reason(indir_subdomains)
  } else if (identical(domain, "Publication bias")) {
    leaf <- grep("-leaf-", pma_flow_path_ids(facts), value = TRUE)
    if (length(leaf)) STEP3_PUBIAS_LEAF_REASONS[leaf[length(leaf)]] else NA
  } else if (domain %in% names(STEP3_REASON_FACT)) {
    .step3_fact_value(facts, STEP3_REASON_FACT[[domain]])
  } else ""
  from_fact <- .step3_text(from_fact)
  if (nzchar(from_fact)) return(step3_reason_sentence(from_fact))
  from_notes <- .step3_first_sentence(notes)
  if (nzchar(from_notes)) return(step3_reason_sentence(from_notes))
  step3_reason_sentence(pma_judgment_label(judgment))
}

.step3_in_force <- function(value, rationale) {
  nzchar(.step3_text(value)) && nzchar(.step3_text(rationale))
}

.step3_is_number <- function(x) {
  !is.null(x) && length(x) == 1L && !is.na(suppressWarnings(as.numeric(x)))
}

# What the reviewer has put in force on one domain, as short phrases; empty
# means the domain is rated Auto. `inputs` is a named list of the
# STEP3_MODE_INPUT_IDS values; `indir_worst` is the worst case of the four
# PICO answers. A choice without its required rationale is NOT in force -
# grade_obj() drops it - so it does not count here either.
step3_domain_manual_reasons <- function(key, inputs, indir_worst = NULL) {
  v <- function(id) inputs[[id]]
  label_of <- function(level) pma_judgment_label(level)
  scalar <- function(sel, rat) {
    if (.step3_in_force(v(sel), v(rat))) {
      sprintf("overall judgment overridden (%s)", label_of(v(sel)))
    }
  }
  switch(key,
    rob = {
      out <- scalar("rob_override", "rob_override_rationale")
      flow <- pma_rob_flowchart_args(v("rob_dominated_answer"),
                                     v("rob_substantial_answer"),
                                     v("rob_flowchart_rationale"),
                                     bypassed = !is.null(out))
      if (identical(flow$status, "applied")) {
        yn <- function(x) if (isTRUE(x)) "Yes" else "No"
        if (!is.null(flow$args$rob_dominated)) {
          out <- c(out, sprintf("dominated node answered %s",
                                yn(flow$args$rob_dominated)))
        }
        if (!is.null(flow$args$rob_substantial_difference)) {
          out <- c(out, sprintf(
            "substantial-differences node answered %s",
            yn(flow$args$rob_substantial_difference)))
        }
      }
      as.character(out)
    },
    inconsistency = as.character(scalar("incon_override",
                                        "incon_override_rationale")),
    indirectness = {
      sel <- .step3_text(v("indirectness"))
      if (step3_indir_rationale_required(sel, indir_worst) &&
          nzchar(.step3_text(v("indir_rationale")))) {
        sprintf("overall rating departs from the PICO answers (%s)",
                label_of(sel))
      } else character(0)
    },
    imprecision = {
      out <- scalar("impre_override", "impre_override_rationale")
      le <- step3_large_effect_args(v("large_effect"),
                                    v("large_effect_rationale"))
      if (length(le$args)) {
        out <- c(out, sprintf("large-effect node answered '%s'",
                              le$args$large_effect))
      }
      if (.step3_is_number(v("ois_events_override")) ||
          .step3_is_number(v("ois_n_override"))) {
        out <- c(out, "OIS target overridden")
      }
      as.character(out)
    },
    pubias = {
      out <- scalar("pubias_override", "pubias_override_rationale")
      fa <- .step3_text(v("pubias_funnel_asymmetry"))
      if (nzchar(fa) && !identical(fa, STEP3_PUBIAS_USE_EGGER) &&
          nzchar(.step3_text(v("pubias_fa_rationale")))) {
        out <- c(out, "funnel asymmetry judged visually instead of Egger's test")
      }
      as.character(out)
    },
    character(0))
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

