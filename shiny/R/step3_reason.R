# step3_reason.R - the one plain-language sentence under each domain verdict
#
# The verdict card (R/step3_verdict.R) says WHY in words a reviewer can read
# without the package's vocabulary. The package's own notes and facts are
# written for the record and stay, verbatim, in the Decision section. Here
# each domain is classified by the branch it took - its `flow_path` leaf, or
# for Indirectness the PICO answer the fold landed on - and the branch picks a
# fixed sentence, with numbers interpolated from the facts.
#
# What it reads: a domain's judgment, its domain_facts() table and its notes
# (from grade_obj() in R/step3_grade.R), the reviewer's override rationale
# when a scalar override is in force, and the Indirectness subdomain frame the
# app sends. What it produces: one sentence per call, step3_domain_reason().
# step3_server() renders it into verdict_reason_<key>.
#
# Depends on R/judgment_display.R (pma_flow_path_ids(), pma_judgment_label())
# and on the STEP3_INDIR_* tables at the top of R/step3_grade.R. The leaf ids
# are the package's figure vocabulary (R/domain_*.R), which the package suite
# pins to the figures.
#
# THE RULE FOR A NEW HELPER: it belongs here when it turns one recorded
# decision into words. NOTHING here may decide a level - every sentence names a
# branch the package already took. A branch with no sentence falls back to the
# judgment label and a pointer to Decision, never to the package's prose. Pure,
# so tests/testthat/test-step3-reason.R calls it without Shiny.

# Past this a reviewer's own rationale is cut on the card; the whole of it is
# in the override box and the export.
STEP3_REASON_MAX_CHARS <- 220L

.step3_text <- function(x) {
  if (is.null(x) || length(x) == 0L) return("")
  x <- as.character(x)[1L]
  if (is.na(x)) "" else trimws(x)
}

.step3_has_fact <- function(facts, key) {
  is.data.frame(facts) && all(c("key", "value") %in% names(facts)) &&
    key %in% facts$key
}

.step3_fact_value <- function(facts, key) {
  if (!.step3_has_fact(facts, key)) return("")
  .step3_text(facts$value[facts$key == key])
}

.step3_pct <- function(x) sprintf("%.0f%%", x)

# The capture groups of `pattern` in `text`, NA where it does not match.
.step3_groups <- function(text, pattern) {
  m <- regmatches(text, regexec(pattern, text))[[1L]]
  if (length(m)) m[-1L] else NA_character_
}

# The leaf the route ended on, or "".
.step3_leaf <- function(facts) {
  leaf <- grep("-leaf-", pma_flow_path_ids(facts), value = TRUE)
  if (length(leaf)) leaf[length(leaf)] else ""
}

# A reviewer's text, kept as written: trimmed, cut at a word when very long,
# and closed with a full stop.
.step3_close <- function(s, max_chars = STEP3_REASON_MAX_CHARS) {
  s <- gsub("\\s+", " ", .step3_text(s))
  if (nchar(s) > max_chars) {
    s <- paste0(sub("\\s+\\S*$", "", substr(s, 1L, max_chars)), " ...")
  }
  if (!grepl("[.!?]$", s)) s <- paste0(s, ".")
  s
}

# ----- Risk of bias (Core GRADE Guide Fig 7-2) --------------------------------
.step3_reason_rob <- function(judgment, facts) {
  high <- as.integer(.step3_groups(
    .step3_fact_value(facts, "high_rob_studies"), "^([0-9]+) of ([0-9]+)"))
  n_high <- high[1L]
  n_total <- high[2L]
  weight  <- .step3_fact_value(facts, "high_rob_weight_share")
  w <- as.numeric(.step3_groups(weight, "^([0-9.]+)%"))
  w_paren <- if (is.na(w)) "" else sprintf(" (%s)", .step3_pct(w))
  w_text  <- if (is.na(w)) "a minority" else .step3_pct(w)
  manual  <- if (.step3_has_fact(facts, "manual_dominance") ||
                 .step3_has_fact(facts, "manual_substantial_difference")) {
    " (answered by the reviewer)"
  } else ""
  rated_down <- .grade_level_downgrade(judgment) < 0
  leaf <- .step3_leaf(facts)
  out <- if (identical(n_high, 0L)) {
    "No study is at high risk of bias: not rated down."
  } else if (identical(leaf, "pma-rob-leaf-ratedown")) {
    sprintf(paste0("High risk of bias studies carry most of the weight%s: ",
                   "all studies are used and certainty is %s."),
            w_paren, if (rated_down) "rated down" else "not rated down")
  } else if (identical(leaf, "pma-rob-leaf-lowonly")) {
    n_low <- if (is.na(n_total)) "" else sprintf("%d ", n_total - n_high)
    sprintf(paste0("Low and high risk of bias studies give different ",
                   "results: the analysis uses the %slow risk of bias ",
                   "studies only, and is not rated down."), n_low)
  } else if (identical(leaf, "pma-rob-leaf-all") &&
             grepl("not assessable", .step3_fact_value(facts, "fig2_branch"))) {
    sprintf(paste0("High risk of bias studies carry %s of the weight; they ",
                   "could not be compared with the rest: not rated down."),
            w_text)
  } else if (identical(leaf, "pma-rob-leaf-all")) {
    sprintf(paste0("High risk of bias studies carry %s of the weight and ",
                   "agree with the rest: not rated down."), w_text)
  } else {
    return("")
  }
  if (nzchar(manual)) out <- sub("[.]$", paste0(manual, "."), out)
  out
}

# ----- Inconsistency (Core GRADE 3 Fig 2) --------------------------------------
.step3_zone_shares <- function(facts) {
  zc <- .step3_fact_value(facts, "zone_counts")
  grab <- function(pattern) as.numeric(.step3_groups(zc, pattern))
  above <- grab("([0-9]+) above")
  below <- grab("([0-9]+) below")
  k     <- grab("k = ([0-9]+)")
  if (anyNA(c(above, below, k)) || k <= 0) return(NULL)
  c(above = 100 * above / k, below = 100 * below / k)
}

.step3_reason_inconsistency <- function(facts) {
  if (.step3_has_fact(facts, "rare_flow") ||
      grepl("^no", .step3_fact_value(facts, "i2_assessable"))) {
    return(paste0("Too few events to judge inconsistency from I\u00b2: not ",
                  "rated down automatically \u2014 inspect the forest plot."))
  }
  leaf <- .step3_leaf(facts)
  shares <- .step3_zone_shares(facts)
  both <- if (is.null(shares)) "" else
    sprintf(" (%s above vs %s below)", .step3_pct(shares[["above"]]),
            .step3_pct(shares[["below"]]))
  switch(leaf,
    "pma-incon-leaf-nodown1" = {
      i2 <- as.numeric(.step3_groups(.step3_fact_value(facts, "i2"),
                                     "([0-9.]+)"))
      sprintf("Study results are similar%s: not rated down.",
              if (is.na(i2)) "" else sprintf(" (I\u00b2 = %s)", .step3_pct(i2)))
    },
    "pma-incon-leaf-nodown2" = {
      share <- facts$numeric[facts$key == "zone_decision"]
      if (length(share) == 1L && !is.na(share)) {
        sprintf("%s of studies fall on the same side of the threshold: not rated down.",
                .step3_pct(100 * share))
      } else "Most studies fall on the same side of the threshold: not rated down."
    },
    "pma-incon-leaf-down1-scattered" = paste0(
      "Studies agree on direction but differ in the size of the effect: ",
      "rated down one level."),
    "pma-incon-leaf-nodown3" = sprintf(
      paste0("Studies fall on both sides of the threshold%s, explained by ",
             "a credible subgroup: not rated down."),
      both),
    "pma-incon-leaf-down2" = sprintf(
      "Studies fall on both sides of the threshold%s: rated down two levels.",
      both),
    "")
}

# ----- Imprecision (Core GRADE 2 Fig 4) ----------------------------------------
# "observed N / target T <unit>" from the ois fact, as words, or "".
.step3_ois_numbers <- function(facts) {
  m <- .step3_groups(.step3_fact_value(facts, "ois"),
    "observed ([0-9][0-9,.]*) / target ([0-9][0-9,.]*) ?(\\S*)")
  if (!anyNA(m)) {
    unit <- if (grepl("^event", m[3L])) "events" else "participants"
    return(list(unit = unit, text = sprintf("%s of %s needed", m[1L], m[2L])))
  }
  n800 <- .step3_groups(.step3_fact_value(facts, "fig4_path"),
                        "total N = ([0-9]+)")
  if (is.na(n800)) return(NULL)
  list(unit = "participants", text = sprintf("%s of 800 needed", n800))
}

.step3_reason_imprecision <- function(facts) {
  leaf <- .step3_leaf(facts)
  head <- paste0("The interval is clear of the threshold, but the effect is ",
                 "implausibly large, so the sample size was checked: ")
  n <- .step3_ois_numbers(facts)
  enough <- function(word, tail) {
    if (is.null(n)) sprintf("%s%s participants, %s.", head, word, tail)
    else sprintf("%s%s %s (%s), %s.", head, word, n$unit, n$text, tail)
  }
  switch(leaf,
    "pma-impre-leaf-nodown-moderate" = paste0(
      "The confidence interval stays on one side of the threshold: not ",
      "rated down."),
    "pma-impre-leaf-down1" = paste0(
      "The confidence interval crosses the threshold, so the effect could be ",
      "important or trivial: rated down one level."),
    "pma-impre-leaf-down2-both" = paste0(
      "The confidence interval includes both important benefit and ",
      "important harm: rated down two levels."),
    "pma-impre-leaf-nodown-ois" = {
      if (grepl("could not be computed", .step3_fact_value(facts, "fig4_path"))) {
        paste0("The interval is clear of the threshold, but the effect is ",
               "implausibly large; the sample size could not be checked: ",
               "not rated down.")
      } else enough("enough", "not rated down")
    },
    "pma-impre-leaf-down1-ois" = enough("too few", "rated down one level"),
    "pma-impre-leaf-down2-ois" = enough("far too few", "rated down two levels"),
    "")
}

# ----- Publication bias (Core GRADE Guide Fig 9-1) ------------------------------
.step3_reason_pubias <- function(facts, notes) {
  notes  <- .step3_text(notes)
  manual <- grepl("Q3 (manual)", notes, fixed = TRUE)
  no_test <- if (.step3_has_fact(facts, "rare_flow")) {
    "Too few events for a statistical test"
  } else "Fewer than 10 studies, so no statistical test"
  switch(.step3_leaf(facts),
    "pma-pubias-leaf-nodown-q0" = paste0(
      "The pooled effect is not an important effect, so publication bias ",
      "could not change the conclusion: not rated down."),
    "pma-pubias-leaf-down1-q1" = paste0(
      "Most or all studies are small and industry sponsored: rated down one ",
      "level."),
    "pma-pubias-leaf-nodown-registry" = paste0(
      "The trial registries were judged complete: not rated down."),
    "pma-pubias-leaf-down1-q3" = if (manual) {
      "The funnel plot looks asymmetric (visual judgment): rated down one level."
    } else "Egger's test shows funnel-plot asymmetry: rated down one level.",
    "pma-pubias-leaf-nodown-q3" = if (grepl("Egger's test could not be computed",
                                            notes, fixed = TRUE)) {
      paste0("Egger's test could not be computed, so publication bias was not ",
             "formally assessed: not rated down (assumed), and a qualitative ",
             "assessment is needed.")
    } else if (manual) {
      "The funnel plot shows no clear asymmetry (visual judgment): not rated down."
    } else "Egger's test shows no clear funnel-plot asymmetry: not rated down.",
    "pma-pubias-leaf-down1-q4" = sprintf(
      "%s; unpublished studies were found: rated down one level.", no_test),
    "pma-pubias-leaf-nodown-q4" = if (grepl("assumed 'no'", notes,
                                            fixed = TRUE)) {
      sprintf(paste0("%s; unpublished studies were not asked about and are ",
                     "assumed absent: not rated down (assumed)."),
              no_test)
    } else sprintf("%s; no unpublished studies reported: not rated down.",
                   no_test),
    "")
}

# ----- Indirectness (Core GRADE Guide Fig 8-2) ----------------------------------
STEP3_INDIR_REASON_WORDS <- c(
  dissimilar           = "differs from the question",
  very_dissimilar      = "differs greatly from the question",
  different_definition = "different definition or time frame",
  surrogate_close      = "surrogate outcome",
  surrogate_far        = "surrogate outcome, far from the one that matters"
)

.step3_reason_indirectness <- function(subdomains) {
  if (is.null(subdomains) || !is.data.frame(subdomains) ||
      nrow(subdomains) == 0L) {
    return("Rated on the overall rating; no PICO answer was given.")
  }
  levels <- unname(STEP3_INDIR_ANSWER_TO_LEVEL[subdomains$judgment])
  worst  <- step3_indir_worst_case(levels)
  if (is.null(worst) || identical(worst, "not_serious")) {
    return("None of the four PICO answers raises a concern: not rated down.")
  }
  hit <- which(levels == worst)
  words <- unname(STEP3_INDIR_REASON_WORDS[subdomains$judgment[hit]])
  sprintf("Rated down because of: %s.",
          paste0(subdomains$subdomain[hit], " (", words, ")",
                 collapse = "; "))
}

# The one sentence under a domain's verdict. `domain` is the grade_meta()
# domain name; `judgment` NULL means nothing is rated yet; `pending` means the
# reviewer has not finished the questions the domain is rated on.
step3_domain_reason <- function(domain, judgment, facts = NULL, notes = NULL,
                                override_rationale = NULL,
                                indir_subdomains = NULL, pending = FALSE) {
  if (isTRUE(pending)) {
    return("Not answered yet: work through the questions below.")
  }
  if (!nzchar(.step3_text(judgment))) {
    return("Not rated yet: run the analysis and set a threshold.")
  }
  rationale <- .step3_text(override_rationale)
  if (nzchar(rationale)) {
    return(.step3_close(paste0("Set by the reviewer: ", rationale)))
  }
  out <- switch(domain,
    "Risk of bias"     = .step3_reason_rob(judgment, facts),
    "Inconsistency"    = .step3_reason_inconsistency(facts),
    "Imprecision"      = .step3_reason_imprecision(facts),
    "Publication bias" = .step3_reason_pubias(facts, notes),
    "Indirectness"     = .step3_reason_indirectness(indir_subdomains),
    "")
  if (nzchar(.step3_text(out))) return(out)
  sprintf("%s. The reasoning is under Decision below.",
          pma_judgment_label(judgment))
}
