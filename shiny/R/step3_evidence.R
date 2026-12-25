# step3_evidence.R - the numbers behind each domain verdict, as plain models
#
# Section 2 of every domain page ("The evidence at a glance") shows two to
# four stat tiles and one compact picture. This file builds what they show,
# and nothing else: one pure function per domain returning
# list(tiles =, visual =). A tile is list(label, value, note, term) - `term`
# a glossary key for the label, `note` the short reason when `value` is the
# dash. The visual is a list whose `type` the renderer in
# R/step3_evidence_ui.R switches on.
#
# What it reads: facts the rating already recorded (the domain_facts()
# tibble of the rated object: key / label / value / numeric), the rated
# object's own fields (meta, threshold_internal, rob_analysis_set) and, for
# Indirectness and Publication bias, the reviewer's current answers and the
# wizard's own computed values. It never recomputes a judgment: where a fact
# was not recorded on the route the rating took, the tile shows the dash and
# says why, rather than working the number out a second way that could
# disagree with the verdict above it.
#
# THE RULE FOR A NEW HELPER: it belongs here when it turns something the app
# already has into a number or a shape for section 2. Markup belongs in
# R/step3_evidence_ui.R; wording about WHY a branch was taken in
# R/step3_reason.R. Everything here is pure;
# tests/testthat/test-domain-evidence.R calls it without Shiny.

STEP3_EVIDENCE_DASH <- "\u2014"

# ----- Reading facts --------------------------------------------------------

.ev_fact <- function(facts, key, field = "value") {
  if (!is.data.frame(facts) || !all(c("key", field) %in% names(facts))) {
    return(NULL)
  }
  v <- facts[[field]][facts$key == key]
  if (!length(v) || is.na(v[1L])) return(NULL)
  v[1L]
}

# The first number captured by `pattern` in a fact's text, or NA.
.ev_capture <- function(text, pattern, group = 1L) {
  if (is.null(text)) return(NA_real_)
  m <- regmatches(text, regexec(pattern, text, perl = TRUE))[[1L]]
  if (length(m) <= group) return(NA_real_)
  suppressWarnings(as.numeric(m[group + 1L]))
}

.ev_tile <- function(label, value = NULL, note = NULL, term = NULL) {
  ok <- !is.null(value) && length(value) == 1L && !is.na(value) &&
    nzchar(value)
  list(label = label, value = if (ok) as.character(value) else
         STEP3_EVIDENCE_DASH,
       note = note, term = term, available = ok)
}

.ev_pct <- function(x) if (is.finite(x)) sprintf("%.0f%%", 100 * x) else NULL
# Three decimals: two would print Egger's p = 0.046 as "p = 0.05" beside a
# verdict that judged it significant at 0.05.
.ev_p <- function(p) {
  if (!is.finite(p)) return(NULL)
  if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)
}
# A count with thousands separators; format() would print 300000 as 3e+05.
.ev_count <- function(x) formatC(as.numeric(x), format = "d", big.mark = ",")

.ev_is_ratio <- function(sm) {
  !is.null(sm) && length(sm) && as.character(sm[1L]) %in%
    c("OR", "RR", "HR", "RoM", "IRR")
}
# An analysis-scale value on the scale a reader reads it on.
.ev_display <- function(x, ratio) if (ratio) exp(x) else x
.ev_num <- function(x) {
  if (!is.finite(x)) return("NA")
  formatC(x, digits = 2, format = "f")
}

# ----- Risk of bias ----------------------------------------------------------

step3_evidence_rob <- function(facts, analysis_set = "all") {
  high_txt <- .ev_fact(facts, "high_rob_studies")
  n_high <- .ev_capture(high_txt, "^(\\d+) of (\\d+)", 1L)
  k_all  <- .ev_capture(high_txt, "^(\\d+) of (\\d+)", 2L)
  weight_txt <- .ev_fact(facts, "high_rob_weight_share")
  share <- suppressWarnings(as.numeric(
    .ev_fact(facts, "high_rob_weight_share", "numeric") %||% NA_real_))
  gate <- .ev_capture(weight_txt, "dominance threshold (\\d+(\\.\\d+)?)%") / 100
  # "not computable" first: that text goes on to name the count share it
  # could not fall back to either.
  basis <- if (is.null(weight_txt)) "none"
           else if (grepl("^not computable", weight_txt)) "none"
           else if (grepl("count share", weight_txt, fixed = TRUE)) "count"
           else "weight"
  p_sub <- suppressWarnings(as.numeric(
    .ev_fact(facts, "subgroup_test", "numeric") %||% NA_real_))
  no_high <- isTRUE(n_high == 0)

  tiles <- list(
    .ev_tile("High risk of bias studies",
             if (is.finite(n_high) && is.finite(k_all))
               sprintf("%d of %d", as.integer(n_high), as.integer(k_all)),
             note = if (is.null(high_txt)) "not recorded for this rating"),
    .ev_tile(if (identical(basis, "count")) "Share by count"
             else "Share of the weight",
             if (basis != "none") .ev_pct(share),
             note = if (no_high) "no high risk of bias studies"
                    else if (basis == "none") "weights could not be computed"
                    else if (is.finite(gate))
                      sprintf("dominance cut-off %s", .ev_pct(gate)),
             term = "dominance"),
    .ev_tile("Subgroup test, high vs low", .ev_p(p_sub),
             note = if (!is.finite(p_sub)) {
               if (no_high) "nothing to compare"
               else "not reached on this route"
             }),
    .ev_tile("Analysis set",
             if (identical(analysis_set, "low_only")) "Low risk of bias only"
             else "All studies")
  )
  visual <- if (basis != "none" && is.finite(share)) {
    list(type = "weight_bar", share = share,
         gate = if (is.finite(gate)) gate else NA_real_,
         dominated = is.finite(gate) && share >= gate, basis = basis)
  } else {
    list(type = "none",
         reason = if (no_high) "No study is at high risk of bias."
                  else "The weight share was not recorded for this rating.")
  }
  list(tiles = tiles, visual = visual)
}

# ----- Inconsistency ---------------------------------------------------------

# `meta` is the analysis the domain was rated on (the rated object's $meta).
step3_evidence_incon <- function(facts, meta = NULL) {
  ratio <- .ev_is_ratio(meta$sm)
  lo <- suppressWarnings(as.numeric(meta$lower.predict %||% NA)[1L])
  hi <- suppressWarnings(as.numeric(meta$upper.predict %||% NA)[1L])
  pi_txt <- if (is.finite(lo) && is.finite(hi)) {
    sprintf("%s to %s", .ev_num(.ev_display(lo, ratio)),
            .ev_num(.ev_display(hi, ratio)))
  }
  k <- suppressWarnings(as.integer(meta$k %||% NA)[1L])
  rare <- !is.null(.ev_fact(facts, "rare_flow"))
  tiles <- list(
    .ev_tile("I\u00b2", .ev_fact(facts, "i2"), term = "i2",
             note = if (rare) "withdrawn on a rare-event analysis"
                    else "not recorded for this rating"),
    .ev_tile("\u03c4\u00b2", .ev_fact(facts, "tau2"), term = "tau2",
             note = "not recorded for this rating"),
    .ev_tile("Studies (k)", if (is.finite(k)) as.character(k),
             note = "no analysis"),
    .ev_tile("Prediction interval", pi_txt, term = "prediction_interval",
             note = "needs 3 or more studies and a random-effects model")
  )
  for (i in seq_along(tiles)) {
    if (tiles[[i]]$available) tiles[[i]]["note"] <- list(NULL)
  }
  zone_txt <- .ev_fact(facts, "zone_counts")
  pat3 <- "(\\d+) above, (\\d+) within, (\\d+) below"
  pat2 <- "(\\d+) above, (\\d+) below"
  counts <- if (!is.null(zone_txt) && grepl(pat3, zone_txt, perl = TRUE)) {
    vapply(1:3, function(g) .ev_capture(zone_txt, pat3, g), numeric(1))
  } else if (!is.null(zone_txt) && grepl(pat2, zone_txt, perl = TRUE)) {
    c(.ev_capture(zone_txt, pat2, 1L), 0, .ev_capture(zone_txt, pat2, 2L))
  }
  visual <- if (!is.null(counts) && all(is.finite(counts)) && sum(counts) > 0) {
    list(type = "zone_bar",
         counts = stats::setNames(as.integer(counts),
                                  c("above", "within", "below")),
         has_band = grepl(pat3, zone_txt, perl = TRUE))
  } else {
    path <- .ev_fact(facts, "flow_path") %||% ""
    list(type = "none", reason = if (rare) {
      "The zone tally is not run on a rare-event analysis."
    } else if (grepl("pma-incon-edge-step1-no", path, fixed = TRUE)) {
      paste0("Not needed: I\u00b2 did not show important heterogeneity, so ",
             "the study estimates were not sorted by zone.")
    } else {
      "The zone tally was not recorded for this rating."
    })
  }
  list(tiles = tiles, visual = visual)
}

# ----- Imprecision -----------------------------------------------------------

# `g` is the rated object. The interval is read off the `confidence_interval`
# fact, which is the interval the rating judged; the point estimate and the
# threshold off the object it was judged on.
step3_evidence_impre <- function(facts, g = NULL) {
  ci_txt <- .ev_fact(facts, "confidence_interval")
  pat <- "\\[\\s*(-?[0-9.]+(e-?\\d+)?),\\s*(-?[0-9.]+(e-?\\d+)?)\\]"
  lo <- .ev_capture(ci_txt, pat, 1L)
  hi <- .ev_capture(ci_txt, pat, 3L)
  meta <- g$meta
  ratio <- .ev_is_ratio(meta$sm)
  est_internal <- if (isTRUE(meta$random) || is.null(meta$random)) {
    meta$TE.random
  } else meta$TE.common
  est <- suppressWarnings(as.numeric(est_internal %||% NA)[1L])
  est <- if (is.finite(est)) .ev_display(est, ratio) else NA_real_
  # The fact is rounded: a ratio lower bound of 0.004 reads "0.00", which a
  # log axis cannot place. Draw from the unrounded bound in that case.
  if (ratio && is.finite(lo) && lo <= 0) {
    lo_internal <- if (isTRUE(meta$random) || is.null(meta$random)) {
      meta$lower.random
    } else meta$lower.common
    lo <- suppressWarnings(exp(as.numeric(lo_internal %||% NA)[1L]))
  }
  thr <- suppressWarnings(as.numeric(g$threshold_internal %||% NA)[1L])
  if (identical(g$rating_target, "non_null_effect")) thr <- 0
  band <- if (is.finite(thr) && thr > 0) {
    # Both sides as rated. A side at 0 (no decrease can reach the threshold)
    # stays in the numbers and is left off the drawing by the log axis.
    sides <- g[["threshold_bounds"]] %||% c(-thr, thr)
    c(.ev_display(sides[1L], ratio), .ev_display(sides[2L], ratio))
  }
  ois_txt <- .ev_fact(facts, "ois")
  ois_pat <- "observed (\\d+) / target (\\d+) (\\S+)"
  obs <- .ev_capture(ois_txt, ois_pat, 1L)
  tgt <- .ev_capture(ois_txt, ois_pat, 2L)
  unit <- if (!is.null(ois_txt) && grepl(ois_pat, ois_txt, perl = TRUE)) {
    regmatches(ois_txt, regexec(ois_pat, ois_txt, perl = TRUE))[[1L]][4L]
  }
  ois_used <- identical(.ev_fact(facts, "ois_used"), "yes")
  tiles <- list(
    .ev_tile("95% confidence interval", ci_txt,
             note = if (is.null(ci_txt)) "not recorded for this rating"),
    .ev_tile("Threshold", if (!is.null(band))
               sprintf("%s and %s", .ev_num(min(band)), .ev_num(max(band))),
             note = if (is.null(band)) {
               if (isTRUE(thr == 0)) "rated against no effect" else "not set"
             }, term = "threshold"),
    .ev_tile(if (identical(unit, "events")) "Events vs OIS"
             else "Participants vs OIS",
             if (is.finite(obs) && is.finite(tgt))
               sprintf("%s of %s", .ev_count(obs), .ev_count(tgt)),
             note = if (!is.finite(obs)) "not computed on this route"
                    else if (!ois_used) "not used on this route",
             term = "ois")
  )
  visual <- if (is.finite(lo) && is.finite(hi) && (!ratio || (lo > 0))) {
    list(type = "number_line", lower = lo, upper = hi, estimate = est,
         null = if (ratio) 1 else 0, band = band, log = ratio,
         sm = as.character(meta$sm %||% "")[1L])
  } else {
    list(type = "none",
         reason = if (is.null(ci_txt)) {
           "The interval was not recorded for this rating."
         } else {
           "The interval reaches zero, which a ratio scale cannot draw."
         })
  }
  list(tiles = tiles, visual = visual)
}
