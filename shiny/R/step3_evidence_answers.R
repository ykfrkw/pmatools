# step3_evidence_answers.R - section 2 models for Indirectness and
# Publication bias
#
# The companion of R/step3_evidence.R, for the two domains whose "evidence at
# a glance" is not only the rating's facts. Indirectness is decided by the
# reviewer's four PICO answers, so its picture is those answers and the leaf
# each one reached. Publication bias is decided by a wizard whose numbers (k,
# Egger's test, trim-and-fill) are computed by R/step3_pubias.R; the picture
# is a small funnel drawn from the study estimates it tests.
#
# What it reads: the answers data frame step3_server()'s indir_subdomains()
# builds (subdomain / judgment / rationale), STEP3_INDIR_* (R/step3_grade.R),
# and the values step3_pubias_server() hands back (k, the Egger list, the
# trim-and-fill fit) plus the analysis the domain is rated on. What it
# produces: the same list(tiles =, visual =) shape as R/step3_evidence.R,
# rendered by R/step3_evidence_ui.R.
#
# THE RULE FOR A NEW HELPER: a section 2 model belongs here when it reads the
# reviewer's answers or the publication-bias wizard; one built only from the
# rated object's facts belongs in R/step3_evidence.R. Pure, like that file:
# tests/testthat/test-domain-evidence.R calls it without Shiny.

# What a GRADE level means on a PICO row, in the reviewer's words.
STEP3_INDIR_LEAF_LABELS <- c(
  not_serious  = "Do not rate down",
  serious      = "Rate down once",
  very_serious = "Rate down twice"
)

# One row per PICO element, answered or not. `answers` is the data frame
# indir_subdomains() returns, or NULL when nothing is answered.
step3_evidence_indir <- function(answers) {
  labels <- c(STEP3_INDIR_PIC_ANSWERS, STEP3_INDIR_OUTCOME_ANSWERS)
  rows <- lapply(names(STEP3_INDIR_SUBDOMAINS), function(element) {
    code <- if (is.data.frame(answers)) {
      answers$judgment[answers$subdomain == element]
    }
    code <- if (length(code)) as.character(code[1L]) else NA_character_
    level <- if (!is.na(code)) unname(STEP3_INDIR_ANSWER_TO_LEVEL[code])
             else NA_character_
    list(element = element, letter = substr(element, 1L, 1L),
         answer = if (!is.na(code) && code %in% labels) {
           sub(" \\(reason required\\)$", "", names(labels)[labels == code][1L])
         } else "Not answered",
         level = level,
         leaf = if (!is.na(level)) STEP3_INDIR_LEAF_LABELS[[level]]
                else STEP3_EVIDENCE_DASH)
  })
  list(tiles = list(), visual = list(type = "pico", rows = rows))
}

# Publication bias. `k` is the effective k the wizard gates on, `egger` the
# list(feasible, p, asymmetric) it computes, `unpublished` the wizard's
# answer ("yes" / "no" / NULL) and `reached_q4` whether the route asks it,
# `trimfill` the meta::trimfill() fit or NULL, `meta` the rated analysis.
step3_evidence_pubias <- function(k, egger = NULL, unpublished = NULL,
                                  reached_q4 = FALSE, trimfill = NULL,
                                  meta = NULL) {
  k <- suppressWarnings(as.integer(k %||% NA)[1L])
  testable <- is.finite(k) && k >= STEP3_PUBIAS_MIN_K
  p <- if (isTRUE(egger$feasible)) egger$p else NA_real_
  unp <- as.character(unpublished %||% "")[1L]
  ratio <- .ev_is_ratio(meta$sm)
  shift <- NULL
  shift_note <- "reference only"
  if (!is.null(trimfill) && !is.null(meta)) {
    k_imp <- as.integer(length(trimfill$TE) - length(meta$TE))
    te0 <- suppressWarnings(as.numeric(meta$TE.random)[1L])
    te1 <- suppressWarnings(as.numeric(trimfill$TE.random)[1L])
    if (is.finite(te0) && is.finite(te1)) {
      shown0 <- .ev_num(.ev_display(te0, ratio))
      shown1 <- .ev_num(.ev_display(te1, ratio))
      shift <- paste0(k_imp, " added; pooled ", shown0, " → adjusted ",
                      shown1)
      # Under a C locale (the test runner) paste0 drops the UTF-8 mark on
      # the arrow; the bytes are UTF-8, so say so.
      Encoding(shift) <- "UTF-8"
      # meta::trimfill() refits the studies' own estimates by inverse
      # variance, so with nothing imputed a gap is the refit, not bias.
      if (k_imp == 0L && !identical(shown0, shown1)) {
        shift_note <- paste("reference only; nothing was imputed, so the",
                            "difference is trim-and-fill refitting the model",
                            "(inverse variance), not missing studies")
      }
    }
  }
  tiles <- list(
    .ev_tile("Studies (k)", if (is.finite(k)) as.character(k),
             note = if (!is.finite(k)) "no analysis"
                    else if (testable) "enough for a funnel test"
                    else sprintf("%d or more needed for a funnel test",
                                 STEP3_PUBIAS_MIN_K)),
    .ev_tile("Egger's test", .ev_p(p),
             note = if (!testable) "not computed: too few studies"
                    else if (!is.finite(p)) "could not be computed"),
    .ev_tile("Unpublished studies documented",
             if (unp %in% c("yes", "no")) c(yes = "Yes", no = "No")[[unp]],
             note = if (!(unp %in% c("yes", "no"))) {
               if (isTRUE(reached_q4)) "not answered yet"
               else "not asked on this route"
             }),
    .ev_tile("Trim-and-fill", shift,
             note = if (is.null(shift)) {
               if (!testable) "not run: too few studies" else "not available"
             } else shift_note)
  )
  # Below the k gate the figure never asks the funnel question, so a funnel
  # whose legend talks about that question would mislead.
  visual <- if (testable) step3_funnel_model(meta) else {
    list(type = "none", reason = sprintf(
      "No funnel plot: the funnel test needs %d or more studies%s.",
      STEP3_PUBIAS_MIN_K, if (is.finite(k)) sprintf(" (k = %d)", k) else ""))
  }
  list(tiles = tiles, visual = visual)
}

# The points of a funnel plot: each study's estimate against its standard
# error, the pooled estimate, and the pseudo 95% limits around it. Drawn
# small, as an orientation; the full funnel is the image in section 3.
step3_funnel_model <- function(meta) {
  te <- suppressWarnings(as.numeric(meta$TE))
  se <- suppressWarnings(as.numeric(meta$seTE))
  if (!length(te) || length(te) != length(se)) {
    return(list(type = "none", reason = "No study estimates to plot."))
  }
  ok <- is.finite(te) & is.finite(se) & se > 0
  if (!any(ok)) {
    return(list(type = "none", reason = "No study estimates to plot."))
  }
  pooled <- suppressWarnings(as.numeric(
    if (isFALSE(meta$random)) meta$TE.common else meta$TE.random)[1L])
  list(type = "funnel", te = te[ok], se = se[ok],
       pooled = if (is.finite(pooled)) pooled else stats::median(te[ok]),
       se_max = max(se[ok]), log = .ev_is_ratio(meta$sm))
}
