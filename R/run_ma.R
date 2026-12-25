# run_ma.R - Pairwise meta-analysis wrapper around {meta}
#
# Accepts a canonical long-format tibble (from ingest_data) and dispatches to
# meta::metabin (binary) or meta::metacont (continuous) with sensible defaults.

#' Run a pairwise meta-analysis
#'
#' @param data Canonical long-format data, typically from
#'   \code{\link{ingest_data}}: one row per study x arm with columns
#'   `studlab`, `treat`, `n`, plus `event` (binary) or `mean`/`sd` (continuous).
#'   An `outcome` column may name a different measurement scale per study --
#'   several scales pool fine under `sm = "SMD"` -- but no single `studlab` may
#'   carry more than one outcome, which would double-count that study.
#' @param outcome_type One of `"binary"` or `"continuous"`.
#' @param sm Effect measure. Binary: `"OR"` or `"RR"`. Continuous: `"SMD"`,
#'   `"MD"`, or `"RoM"`. Defaults: `"OR"` for binary, `"SMD"` for continuous.
#'   Matched case-insensitively, so the meta package's own `"ROM"` is accepted.
#' @param method Pooling method (binary only). One of `"Inverse"`, `"MH"`,
#'   `"Peto"`. Defaults: `"Inverse"` for OR, `"MH"` for RR.
#' @param method.tau Heterogeneity estimator. One of `"REML"` (default),
#'   `"PM"`, `"DL"`, `"SJ"`, `"ML"` or `"EB"`.
#' @param random,common Logical. Use random-effects (default `TRUE`) and/or
#'   common-effects (default `FALSE`) pooling.
#' @param hakn Hartung-Knapp-Sidik-Jonkman adjustment. NULL (default) uses
#'   `TRUE` if k >= 3, else `FALSE`, where k counts the studies that can be
#'   pooled rather than the rows supplied (a double-zero trial contributes no
#'   odds ratio). `TRUE` and `FALSE` are honoured as given;
#'   `TRUE` below k = 3 warns, because the interval it produces is very wide.
#' @param prediction Compute 95 percent prediction interval. NULL (default) uses
#'   `TRUE` if k >= 3, else `FALSE`, on the same count of pooled studies.
#' @param incr Continuity correction for zero events (binary). Default 0.5.
#' @param subgroup Optional column name in `data` for subgroup analysis.
#'   A `score_type` column, when `data` carries one, is read without being
#'   named: it says whether each continuous study reported endpoint
#'   (`"endpoint"`) or change-from-baseline (`"change"`) scores, and is
#'   attached to the result as `attr(, "pmatools_score_type")` for the Summary
#'   of Findings (see \code{\link{sof_table}}). It does not change the fit.
#' @param experimental_label,control_label Values of `treat` identifying the
#'   intervention (experimental) and comparator (control) arms. Supplied values
#'   must exist in `data$treat` and be distinct. If NULL, the function looks
#'   for `"experimental"`/`"control"` first; with exactly two other treat
#'   values it falls back to alphabetical assignment (first = control,
#'   second = experimental) and emits a warning, because the effect direction
#'   depends on this choice. When one label is supplied, the other is the
#'   remaining value of a two-value `treat`, or the arm literally named
#'   `"control"` / `"experimental"`; anything else aborts and asks for both.
#'
#' @return An object of class `meta` (from the \{meta\} package).
#'
#' @export
run_ma <- function(data,
                   outcome_type = c("binary", "continuous"),
                   sm           = NULL,
                   method       = NULL,
                   method.tau   = c("REML", "PM", "DL", "SJ", "ML", "EB"),
                   random       = TRUE,
                   common       = FALSE,
                   hakn         = NULL,
                   prediction   = NULL,
                   incr         = 0.5,
                   subgroup     = NULL,
                   experimental_label = NULL,
                   control_label      = NULL) {
  outcome_type <- match.arg(outcome_type)
  method.tau   <- match.arg(method.tau)

  # A continuous review whose studies each measured depression on a different
  # scale carries one outcome label per study, and pooling all of them under
  # SMD is the whole point of the measure. What cannot be pooled is the same
  # study appearing under two outcomes: that study would be counted twice.
  .abort_on_multi_outcome_studies(data)

  if (is.null(sm)) {
    sm <- if (outcome_type == "binary") "OR" else "SMD"
  }

  # Validate sm. {meta} spells a ratio of means "ROM"; accept any case and
  # validate pmatools' spelling (R/sm_names.R).
  sm <- .canon_sm(sm)
  valid_sm <- if (outcome_type == "binary") c("OR", "RR") else c("SMD", "MD", "RoM")
  if (!sm %in% valid_sm) {
    rlang::abort(sprintf(
      "sm = '%s' is not valid for outcome_type = '%s'. Use one of: %s",
      sm, outcome_type, paste(valid_sm, collapse = ", ")
    ))
  }

  # Pivot long -> wide for {meta}
  wide <- .long_to_wide(data, experimental_label, control_label)

  k <- nrow(wide)
  if (k < 1) {
    rlang::abort("run_ma: at least one study is required.")
  }

  # The k >= 3 rules below are about the studies that are POOLED, not the rows
  # supplied: a double-zero trial under an odds ratio, or a trial without an
  # SD, is in the table and contributes no estimate. Counting it switched the
  # Hartung-Knapp interval on for what was really a two-study pool.
  k <- .poolable_k(wide, outcome_type, sm, method, incr)

  # Auto-defaults
  hakn_forced_on <- isTRUE(hakn)
  if (is.null(hakn))       hakn       <- (k >= 3 && random)
  if (is.null(prediction)) prediction <- (k >= 3 && random)
  # The caller overrode the k >= 3 rule, so the request is honoured -- but the
  # Hartung-Knapp t quantile below three studies is large enough to make the
  # interval close to uninformative, and that is worth saying out loud.
  if (hakn_forced_on && k < 3) {
    rlang::warn(sprintf(
      paste0(
        "hakn = TRUE was requested with k = %d. The Hartung-Knapp confidence ",
        "interval is very wide with fewer than three pooled studies; it has ",
        "been applied as asked."
      ),
      k
    ))
  }

  # Subgroup vector
  subgroup_vec <- NULL
  if (!is.null(subgroup)) {
    if (!subgroup %in% names(data)) {
      rlang::abort(sprintf("Subgroup column '%s' not found in data.", subgroup))
    }
    # subgroup is per-study; pick from experimental rows of original data
    sub_lookup <- data[, c("studlab", subgroup), drop = FALSE]
    sub_lookup <- sub_lookup[!duplicated(sub_lookup$studlab), ]
    subgroup_vec <- sub_lookup[[subgroup]][match(wide$studlab, sub_lookup$studlab)]
  }

  score_type_vec <- if (outcome_type == "continuous") {
    .score_type_by_study(data, wide$studlab)
  } else NULL

  if (outcome_type == "binary") {
    if (is.null(method)) {
      method <- if (sm == "OR") "Inverse" else "MH"
    }
    if (!method %in% c("Inverse", "MH", "Peto")) {
      rlang::abort("method must be one of 'Inverse', 'MH', 'Peto'.")
    }
    args <- list(
      event.e = wide$event_e,
      n.e     = wide$n_e,
      event.c = wide$event_c,
      n.c     = wide$n_c,
      studlab = wide$studlab,
      sm         = sm,
      method     = method,
      method.tau = method.tau,
      random     = random,
      common     = common,
      method.random.ci = if (isTRUE(hakn)) "HK" else "classic",
      prediction = prediction,
      incr       = incr
    )
    if (!is.null(subgroup_vec)) args$subgroup <- subgroup_vec
    return(do.call(meta::metabin, args))
  }

  # Continuous
  args <- list(
    n.e     = wide$n_e,
    mean.e  = wide$mean_e,
    sd.e    = wide$sd_e,
    n.c     = wide$n_c,
    mean.c  = wide$mean_c,
    sd.c    = wide$sd_c,
    studlab = wide$studlab,
    sm         = sm,
    method.tau = method.tau,
    random     = random,
    common     = common,
    method.random.ci = if (isTRUE(hakn)) "HK" else "classic",
    prediction = prediction
  )
  if (!is.null(subgroup_vec)) args$subgroup <- subgroup_vec
  ma <- do.call(meta::metacont, args)
  if (!is.null(score_type_vec)) attr(ma, "pmatools_score_type") <- score_type_vec
  ma
}

# --------------------------------------------------------------------------
# How many of the supplied studies {meta} can pool
# --------------------------------------------------------------------------
# Asked of {meta} itself, by a throwaway common-effect fit, because the answer
# depends on the measure and method (a double-zero trial drops out of an odds
# ratio but not out of a risk difference). Warns once, naming the studies that
# drop out: {meta} leaves them in the table with an empty estimate and says
# nothing. When the throwaway fit fails, the row count is returned and the
# real fit below reports the error in its own words.
.poolable_k <- function(wide, outcome_type, sm, method, incr) {
  n_rows <- nrow(wide)
  probe <- tryCatch(suppressWarnings(suppressMessages(
    if (outcome_type == "binary") {
      meta::metabin(
        event.e = wide$event_e, n.e = wide$n_e,
        event.c = wide$event_c, n.c = wide$n_c, studlab = wide$studlab,
        sm = sm, method = method %||% (if (sm == "OR") "Inverse" else "MH"),
        incr = incr, common = TRUE, random = FALSE)
    } else {
      meta::metacont(
        n.e = wide$n_e, mean.e = wide$mean_e, sd.e = wide$sd_e,
        n.c = wide$n_c, mean.c = wide$mean_c, sd.c = wide$sd_c,
        studlab = wide$studlab, sm = sm, common = TRUE, random = FALSE)
    })), error = function(e) NULL)
  k <- suppressWarnings(as.integer(probe$k %||% NA_integer_))
  if (length(k) != 1L || is.na(k)) return(n_rows)

  if (k < n_rows) {
    dropped <- if (length(probe$TE) == n_rows) {
      wide$studlab[!is.finite(probe$TE)]
    } else character(0)
    rlang::warn(sprintf(
      paste0("%d of %d studies contribute no estimate and are not pooled%s. ",
             "The usual reasons are no events in either arm, or a missing ",
             "mean, SD or event count."),
      n_rows - k, n_rows,
      if (length(dropped)) {
        paste0(": ", paste(utils::head(dropped, 5L), collapse = ", "),
               if (length(dropped) > 5L) ", ..." else "")
      } else ""),
      class = "pmatools_studies_not_pooled")
  }
  k
}

# --------------------------------------------------------------------------
# Endpoint or change-from-baseline, per study
# --------------------------------------------------------------------------
# The Summary of Findings fills "With control" for a mean difference only from
# control arms that reported ENDPOINT scores (.control_endpoint_reference(),
# sof_table.R): a pooled average of endpoint and change scores is not a value
# any patient has. This reads the optional `score_type` column into one value
# per study, named by studlab so a low-RoB refit -- which keeps a subset of the
# studies -- can still look its studies up.
#
# Blank / NA means "not stated" and keeps the study out of the reference, as
# does an absent column (NULL is returned and the cells stay empty). Any other
# word aborts: a misspelt "endpiont" read as "not stated" would silently drop a
# study from the reference. Arms of one study that disagree abort for the same
# reason -- there is no rule for which of the two to believe.
PMA_SCORE_TYPES <- c("endpoint", "change")

.score_type_by_study <- function(data, studlab) {
  if (!"score_type" %in% names(data)) return(NULL)
  raw <- tolower(trimws(as.character(data$score_type)))
  raw[is.na(raw) | !nzchar(raw)] <- NA_character_

  bad <- setdiff(unique(raw[!is.na(raw)]), PMA_SCORE_TYPES)
  if (length(bad) > 0L) {
    rlang::abort(sprintf(
      paste0("run_ma(): the score_type column holds %s. Use \"endpoint\" or ",
             "\"change\" (change from baseline), or leave the cell blank."),
      paste0("\"", bad, "\"", collapse = ", ")))
  }

  labs <- as.character(data$studlab)
  per_study <- tapply(raw, labs, function(v) unique(v[!is.na(v)]),
                      simplify = FALSE)
  conflict <- names(per_study)[lengths(per_study) > 1L]
  if (length(conflict) > 0L) {
    rlang::abort(sprintf(
      paste0("run_ma(): the arms of %s disagree on score_type. One study ",
             "reports one kind of score; give both arms the same value."),
      paste(utils::head(conflict, 5L), collapse = ", ")))
  }

  out <- vapply(as.character(studlab), function(s) {
    v <- per_study[[s]]
    if (length(v) == 0L) NA_character_ else v
  }, character(1))
  names(out) <- as.character(studlab)
  out
}

# --------------------------------------------------------------------------
# One outcome per study
# --------------------------------------------------------------------------
# Naming several outcomes across the data set is legitimate (one measurement
# scale per study, pooled as SMD); naming several for one study is not.
# .long_to_wide()'s "exactly one intervention and one control arm" check would
# also stop it, but only with a message about arms, which is not the problem.
.abort_on_multi_outcome_studies <- function(data) {
  if (!all(c("outcome", "studlab") %in% names(data))) return(invisible(NULL))

  outcome_labels <- as.character(data$outcome)
  named <- !is.na(outcome_labels) & nzchar(outcome_labels)
  if (!any(named)) return(invisible(NULL))

  outcomes_per_study <- tapply(
    outcome_labels[named],
    as.character(data$studlab)[named],
    function(labels) length(unique(labels))
  )
  offenders <- names(outcomes_per_study)[outcomes_per_study > 1]
  if (length(offenders) == 0) return(invisible(NULL))

  max_listed <- 5L
  listed <- paste(utils::head(offenders, max_listed), collapse = ", ")
  if (length(offenders) > max_listed) {
    listed <- sprintf("%s, and %d more", listed,
                      length(offenders) - max_listed)
  }
  rlang::abort(sprintf(
    paste0(
      "run_ma() received more than one outcome for the same study (%s). ",
      "Each study may contribute only once, so reduce the data to one ",
      "outcome per study before calling run_ma()."
    ),
    listed
  ))
}

# --------------------------------------------------------------------------
# Which random-effects CI a fitted object actually used
# --------------------------------------------------------------------------
# {meta} keeps `hakn` as a legacy alias of `method.random.ci`, so the field the
# pooling is really controlled by is the one to read.
.uses_hartung_knapp <- function(meta_obj) {
  ci <- meta_obj$method.random.ci
  if (is.null(ci) || length(ci) == 0) return(isTRUE(meta_obj$hakn))
  identical(as.character(ci)[1], "HK")
}

# --------------------------------------------------------------------------
# The missing one of two arm labels
# --------------------------------------------------------------------------
# Exactly one label was supplied. With two treat values the other is what is
# left. With more, the only safe guess is an arm literally called "control" or
# "experimental" (whichever is missing); otherwise there are several candidates
# and no rule for choosing, so it aborts. ingest_data() uses the same rule.
.complete_arm_labels <- function(treats, experimental_label, control_label) {
  treats       <- unique(as.character(treats[!is.na(treats)]))
  need_control <- is.null(control_label)
  supplied     <- if (need_control) experimental_label else control_label
  default      <- if (need_control) "control" else "experimental"
  others       <- setdiff(treats, supplied)
  other <- if (length(others) == 1L) {
    others
  } else if (default %in% others) {
    default
  } else {
    rlang::abort(sprintf(
      paste0("Only %s = '%s' was supplied and the other arm cannot be ",
             "inferred: the remaining treat values are %s. Specify ",
             "experimental_label and control_label."),
      if (need_control) "experimental_label" else "control_label", supplied,
      if (length(others)) paste(others, collapse = ", ") else "none"))
  }
  if (need_control) list(experimental = supplied, control = other)
  else              list(experimental = other,    control = supplied)
}

# --------------------------------------------------------------------------
# Long -> wide pivot for {meta} input
# --------------------------------------------------------------------------
.long_to_wide <- function(data, experimental_label = NULL, control_label = NULL) {
  if (!all(c("studlab", "treat", "n") %in% names(data))) {
    rlang::abort("data must have columns 'studlab', 'treat', 'n'.")
  }

  treats <- unique(data$treat)

  # Validate user-supplied arm labels (exist in data, distinct)
  for (lbl in list(list(experimental_label, "experimental_label"),
                   list(control_label,      "control_label"))) {
    if (!is.null(lbl[[1]]) && !lbl[[1]] %in% treats) {
      rlang::abort(sprintf(
        "%s = '%s' not found in treat values: %s.",
        lbl[[2]], lbl[[1]], paste(treats, collapse = ", ")
      ))
    }
  }
  if (!is.null(experimental_label) && !is.null(control_label) &&
      identical(experimental_label, control_label)) {
    rlang::abort(
      "experimental_label and control_label must be distinct treat values."
    )
  }

  # One label supplied: fill in only the missing one, never replace the one the
  # caller chose.
  if (xor(is.null(experimental_label), is.null(control_label))) {
    pair <- .complete_arm_labels(treats, experimental_label, control_label)
    experimental_label <- pair$experimental
    control_label      <- pair$control
  }

  if (is.null(experimental_label) || is.null(control_label)) {
    if (all(c("experimental", "control") %in% treats)) {
      experimental_label <- "experimental"
      control_label      <- "control"
    } else if (length(treats) == 2) {
      # Pick the alphabetically larger as experimental, smaller as control
      sorted <- sort(treats)
      control_label      <- sorted[1]
      experimental_label <- sorted[2]
      rlang::warn(sprintf(
        paste0(
          "Treat labels do not include 'experimental'/'control'; arms were ",
          "assigned alphabetically: control = '%s', experimental = '%s'. ",
          "The pooled effect direction depends on this assignment. ",
          "If it is wrong, set experimental_label/control_label in run_ma() ",
          "(or ingest_data())."
        ),
        control_label, experimental_label
      ))
    } else {
      rlang::abort(paste0(
        "Cannot infer experimental vs control arms from treat values: ",
        paste(treats, collapse = ", "),
        ". Specify experimental_label and control_label."
      ))
    }
  }

  studs <- unique(data$studlab)
  rows  <- lapply(studs, function(s) {
    sub <- data[data$studlab == s, , drop = FALSE]
    e_row <- sub[sub$treat == experimental_label, , drop = FALSE]
    c_row <- sub[sub$treat == control_label,      , drop = FALSE]
    if (nrow(e_row) != 1 || nrow(c_row) != 1) {
      rlang::abort(sprintf(
        "Study '%s' does not have exactly one intervention and one control arm.",
        s
      ))
    }
    out <- data.frame(
      studlab = s,
      n_e     = e_row$n,
      n_c     = c_row$n,
      stringsAsFactors = FALSE
    )
    if ("event" %in% names(sub)) {
      out$event_e <- e_row$event
      out$event_c <- c_row$event
    }
    if ("mean" %in% names(sub)) {
      out$mean_e <- e_row$mean
      out$mean_c <- c_row$mean
    }
    if ("sd" %in% names(sub)) {
      out$sd_e <- e_row$sd
      out$sd_c <- c_row$sd
    }
    out
  })

  do.call(rbind, rows)
}
