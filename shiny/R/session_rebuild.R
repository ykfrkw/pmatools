# session_rebuild.R - turning a banked outcome read from a session file back
# into a rated object the outcome bank can hold
#
# A session file stores no rated object (see R/session_io.R for why). What it
# stores per banked outcome is the material to RE-RATE it: the data it was
# rated on and its arm labels (PMA_OUTCOME_SOURCE_ATTR), the run_ma() settings
# read off its fit, its grade_meta() arguments (pma_outcome_grade_args(), the
# same list the exported multi-outcome analysis.R replays), and the judgment
# fields it was banked with. This file re-runs run_ma() and grade_meta() - the
# package's own reproducibility path - then lays the banked judgments back on
# top, so the Summary of Findings row reads exactly as it did, and says which
# domains the re-run judged differently so the reviewer can look.
#
# Reads: the encoded rows R/session_io.R writes, through
# pma_session_unpack() (R/session_codec.R); the bank's attribute names
# (R/outcome_bank.R, R/outcome_provenance.R); run_ma() / grade_meta() /
# not_reported_outcome() from the vendored package.
# Produces: list(ok, name, outcome, note) per row, and the rebuilt bank.
#
# THE ADMISSION RULE: a helper belongs here when it turns ONE encoded row back
# into an object. Rows rated with the rare-event workflow are not re-run (their
# fit is a multi-method suite Step 2 builds); they are reported, not guessed.
#
# EVERYTHING READ FROM THE FILE IS UNTRUSTED. The name and uid are coerced to
# one string; only the grade_meta() arguments grade_meta() declares are passed
# to it; and only the fields in PMA_SESSION_OVERLAY_FIELDS are laid back, each
# checked against what that field can legitimately hold
# (.pma_session_valid_overlay()). A file that says certainty is
# "Low<img onerror=...>" or carries a `meta` overlay is rejected, not obeyed.

PMA_SESSION_CERTAINTY_LEVELS <- c("High", "Moderate", "Low", "Very Low")
PMA_SESSION_MAX_OUTCOMES <- 50L

# One string, or NA: the shape every name and uid in the bank has.
.pma_session_chr1 <- function(x) {
  if (!is.atomic(x) || length(x) != 1L || is.na(x)) return(NA_character_)
  as.character(x)
}

# ----- Rebuilding a banked outcome -------------------------------------------
# list(ok, name, outcome, note). `run_ma_fn` / `grade_meta_fn` default to the
# app's sourced copies; the suite passes the vendored package's.
pma_session_rebuild_outcome <- function(row, run_ma_fn = run_ma,
                                        grade_meta_fn = grade_meta) {
  if (!is.list(row)) row <- list()
  name <- .pma_session_chr1(row$name)
  uid <- .pma_session_chr1(row$uid)
  res <- function(ok, outcome = NULL, note = NULL) {
    list(ok = ok, name = if (is.na(name)) "" else name, outcome = outcome,
         note = note)
  }
  if (is.na(name) || !nzchar(trimws(name))) {
    return(res(FALSE, note = "a saved outcome had no name"))
  }
  tryCatch({
    if (identical(row$kind, "not_reported")) {
      f <- pma_session_unpack(row$fields)
      g <- not_reported_outcome(.pma_session_chr1(f$outcome_name %||% name),
                                follow_up = f$follow_up, reason = f$reason,
                                label = f$label %||% "Not reported")
      attr(g, PMA_OUTCOME_UID_ATTR) <- uid
      return(res(TRUE, g))
    }
    if (isTRUE(row$rare)) {
      return(res(FALSE, note = paste0("rated with the rare-event workflow, ",
        "which is not re-run from a session file; rate it again in Step 3")))
    }
    ma_args <- pma_session_unpack(row$ma)
    src <- pma_session_unpack(row$source)
    if (!is.data.frame(src$data)) stop("its data were not saved")
    if (nrow(src$data) > PMA_SESSION_MAX_ROWS) {
      stop("its data have more rows than the app accepts")
    }
    src$experimental_label <- .pma_session_chr1(src$experimental_label)
    src$control_label <- .pma_session_chr1(src$control_label)
    arm <- function(x) if (is.na(x)) NULL else x
    ma <- suppressWarnings(suppressMessages(run_ma_fn(
      data = src$data,
      outcome_type = .pma_session_chr1(ma_args$outcome_type),
      sm = .pma_session_chr1(ma_args$sm),
      method = arm(.pma_session_chr1(ma_args$method)),
      method.tau = arm(.pma_session_chr1(ma_args$method.tau)) %||% "REML",
      random = isTRUE(ma_args$random), common = isTRUE(ma_args$common),
      hakn = if (is.logical(ma_args$hakn)) ma_args$hakn[1L],
      incr = if (is.numeric(ma_args$incr)) ma_args$incr[1L] else 0.5,
      experimental_label = arm(src$experimental_label),
      control_label = arm(src$control_label))))
    args <- lapply(pma_session_unpack(row$grade_args) %||% list(),
                   .pma_session_spec_value)
    args <- args[!vapply(args, is.null, logical(1))]
    # pma_outcome_grade_args() also recovers follow_up and unit, which are
    # fields the app stamps on the rated object, not grade_meta() arguments.
    # Passed through, they abort the call; laid back afterwards instead.
    stamped <- args[intersect(c("follow_up", "unit"), names(args))]
    args <- args[intersect(names(args), names(formals(grade_meta_fn)))]
    args$outcome_name <- name
    g <- suppressWarnings(suppressMessages(
      do.call(grade_meta_fn, c(list(meta_obj = ma), args))))
    for (f in names(stamped)) {
      v <- .pma_session_chr1(stamped[[f]])
      if (!is.na(v)) g[[f]] <- v
    }
    overlay <- .pma_session_valid_overlay(
      pma_session_unpack(row$overlay) %||% list(), g)
    note <- c(.pma_session_overlay_note(g, overlay$fields), overlay$rejected)
    for (f in names(overlay$fields)) g[[f]] <- overlay$fields[[f]]
    specs <- pma_session_unpack(row$grade_specs %||% list(t = "null"))
    if (is.list(specs)) attr(g, PMA_GRADE_ARGS_ATTR) <- specs
    display <- pma_session_unpack(row$display %||% list(t = "null"))
    if (is.list(display)) attr(g, PMATOOLS_DISPLAY_ATTR) <- display
    attr(g, PMA_OUTCOME_SOURCE_ATTR) <- src
    attr(g, PMA_OUTCOME_UID_ATTR) <- uid
    attr(g, PMA_SAVED_AT_ATTR) <- as.POSIXct(
      .pma_session_chr1(row$saved_at), format = "%Y-%m-%dT%H:%M:%S%z")
    attr(g, PMA_DATASET_SIGNATURE_ATTR) <- pma_dataset_signature(src$data)
    res(TRUE, g, if (length(note)) paste(note, collapse = "; "))
  }, error = function(e) res(FALSE, note = conditionMessage(e)))
}

# A recorded {value, origin} spec, or a bare value, as the bare value.
.pma_session_spec_value <- function(x) {
  if (is.list(x) && !is.data.frame(x) && "origin" %in% names(x)) {
    return(x$value)
  }
  x
}

# ----- The banked judgment, checked before it is laid back --------------------
# list(fields, rejected): the overlay fields that passed, and one sentence per
# field that did not. `fresh` is the re-run rating, which sets the domains and
# column types the saved table must match.
.pma_session_valid_overlay <- function(overlay, fresh) {
  fields <- list()
  rejected <- character(0)
  reject <- function(f) {
    rejected <<- c(rejected, sprintf(
      "the saved %s was not valid, so the re-run value was kept", f))
  }
  if (!is.list(overlay)) overlay <- list()
  for (f in intersect(names(overlay), PMA_SESSION_OVERLAY_FIELDS)) {
    v <- overlay[[f]]
    ok <- switch(f,
      certainty = is.character(v) && length(v) == 1L &&
        v %in% PMA_SESSION_CERTAINTY_LEVELS,
      certainty_score = is.numeric(v) && length(v) == 1L && !is.na(v) &&
        v %in% 1:4,
      other_text = is.null(v) || (is.character(v) && length(v) == 1L &&
                                  (is.na(v) || nchar(v) <= 20000L)),
      other_downgrade = is.numeric(v) && length(v) == 1L && !is.na(v) &&
        v %in% -3:0,
      domain_assessments = .pma_session_valid_domains(v, fresh$domain_assessments),
      FALSE)
    if (!isTRUE(ok)) { reject(f); next }
    if (f == "domain_assessments") {
      v <- .pma_session_merge_domains(v, fresh$domain_assessments)
    }
    if (f %in% c("certainty_score", "other_downgrade")) v <- as.integer(v)
    fields[f] <- list(v)
  }
  list(fields = fields, rejected = rejected)
}

# The saved table must describe the same domains as the re-run, in judgment
# vocabulary the package knows (or one the re-run itself produced).
.pma_session_valid_domains <- function(saved, fresh) {
  if (!is.data.frame(saved) || !is.data.frame(fresh)) return(FALSE)
  if (!all(c("domain", "judgment") %in% names(saved))) return(FALSE)
  if (!setequal(as.character(saved$domain), as.character(fresh$domain))) {
    return(FALSE)
  }
  levels_ok <- c(GRADE_LEVELS, as.character(fresh$judgment))
  j <- saved$judgment
  if (!is.character(j) || !all(is.na(j) | j %in% levels_ok)) return(FALSE)
  if ("downgrade" %in% names(saved) &&
      (!is.numeric(saved$downgrade) ||
       !all(is.na(saved$downgrade) | saved$downgrade %in% -3:0))) {
    return(FALSE)
  }
  if ("notes" %in% names(saved) && !is.character(saved$notes)) return(FALSE)
  if ("auto" %in% names(saved) && !is.logical(saved$auto)) return(FALSE)
  TRUE
}

# Only the judgment columns move; every other column, and the column types,
# stay the re-run's.
.pma_session_merge_domains <- function(saved, fresh) {
  at <- match(as.character(fresh$domain), as.character(saved$domain))
  for (col in intersect(c("judgment", "downgrade", "auto", "notes"),
                        intersect(names(saved), names(fresh)))) {
    v <- saved[[col]][at]
    storage.mode(v) <- storage.mode(fresh[[col]])
    fresh[[col]] <- v
  }
  fresh
}

# Which domains the re-run judged differently from the banked rating. The
# banked judgment is what is kept; the note tells the reviewer to look.
.pma_session_overlay_note <- function(g, overlay) {
  saved <- overlay$domain_assessments
  fresh <- g$domain_assessments
  if (!is.data.frame(saved) || !is.data.frame(fresh)) return(NULL)
  both <- intersect(saved$domain, fresh$domain)
  differ <- both[saved$judgment[match(both, saved$domain)] !=
                   fresh$judgment[match(both, fresh$domain)]]
  differ <- differ[!is.na(differ)]
  if (!length(differ)) return(NULL)
  sprintf(paste0("re-running it judged %s differently; the saved judgment ",
                 "was kept - check the row"), paste(differ, collapse = ", "))
}

pma_session_rebuild_outcomes <- function(rows, ...) {
  if (!is.list(rows)) rows <- list()
  results <- lapply(rows, pma_session_rebuild_outcome, ...)
  outcomes <- list()
  for (r in results) if (isTRUE(r$ok)) outcomes[[r$name]] <- r$outcome
  list(outcomes = outcomes, results = results)
}
