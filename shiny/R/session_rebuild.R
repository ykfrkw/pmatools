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

# ----- Rebuilding a banked outcome -------------------------------------------
# list(ok, name, outcome, note). `run_ma_fn` / `grade_meta_fn` default to the
# app's sourced copies; the suite passes the vendored package's.
pma_session_rebuild_outcome <- function(row, run_ma_fn = run_ma,
                                        grade_meta_fn = grade_meta) {
  name <- as.character(row$name %||% "")
  res <- function(ok, outcome = NULL, note = NULL) {
    list(ok = ok, name = name, outcome = outcome, note = note)
  }
  if (!nzchar(name)) return(res(FALSE, note = "a saved outcome had no name"))
  tryCatch({
    if (identical(row$kind, "not_reported")) {
      f <- pma_session_unpack(row$fields)
      g <- not_reported_outcome(f$outcome_name %||% name,
                                follow_up = f$follow_up, reason = f$reason,
                                label = f$label %||% "Not reported")
      attr(g, PMA_OUTCOME_UID_ATTR) <- row$uid %||% NA_character_
      return(res(TRUE, g))
    }
    if (isTRUE(row$rare)) {
      return(res(FALSE, note = paste0("rated with the rare-event workflow, ",
        "which is not re-run from a session file; rate it again in Step 3")))
    }
    ma_args <- pma_session_unpack(row$ma)
    src <- pma_session_unpack(row$source)
    if (!is.data.frame(src$data)) stop("its data were not saved")
    hakn <- ma_args$hakn
    ma <- suppressWarnings(suppressMessages(run_ma_fn(
      data = src$data, outcome_type = ma_args$outcome_type, sm = ma_args$sm,
      method = ma_args$method, method.tau = ma_args$method.tau %||% "REML",
      random = isTRUE(ma_args$random), common = isTRUE(ma_args$common),
      hakn = hakn, incr = ma_args$incr %||% 0.5,
      experimental_label = src$experimental_label,
      control_label = src$control_label)))
    args <- lapply(pma_session_unpack(row$grade_args) %||% list(),
                   .pma_session_spec_value)
    args <- args[!vapply(args, is.null, logical(1))]
    args$outcome_name <- name
    g <- suppressWarnings(suppressMessages(
      do.call(grade_meta_fn, c(list(meta_obj = ma), args))))
    overlay <- pma_session_unpack(row$overlay) %||% list()
    note <- .pma_session_overlay_note(g, overlay)
    for (f in names(overlay)) g[[f]] <- overlay[[f]]
    attr(g, PMA_GRADE_ARGS_ATTR) <- pma_session_unpack(row$grade_specs)
    display <- pma_session_unpack(row$display %||% list(t = "null"))
    if (!is.null(display)) attr(g, PMATOOLS_DISPLAY_ATTR) <- display
    attr(g, PMA_OUTCOME_SOURCE_ATTR) <- src
    attr(g, PMA_OUTCOME_UID_ATTR) <- row$uid %||% NA_character_
    attr(g, PMA_SAVED_AT_ATTR) <- as.POSIXct(
      row$saved_at %||% NA_character_, format = "%Y-%m-%dT%H:%M:%S%z")
    attr(g, PMA_DATASET_SIGNATURE_ATTR) <- pma_dataset_signature(src$data)
    res(TRUE, g, note)
  }, error = function(e) res(FALSE, note = conditionMessage(e)))
}

# A recorded {value, origin} spec, or a bare value, as the bare value.
.pma_session_spec_value <- function(x) {
  if (is.list(x) && !is.data.frame(x) && "origin" %in% names(x)) {
    return(x$value)
  }
  x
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
  if (!length(differ)) return(NULL)
  sprintf(paste0("re-running it judged %s differently; the saved judgment ",
                 "was kept - check the row"), paste(differ, collapse = ", "))
}

pma_session_rebuild_outcomes <- function(rows, ...) {
  results <- lapply(rows, pma_session_rebuild_outcome, ...)
  outcomes <- list()
  for (r in results) if (isTRUE(r$ok)) outcomes[[r$name]] <- r$outcome
  list(outcomes = outcomes, results = results)
}
