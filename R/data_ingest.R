# data_ingest.R - Unified data ingestion for pmatools
#
# Accepts long or wide format from data.frame, CSV/Excel/TSV path, or pasted
# text. Normalises to canonical long format (one row per study x arm).
#
# Canonical long columns:
#   studlab, treat, n, [event], [mean], [sd], [outcome], [rob],
#   [indirectness], [subgroup], [score_type]

#' Ingest study-level data into canonical long format
#'
#' @param data A data.frame, tibble, character path to a `.csv`/`.tsv`/`.xlsx`
#'   file, or a multi-line character string (clipboard paste).
#' @param format One of `"auto"` (default), `"long"`, or `"wide"`.
#' @param mapping Optional named list mapping canonical column names to user
#'   column names. Keys: `studlab`, `treat`, `n`, `event`, `mean`, `sd`, `rob`,
#'   `indirectness`, `subgroup`, `score_type`, plus wide-format pairs `n_e`/`n_c`,
#'   `event_e`/`event_c`, `mean_e`/`mean_c`, `sd_e`/`sd_c`.
#' @param experimental_label,control_label Optional. Values of `treat` to
#'   identify experimental and control arms in long format. If NULL, inferred
#'   from data.
#'
#' @return A tibble in canonical long format (one row per study x arm, or one
#'   row per study x outcome x arm when an `outcome` column is present).
#'
#' @export
ingest_data <- function(data,
                        format             = c("auto", "long", "wide"),
                        mapping            = NULL,
                        experimental_label = NULL,
                        control_label      = NULL) {
  format <- match.arg(format)

  # 1. Resolve input source -> data.frame
  df <- .resolve_input(data)
  if (is.null(df) || nrow(df) == 0) {
    rlang::abort("ingest_data: input has no rows.")
  }

  # 2. Apply column-name mapping (if provided)
  if (!is.null(mapping)) {
    df <- .apply_mapping(df, mapping)
  }

  # 3. Detect format if "auto"
  if (format == "auto") {
    format <- .detect_format(df)
  }

  # 4. Normalise to canonical long format
  if (format == "wide") {
    long_df <- .wide_to_long(df)
  } else {
    long_df <- .normalise_long(df, experimental_label, control_label)
  }

  # 5. Combine duplicate study-unit arm rows (Cochrane Handbook 6.5.2.10)
  n_before <- nrow(long_df)
  long_df  <- .combine_arms(long_df)
  if (nrow(long_df) < n_before) {
    unit_label <- if ("outcome" %in% names(long_df)) {
      "(studlab, outcome, treat)"
    } else {
      "(studlab, treat)"
    }
    message(sprintf(
      "Combined %d duplicate %s rows using Cochrane Handbook 6.5.2.10.",
      n_before - nrow(long_df), unit_label
    ))
  }

  # 6. Validate
  .validate_long(long_df)

  tibble::as_tibble(long_df)
}

# --------------------------------------------------------------------------
# Input source resolver
# --------------------------------------------------------------------------
.resolve_input <- function(data) {
  if (is.data.frame(data)) {
    return(as.data.frame(data, stringsAsFactors = FALSE))
  }

  if (is.character(data) && length(data) == 1) {
    if (file.exists(data)) {
      ext <- tolower(tools::file_ext(data))
      if (ext == "csv") {
        return(utils::read.csv(data, stringsAsFactors = FALSE))
      }
      if (ext == "tsv") {
        return(utils::read.delim(data, stringsAsFactors = FALSE))
      }
      if (ext %in% c("xlsx", "xls")) {
        if (!requireNamespace("readxl", quietly = TRUE)) {
          rlang::abort(paste0(
            "Reading Excel files requires the 'readxl' package. ",
            "Install with install.packages('readxl')."
          ))
        }
        return(as.data.frame(readxl::read_excel(data), stringsAsFactors = FALSE))
      }
      rlang::abort(paste0("Unrecognized file extension: '", ext, "'."))
    }
    # Multi-line text (clipboard paste)
    return(.parse_pasted_text(data))
  }

  if (is.character(data) && length(data) > 1) {
    return(.parse_pasted_text(paste(data, collapse = "\n")))
  }

  rlang::abort(paste0(
    "ingest_data: 'data' must be a data.frame, file path, or pasted text. ",
    "Got class: ", paste(class(data), collapse = "/")
  ))
}

.parse_pasted_text <- function(txt) {
  if (!nzchar(trimws(txt))) {
    rlang::abort("ingest_data: pasted text is empty.")
  }
  # Detect delimiter (tab, comma, semicolon)
  first_line <- strsplit(txt, "\n", fixed = TRUE)[[1]][1]
  sep <- if (grepl("\t", first_line)) {
    "\t"
  } else if (grepl(";", first_line) && !grepl(",", first_line)) {
    ";"
  } else {
    ","
  }
  utils::read.table(text = txt, sep = sep, header = TRUE,
                    stringsAsFactors = FALSE, na.strings = c("", "NA", "."),
                    # As read.csv(): an apostrophe (O'Brien) is a letter, not
                    # an opening quote, and a # does not start a comment.
                    quote = "\"", comment.char = "")
}

# --------------------------------------------------------------------------
# Column-name mapping
# --------------------------------------------------------------------------
.apply_mapping <- function(df, mapping) {
  if (!is.list(mapping) || is.null(names(mapping))) {
    rlang::abort("mapping must be a named list.")
  }
  for (canonical in names(mapping)) {
    user_col <- mapping[[canonical]]
    if (!is.character(user_col) || length(user_col) != 1) next
    if (user_col %in% names(df)) {
      names(df)[names(df) == user_col] <- canonical
    }
  }
  df
}

# --------------------------------------------------------------------------
# Format detection
# --------------------------------------------------------------------------
.detect_format <- function(df) {
  cols <- names(df)
  wide_pairs <- c(
    all(c("event_e", "event_c") %in% cols),
    all(c("mean_e", "mean_c") %in% cols),
    all(c("n_e", "n_c") %in% cols)
  )
  if (any(wide_pairs)) return("wide")

  if ("studlab" %in% cols && any(duplicated(df$studlab))) {
    return("long")
  }
  if ("study" %in% cols && any(duplicated(df$study))) {
    return("long")
  }

  rlang::abort(paste0(
    "Could not auto-detect format. Specify format = 'long' or 'wide'. ",
    "For long format, 'studlab' must appear twice per study (one row per arm). ",
    "For wide format, expected paired columns like 'event_e'/'event_c' or 'mean_e'/'mean_c'."
  ))
}

# --------------------------------------------------------------------------
# Wide -> long pivot
# --------------------------------------------------------------------------
.wide_to_long <- function(df) {
  cols <- names(df)
  if (!"studlab" %in% cols && "study" %in% cols) {
    names(df)[names(df) == "study"] <- "studlab"
  }
  if (!"studlab" %in% names(df)) {
    rlang::abort("Wide format requires a 'studlab' column.")
  }

  is_binary  <- all(c("event_e", "event_c", "n_e", "n_c") %in% names(df))
  is_contin  <- all(c("mean_e", "mean_c", "sd_e", "sd_c", "n_e", "n_c") %in% names(df))

  if (!is_binary && !is_contin) {
    rlang::abort(paste0(
      "Wide format must include either ('event_e','event_c','n_e','n_c') ",
      "for binary outcomes or ('mean_e','mean_c','sd_e','sd_c','n_e','n_c') ",
      "for continuous outcomes."
    ))
  }

  # Canonical wide-only columns get pivoted; everything else is treated as
  # per-study extra and copied into both arm rows so Step 2 column mapping can
  # see them.
  canonical_wide <- c("studlab",
                      "n_e", "n_c",
                      "event_e", "event_c",
                      "mean_e", "mean_c",
                      "sd_e", "sd_c")
  extra_cols <- setdiff(names(df), canonical_wide)
  # A wide table can also hold a column named like one of the long columns
  # built below, typically a total `n`. Copied through, it would replace the
  # per-arm value, so it is left behind and named.
  clash <- intersect(extra_cols, c("treat", "n", "event", "mean", "sd"))
  if (length(clash) > 0L) {
    rlang::warn(sprintf(
      paste0("Wide data: column%s %s ignored. The per-arm values come from the ",
             "_e and _c columns; rename the column to keep it as an extra one."),
      if (length(clash) > 1L) "s" else "", paste(clash, collapse = ", ")),
      class = "pmatools_wide_column_clash")
    extra_cols <- setdiff(extra_cols, clash)
  }

  rows_e <- data.frame(
    studlab = df$studlab,
    treat   = "experimental",
    n       = df$n_e,
    stringsAsFactors = FALSE
  )
  rows_c <- data.frame(
    studlab = df$studlab,
    treat   = "control",
    n       = df$n_c,
    stringsAsFactors = FALSE
  )
  if (is_binary) {
    rows_e$event <- df$event_e
    rows_c$event <- df$event_c
  }
  if (is_contin) {
    rows_e$mean <- df$mean_e
    rows_e$sd   <- df$sd_e
    rows_c$mean <- df$mean_c
    rows_c$sd   <- df$sd_c
  }
  for (col in extra_cols) {
    rows_e[[col]] <- df[[col]]
    rows_c[[col]] <- df[[col]]
  }

  rbind(rows_e, rows_c)
}

# --------------------------------------------------------------------------
# Long-format column roles
# --------------------------------------------------------------------------
# THE list of roles ingest_data() recognises in long format, and the source
# column names it accepts for each. .resolve_role_names() renames by it and
# detect_column_roles() reports by it, so what the app tells a reviewer was
# recognised cannot drift from what was actually recognised.
#
# Order is load-bearing: "group" is an alias of both `treat` and `subgroup`,
# and the first role to claim a column keeps it. `treat` is listed first
# because a two-arm long table far more often names its arm column "group"
# than it names a stratum that.
#
# `outcome` carries no aliases. Nothing is renamed into it, but .validate_long()
# and .combine_arms() key the study unit on it when it is present, which is
# what makes it a role rather than an unrecognised extra column.
PMA_INGEST_ROLE_ALIASES <- list(
  studlab      = c("study", "id", "study_name", "study_id",
                   "trial", "trial_id"),
  treat        = c("treatment", "arm", "t", "intervention", "group",
                   "condition"),
  n            = c("n_randomized", "n_total", "sample_size", "N"),
  event        = c("events", "d_r", "responders", "n_events"),
  mean         = c("means"),
  sd           = c("stdev", "stddev"),
  outcome      = character(0),
  rob          = c("risk_of_bias", "rob_d", "rob_overall", "rob_judgment",
                   "rob_judgement"),
  indirectness = c("indir"),
  subgroup     = c("group", "stratum"),
  # Whether a continuous study reported endpoint ("endpoint") or
  # change-from-baseline ("change") scores. Read by run_ma() and nothing else.
  score_type   = c("endpoint_or_change", "measure_type")
)

# The roles .validate_long() refuses to proceed without.
PMA_INGEST_REQUIRED_ROLES <- c("studlab", "treat", "n")

# Rename source columns to their canonical role names, in place, one role at a
# time. A role already present under its canonical name is left alone, and a
# column claimed by an earlier role is no longer visible to a later one --
# which is why this walks the list rather than resolving all roles against the
# original names.
.resolve_role_names <- function(cols) {
  for (role in names(PMA_INGEST_ROLE_ALIASES)) {
    if (role %in% cols) next
    hit <- intersect(PMA_INGEST_ROLE_ALIASES[[role]], cols)
    if (length(hit) >= 1) cols[cols == hit[1]] <- role
  }
  cols
}

#' Report which column filled each ingest_data() role
#'
#' @description
#' Answers "did my data load correctly?" without loading it: given the columns
#' of a long-format table, says which of \code{\link{ingest_data}}'s canonical
#' roles were filled and by which source column. It resolves roles exactly as
#' `ingest_data(format = "long")` does -- same alias list, same order, same
#' first-role-wins rule -- so a role reported here as filled is a role
#' `ingest_data()` will fill.
#'
#' Long format only. Wide input has fixed canonical pair names
#' (`event_e`/`event_c` and friends) and no alias mechanism to report on.
#'
#' @param data A data.frame, or a character vector of column names.
#'
#' @return A data.frame with one row per role, in role order, and columns:
#'   \describe{
#'     \item{role}{the canonical name (`studlab`, `treat`, `n`, `event`,
#'       `mean`, `sd`, `outcome`, `rob`, `indirectness`, `subgroup`, `score_type`).}
#'     \item{column}{the source column that fills it, or `NA` when none does.}
#'     \item{matched_by}{`"canonical"` when the column already carried the
#'       role's own name, `"alias"` when it was renamed, `NA` when unfilled.}
#'     \item{found}{whether the role is filled.}
#'     \item{required}{whether `ingest_data()` aborts without it.}
#'   }
#'
#' @examples
#' detect_column_roles(c("study", "arm", "n_randomized", "d_r"))
#'
#' @export
detect_column_roles <- function(data) {
  cols <- if (is.data.frame(data)) names(data) else as.character(data)
  cols <- cols[!is.na(cols)]

  roles      <- names(PMA_INGEST_ROLE_ALIASES)
  column     <- rep(NA_character_, length(roles))
  matched_by <- rep(NA_character_, length(roles))

  remaining <- cols
  for (i in seq_along(roles)) {
    role <- roles[i]
    if (role %in% remaining) {
      column[i]     <- role
      matched_by[i] <- "canonical"
      next
    }
    hit <- intersect(PMA_INGEST_ROLE_ALIASES[[role]], remaining)
    if (length(hit) >= 1) {
      column[i]     <- hit[1]
      matched_by[i] <- "alias"
      # Claimed: a later role must not report the same source column.
      remaining[remaining == hit[1]] <- role
    }
  }

  data.frame(
    role       = roles,
    column     = column,
    matched_by = matched_by,
    found      = !is.na(column),
    required   = roles %in% PMA_INGEST_REQUIRED_ROLES,
    stringsAsFactors = FALSE,
    row.names  = NULL
  )
}

# --------------------------------------------------------------------------
# Long-format normalisation
# --------------------------------------------------------------------------
.normalise_long <- function(df, experimental_label = NULL, control_label = NULL) {
  names(df) <- .resolve_role_names(names(df))

  if (!"studlab" %in% names(df) || !"treat" %in% names(df)) {
    rlang::abort(
      paste0(
        "Long format requires 'studlab' and 'treat' columns ",
        "(or aliases such as 'study'/'study_id'/'id' and ",
        "'arm'/'treatment'/'t')."
      )
    )
  }

  # One label alone names an arm too: complete the pair by run_ma()'s rule
  # rather than ignore what the caller asked for.
  if (xor(is.null(experimental_label), is.null(control_label))) {
    supplied <- experimental_label %||% control_label
    if (supplied %in% df$treat) {
      pair <- .complete_arm_labels(df$treat, experimental_label, control_label)
      experimental_label <- pair$experimental
      control_label      <- pair$control
    } else {
      rlang::abort(sprintf(
        "Label(s) not found in treat values: %s. Available: %s.",
        supplied, paste(unique(df$treat), collapse = ", ")))
    }
  }

  # Tag experimental vs control if requested
  if (!is.null(experimental_label) && !is.null(control_label)) {
    if (identical(experimental_label, control_label)) {
      rlang::abort(
        "experimental_label and control_label must be distinct treat values."
      )
    }
    missing_lbl <- setdiff(c(experimental_label, control_label),
                           unique(df$treat))
    if (length(missing_lbl) > 0) {
      rlang::abort(sprintf(
        "Label(s) not found in treat values: %s. Available: %s.",
        paste(missing_lbl, collapse = ", "),
        paste(unique(df$treat), collapse = ", ")
      ))
    }
    df$treat <- ifelse(df$treat == experimental_label, "experimental",
                       ifelse(df$treat == control_label, "control", df$treat))
  }
  df
}

# --------------------------------------------------------------------------
# Validation
# --------------------------------------------------------------------------
.validate_long <- function(df) {
  required <- c("studlab", "treat", "n")
  missing  <- setdiff(required, names(df))
  if (length(missing) > 0) {
    rlang::abort(sprintf(
      "Long-format data is missing required columns: %s",
      paste(missing, collapse = ", ")
    ))
  }

  if (!is.numeric(df$n)) {
    df$n <- suppressWarnings(as.numeric(df$n))
  }
  if (any(is.na(df$n)) || any(df$n < 0)) {
    rlang::abort("'n' must be non-negative integers.")
  }

  if ("event" %in% names(df)) {
    if (!is.numeric(df$event)) df$event <- suppressWarnings(as.numeric(df$event))
    if (any(!is.na(df$event) & df$event < 0)) {
      rlang::abort("'event' must be non-negative integers (NA permitted).")
    }
  }
  if ("sd" %in% names(df)) {
    if (!is.numeric(df$sd)) df$sd <- suppressWarnings(as.numeric(df$sd))
    if (any(!is.na(df$sd) & df$sd < 0)) {
      rlang::abort("'sd' must be non-negative (NA permitted).")
    }
  }

  # Each study unit must appear exactly twice (one row per arm). If an
  # outcome column exists, each study-outcome pair is treated separately.
  unit_cols <- c("studlab", if ("outcome" %in% names(df)) "outcome")
  unit_key  <- do.call(paste, c(df[unit_cols], sep = "::"))
  counts <- table(unit_key)
  bad    <- names(counts)[counts != 2]
  if (length(bad) > 0) {
    label <- if ("outcome" %in% names(df)) {
      "Each study-outcome pair"
    } else {
      "Each study"
    }
    rlang::abort(sprintf(
      "%s must have exactly 2 rows (one per arm). Offending: %s (counts: %s)",
      label,
      paste(bad, collapse = ", "),
      paste(counts[bad], collapse = ", ")
    ))
  }

  invisible(df)
}
