# step1_input.R - reading an uploaded or pasted table before it is loaded
#
# Pure helpers behind Step 1's three input aids: the column mapping table,
# the live check of a pasted (or uploaded) table, and the file facts shown
# under the drop zone. A data frame, a character string or a named character
# vector goes in; a data frame of findings, a renamed data frame or a string
# comes out. No reactives, no HTML - so every rule here is testable without a
# session (tests/testthat/test-step1-input.R).
#
# Reads: detect_column_roles() and PMA_INGEST_ROLE_ALIASES from the vendored
# R/data_ingest.R, so a column the package would recognise by itself is
# reported as "detected" here rather than re-guessed by a second rulebook.
# PMA_ROLE_LABELS (R/column_roles.R) supplies the human role names.
#
# Read by: R/step1_input_ui.R (renders the mapping table and the problems
# list) and R/step1_data.R (applies the mapping before ingest_data() and
# parses pasted text through pma_parse_pasted_table()).
#
# THE RULE FOR A NEW HELPER: it belongs here when it inspects or reshapes the
# reviewer's raw table BEFORE ingest_data() sees it, and touches nothing
# reactive. Anything that renders belongs in R/step1_input_ui.R; anything that
# reads the canonical ingested frame belongs in R/column_roles.R.

# The roles Step 1 lets a reviewer map by hand. `outcome`, `subgroup` and
# `score_type` are left out on purpose: none is required to load, and the
# latter two have their own selects in Step 2.
PMA_MAPPABLE_ROLES <- c("studlab", "treat", "n", "event", "mean", "sd",
                        "rob", "indirectness")
PMA_MAPPING_REQUIRED <- c("studlab", "treat", "n")
PMA_NUMERIC_ROLES    <- c("n", "event", "mean", "sd")
# Cells read as blank rather than as text, matching the na.strings the paste
# reader uses.
PMA_BLANK_CELLS <- c("", "NA", ".")

# Header heuristics for columns the package's alias list does not know. Tried
# in this order, which is most- to least-specific: an `n_events` header must
# be claimed by `event` before the looser `n` pattern can see it.
PMA_GUESS_PATTERNS <- c(
  indirectness = "indirect",
  rob          = "(^|_)rob($|_)|risk_?of_?bias|bias",
  sd           = "(^|_)sd($|_)|std|deviation",
  mean         = "mean|average|(^|_)avg($|_)",
  event        = "event|respon|remission|(^|_)cases($|_)|death|success",
  studlab      = "stud|author|trial|reference|citation|^name$|^label$",
  treat        = "(^|_)arms?($|_)|treat|group|interv|condition|allocat",
  n            = "^n$|^n_|_n$|total|randomi[sz]ed|sample|participants|patients|subjects"
)

# Lower-case, non-alphanumerics folded to "_", so "Risk of bias" and
# "risk-of-bias" meet the same pattern.
.pma_normalise_header <- function(x) {
  gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(x)))
}

# A cell's value as a number; NA for blanks AND for text.
pma_parse_number <- function(x) {
  v <- trimws(as.character(x))
  v[v %in% PMA_BLANK_CELLS] <- NA_character_
  suppressWarnings(as.numeric(v))
}

# TRUE where a cell holds something that is neither blank nor a number.
pma_is_non_numeric_cell <- function(x) {
  v <- trimws(as.character(x))
  has_value <- !is.na(v) & !v %in% PMA_BLANK_CELLS
  has_value & is.na(pma_parse_number(v))
}

# Numeric enough to offer as a count / mean / SD: at least 80% of the
# non-blank cells parse. A stray "NR" must not hide a real count column.
.pma_is_mostly_numeric <- function(x) {
  if (is.numeric(x)) return(TRUE)
  v <- trimws(as.character(x))
  v <- v[!is.na(v) & !v %in% PMA_BLANK_CELLS]
  length(v) > 0 && mean(!is.na(suppressWarnings(as.numeric(v)))) >= 0.8
}

# Which column fills each mappable role, and how sure the app is about it.
#
# Returns one row per PMA_MAPPABLE_ROLES entry: role, label, column (NA when
# nothing fits), status ("detected" = the package recognises the header
# itself, "guessed" = a heuristic match the reviewer should confirm,
# "missing") and required.
pma_guess_column_mapping <- function(data) {
  cols <- names(data)
  detected <- detect_column_roles(cols)
  detected <- detected[detected$role %in% PMA_MAPPABLE_ROLES, , drop = FALSE]

  column <- stats::setNames(rep(NA_character_, length(PMA_MAPPABLE_ROLES)),
                            PMA_MAPPABLE_ROLES)
  status <- stats::setNames(rep("missing", length(PMA_MAPPABLE_ROLES)),
                            PMA_MAPPABLE_ROLES)
  for (i in seq_len(nrow(detected))) {
    if (!detected$found[i]) next
    column[[detected$role[i]]] <- detected$column[i]
    status[[detected$role[i]]] <- "detected"
  }

  unclaimed <- setdiff(cols, column)
  normalised <- .pma_normalise_header(unclaimed)
  # A measure the package already recognised settles the outcome type, so the
  # other type's columns are not guessed: a binary table's "age_mean" is not
  # the outcome's mean.
  measure_found <- !is.na(column[["event"]]) ||
    (!is.na(column[["mean"]]) && !is.na(column[["sd"]]))
  for (role in names(PMA_GUESS_PATTERNS)) {
    if (!is.na(column[[role]])) next
    if (measure_found && role %in% c("event", "mean", "sd")) next
    hit <- grepl(PMA_GUESS_PATTERNS[[role]], normalised)
    if (role %in% PMA_NUMERIC_ROLES) {
      hit <- hit & vapply(unclaimed, function(col) {
        .pma_is_mostly_numeric(data[[col]])
      }, logical(1))
    }
    if (!any(hit)) next
    pick <- which(hit)[1]
    column[[role]] <- unclaimed[pick]
    status[[role]] <- "guessed"
    unclaimed  <- unclaimed[-pick]
    normalised <- normalised[-pick]
  }

  data.frame(
    role     = PMA_MAPPABLE_ROLES,
    label    = unname(PMA_ROLE_LABELS[PMA_MAPPABLE_ROLES]),
    column   = unname(column),
    status   = unname(status),
    required = PMA_MAPPABLE_ROLES %in% PMA_MAPPING_REQUIRED,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

# Does the guess need the reviewer's eyes? FALSE only when every required role
# and at least one outcome measure (events, or mean and SD) were recognised by
# the package itself - the case where the table is shown collapsed.
pma_mapping_needs_review <- function(guess) {
  is_detected <- stats::setNames(guess$status == "detected", guess$role)
  has_measure <- is_detected[["event"]] ||
    (is_detected[["mean"]] && is_detected[["sd"]])
  !all(is_detected[PMA_MAPPING_REQUIRED]) || !has_measure
}

# Problems with the mapping itself, as messages keyed by role: a column used
# for two roles. Required roles left blank are reported by the table check.
pma_mapping_problems <- function(mapping) {
  chosen <- mapping[!is.na(mapping) & nzchar(mapping)]
  dup <- unique(chosen[duplicated(chosen)])
  out <- character(0)
  for (col in dup) {
    roles <- names(chosen)[chosen == col]
    msg <- sprintf("Column \"%s\" is used for %s. Pick one column per field.",
                   col, paste(PMA_ROLE_LABELS[roles], collapse = " and "))
    out[roles] <- msg
  }
  out
}

# Rename the reviewer's columns onto their roles. `mapping` is a named
# character vector, role -> source column ("" or NA = leave alone). A column
# already carrying a role's name that the reviewer mapped elsewhere is kept
# under "<role>_unmapped" so the rename cannot produce two columns of one
# name. A column claimed twice keeps only its first role.
pma_apply_column_mapping <- function(data, mapping) {
  if (is.null(mapping) || !length(mapping)) return(data)
  used <- character(0)
  for (role in names(mapping)) {
    col <- mapping[[role]]
    if (is.na(col) || !nzchar(col) || identical(col, role)) next
    if (!col %in% names(data) || col %in% used) next
    if (role %in% names(data)) {
      names(data)[names(data) == role] <- paste0(role, "_unmapped")
    }
    names(data)[names(data) == col] <- role
    used <- c(used, col)
  }
  data
}

# Pasted text -> data frame. The delimiter is sniffed over the WHOLE block
# (the first line alone is fragile, e.g. a stray comma in the header of
# otherwise tab-separated data); tabs win ties because Excel pastes tabs.
# Only double quotes quote and nothing comments: "O'Brien 2019" and
# "Trial #2" are study labels, not syntax. Errors propagate: the caller wraps
# them for display.
pma_parse_pasted_table <- function(text) {
  n_tab   <- lengths(regmatches(text, gregexpr("\t", text, fixed = TRUE)))
  n_comma <- lengths(regmatches(text, gregexpr(",", text, fixed = TRUE)))
  sep <- if (n_tab >= n_comma && n_tab > 0L) "\t" else ","
  utils::read.table(text = text, sep = sep, header = TRUE,
                    stringsAsFactors = FALSE, quote = "\"",
                    na.strings = PMA_BLANK_CELLS, comment.char = "")
}

# "C4": the spreadsheet address of data row `row` in column position `col`.
# Row 1 is the header, as it is in the sheet the table was pasted from.
pma_cell_ref <- function(col, row) {
  letters_for <- function(i) {
    out <- ""
    while (i > 0) {
      out <- paste0(LETTERS[(i - 1) %% 26 + 1], out)
      i <- (i - 1) %/% 26
    }
    out
  }
  paste0(vapply(col, letters_for, character(1)), row + 1L)
}

# "12.3 KB". Base 1024, one decimal above bytes.
pma_format_bytes <- function(bytes) {
  if (is.null(bytes) || is.na(bytes)) return("")
  units <- c("bytes", "KB", "MB", "GB")
  power <- if (bytes < 1024) 0 else min(floor(log(bytes, 1024)), 3)
  if (power == 0) return(sprintf("%d bytes", as.integer(bytes)))
  sprintf("%.1f %s", bytes / 1024^power, units[power + 1])
}
