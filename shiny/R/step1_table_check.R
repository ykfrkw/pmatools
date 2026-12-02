# step1_table_check.R - what is wrong with this table, cell by cell
#
# The live check Step 1 runs on a pasted or uploaded table BEFORE Load data is
# pressed. ingest_data() stops at the first problem it meets and names no
# cell; this lists every problem it can find at once, each with the
# spreadsheet address the reviewer pasted from ("C4"), so a table can be
# fixed in one pass rather than one error per click.
#
# Input: the raw data frame with the column mapping already applied
# (pma_apply_column_mapping() in R/step1_input.R), so roles are canonical
# names while column POSITIONS are still the reviewer's own. Output: a data
# frame of findings - severity ("error" / "warning"), column, rows (sheet
# row numbers, header = 1), cell ("C4", or "" for a whole-table finding) and
# message - with zero rows when the table is clean.
#
# The rules mirror .validate_long() and .combine_arms() in the vendored
# R/data_ingest.R: an "error" here is something ingest_data() would refuse or
# the analysis could not use; a "warning" is something it accepts but the
# reviewer probably did not mean (duplicate arm rows are combined, not
# rejected - Cochrane Handbook 6.5.2.10). Read by R/step1_input_ui.R.
#
# pma_cell_ref() (the "C4" addresses) lives here too; R/step1_input_ui.R reads
# it to mark preview cells.
#
# THE RULE FOR A NEW CHECK: it belongs here when it can name the row or
# column at fault from the raw table alone. A check that needs the fitted
# analysis belongs in Step 2.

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
  # Letters once per distinct column: a 10,000-cell finding batch is one column.
  distinct <- unique(col)
  letters <- vapply(distinct, letters_for, character(1))
  paste0(letters[match(col, distinct)], row + 1L)
}

# Vectorised throughout: each check contributes one batch of findings (one
# vector per field), and the data frame is built once at the end. The check
# re-runs on every paste debounce, and a frame-per-finding rbind took seconds
# on a 10,000-row table with two bad columns.
.pma_findings_batch <- function(severity, column, first_row, rows, cell,
                                message) {
  k <- length(message)
  list(severity = rep_len(severity, k), column = rep_len(column, k),
       first_row = rep_len(as.integer(first_row), k),
       rows = rep_len(as.character(rows), k), cell = rep_len(cell, k),
       message = message)
}

# Every cell-level and table-level problem: errors first, then by row, with
# whole-table findings ahead of the cells. Returns columns severity, column,
# rows (sheet row numbers as text), cell and message.
pma_check_study_table <- function(data) {
  cols <- names(data)
  batches <- list()
  add <- function(...) batches[[length(batches) + 1L]] <<- .pma_findings_batch(...)
  # Cell findings at data rows `i` of column `role`.
  add_cells <- function(role, i, message) {
    if (!length(i)) return(invisible(NULL))
    add("error", role, i + 1L, i + 1L,
        pma_cell_ref(rep(match(role, cols), length(i)), i), message)
  }

  missing <- setdiff(PMA_MAPPING_REQUIRED, cols)
  if (length(missing)) {
    add("error", missing, NA, "", "",
        sprintf("No column is mapped to %s (%s). Choose one in the column mapping.",
                PMA_ROLE_LABELS[missing], missing))
  }
  if (!("event" %in% cols || all(c("mean", "sd") %in% cols))) {
    add("warning", "event", NA, "", "",
        paste0("No Events column, and no Mean + SD pair: Step 2 will have ",
               "nothing to pool. Map one in the column mapping."))
  }

  for (role in intersect(c("studlab", "treat"), cols)) {
    value <- data[[role]]
    blank <- which(is.na(value) | !nzchar(trimws(as.character(value))))
    add_cells(role, blank, rep(sprintf("%s is blank.", PMA_ROLE_LABELS[[role]]),
                               length(blank)))
  }

  parsed <- list()
  for (role in intersect(PMA_NUMERIC_ROLES, cols)) {
    value <- data[[role]]
    is_text <- pma_is_non_numeric_cell(value)
    parsed[[role]] <- pma_parse_number(value)
    bad <- which(is_text)
    add_cells(role, bad, sprintf("%s is \"%s\", not a number.",
                                 PMA_ROLE_LABELS[[role]],
                                 trimws(as.character(value[bad]))))
    if (role == "n") {
      blank <- which(is.na(parsed$n) & !is_text)
      add_cells("n", blank, rep("Sample size is blank; every arm needs one.",
                                length(blank)))
    }
  }
  for (role in intersect(c("n", "event", "sd"), names(parsed))) {
    negative <- which(!is.na(parsed[[role]]) & parsed[[role]] < 0)
    add_cells(role, negative, rep(sprintf("%s is negative.",
                                          PMA_ROLE_LABELS[[role]]),
                                  length(negative)))
  }
  if (!is.null(parsed$n) && !is.null(parsed$event)) {
    n <- parsed$n
    event <- parsed$event
    over <- which(!is.na(n) & !is.na(event) & event > n)
    add_cells("event", over, sprintf("Events (%s) exceed the sample size (%s).",
                                     format(event[over], trim = TRUE),
                                     format(n[over], trim = TRUE)))
  }

  batches <- c(batches, .pma_arm_findings(data))
  fields <- c("severity", "column", "first_row", "rows", "cell", "message")
  out <- as.data.frame(
    stats::setNames(lapply(fields, function(f) {
      unlist(lapply(batches, `[[`, f), use.names = FALSE)
    }), fields),
    stringsAsFactors = FALSE)
  if (!nrow(out)) {
    out <- data.frame(severity = character(0), column = character(0),
                      first_row = integer(0), rows = character(0),
                      cell = character(0), message = character(0),
                      stringsAsFactors = FALSE)
  }
  out <- out[order(out$severity != "error", out$first_row, na.last = FALSE), ,
             drop = FALSE]
  out$first_row <- NULL
  rownames(out) <- NULL
  out
}

# Arm structure per study unit (study, or study x outcome): duplicate
# study x arm rows, and units that do not come to exactly two arms. One
# finding per offending unit, so a loop over the (few) offenders is fine.
.pma_arm_findings <- function(data) {
  if (!all(c("studlab", "treat") %in% names(data))) return(list())
  unit_cols <- c("studlab", if ("outcome" %in% names(data)) "outcome")
  unit <- do.call(paste, c(lapply(data[unit_cols], as.character), sep = " / "))
  treat <- as.character(data$treat)
  arm  <- paste(unit, treat, sep = "\r")
  batches <- list()
  row_list <- function(rows) paste(rows + 1L, collapse = ", ")

  dup_rows <- split(seq_along(arm), arm)
  dup_rows <- dup_rows[lengths(dup_rows) > 1L]
  if (length(dup_rows)) {
    first <- vapply(dup_rows, `[`, integer(1), 1L)
    batches[[length(batches) + 1L]] <- .pma_findings_batch(
      "warning", "treat", first + 1L,
      vapply(dup_rows, row_list, character(1)), "",
      sprintf(paste0("%s, arm \"%s\" appears on %d rows; they will be ",
                     "combined into one arm (Cochrane Handbook 6.5.2.10)."),
              unit[first], treat[first], lengths(dup_rows)))
  }

  unit_rows <- split(seq_along(unit), unit)
  n_arms <- vapply(unit_rows, function(i) length(unique(treat[i])), integer(1))
  bad <- unit_rows[n_arms != 2L]
  if (length(bad)) {
    first <- vapply(bad, `[`, integer(1), 1L)
    batches[[length(batches) + 1L]] <- .pma_findings_batch(
      "error", "treat", first + 1L, vapply(bad, row_list, character(1)), "",
      sprintf("%s has %d arm(s); a pairwise comparison needs exactly 2.",
              names(bad), n_arms[n_arms != 2L]))
  }
  batches
}

# One line for the summary above the list.
pma_check_summary <- function(findings) {
  n_err  <- sum(findings$severity == "error")
  n_warn <- sum(findings$severity == "warning")
  if (n_err + n_warn == 0) return("No problems found. Ready to load.")
  parts <- c(if (n_err) sprintf("%d problem%s to fix", n_err,
                                if (n_err == 1) "" else "s"),
             if (n_warn) sprintf("%d warning%s", n_warn,
                                 if (n_warn == 1) "" else "s"))
  paste0(paste(parts, collapse = " and "), ".")
}
