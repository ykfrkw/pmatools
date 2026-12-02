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
# THE RULE FOR A NEW CHECK: it belongs here when it can name the row or
# column at fault from the raw table alone. A check that needs the fitted
# analysis belongs in Step 2.

.pma_finding <- function(severity, column, rows, cell, message) {
  data.frame(severity = severity, column = column,
             rows = paste(rows[!is.na(rows)], collapse = ", "), cell = cell,
             message = message, stringsAsFactors = FALSE)
}

# Every cell-level and table-level problem: errors first, then by row, with
# whole-table findings ahead of the cells.
pma_check_study_table <- function(data) {
  findings <- list()
  add <- function(...) findings[[length(findings) + 1L]] <<- .pma_finding(...)
  cols <- names(data)
  position <- function(role) match(role, cols)

  for (role in setdiff(PMA_MAPPING_REQUIRED, cols)) {
    add("error", role, NA_integer_, "",
        sprintf("No column is mapped to %s (%s). Choose one in the column mapping.",
                PMA_ROLE_LABELS[[role]], role))
  }
  has_measure <- "event" %in% cols || all(c("mean", "sd") %in% cols)
  if (!has_measure) {
    add("warning", "event", NA_integer_, "",
        paste0("No Events column, and no Mean + SD pair: Step 2 will have ",
               "nothing to pool. Map one in the column mapping."))
  }

  for (role in intersect(c("studlab", "treat"), cols)) {
    blank <- which(is.na(data[[role]]) | !nzchar(trimws(as.character(data[[role]]))))
    for (i in blank) {
      add("error", role, i + 1L, pma_cell_ref(position(role), i),
          sprintf("%s is blank.", PMA_ROLE_LABELS[[role]]))
    }
  }

  for (role in intersect(PMA_NUMERIC_ROLES, cols)) {
    for (i in which(pma_is_non_numeric_cell(data[[role]]))) {
      add("error", role, i + 1L, pma_cell_ref(position(role), i),
          sprintf("%s is \"%s\", not a number.", PMA_ROLE_LABELS[[role]],
                  trimws(as.character(data[[role]][i]))))
    }
  }

  num <- function(role) if (role %in% cols) pma_parse_number(data[[role]])
  n <- num("n")
  if (!is.null(n)) {
    for (i in which(is.na(n) & !pma_is_non_numeric_cell(data$n))) {
      add("error", "n", i + 1L, pma_cell_ref(position("n"), i),
          "Sample size is blank; every arm needs one.")
    }
  }
  for (role in intersect(c("n", "event", "sd"), cols)) {
    for (i in which(!is.na(num(role)) & num(role) < 0)) {
      add("error", role, i + 1L, pma_cell_ref(position(role), i),
          sprintf("%s is negative.", PMA_ROLE_LABELS[[role]]))
    }
  }
  event <- num("event")
  if (!is.null(n) && !is.null(event)) {
    for (i in which(!is.na(n) & !is.na(event) & event > n)) {
      add("error", "event", i + 1L, pma_cell_ref(position("event"), i),
          sprintf("Events (%s) exceed the sample size (%s).",
                  format(event[i]), format(n[i])))
    }
  }

  findings <- c(findings, .pma_arm_findings(data))
  if (!length(findings)) {
    return(data.frame(severity = character(0), column = character(0),
                      rows = character(0), cell = character(0),
                      message = character(0), stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, findings)
  first_row <- suppressWarnings(as.integer(sub(",.*$", "", out$rows)))
  out <- out[order(out$severity != "error", first_row, na.last = FALSE), ,
             drop = FALSE]
  rownames(out) <- NULL
  out
}

# Arm structure per study unit (study, or study x outcome): duplicate
# study x arm rows, and units that do not come to exactly two arms.
.pma_arm_findings <- function(data) {
  if (!all(c("studlab", "treat") %in% names(data))) return(list())
  unit_cols <- c("studlab", if ("outcome" %in% names(data)) "outcome")
  unit <- do.call(paste, c(lapply(data[unit_cols], as.character), sep = " / "))
  arm  <- paste(unit, as.character(data$treat), sep = "\r")
  findings <- list()

  for (key in unique(arm[duplicated(arm)])) {
    rows <- which(arm == key)
    findings[[length(findings) + 1L]] <- .pma_finding(
      "warning", "treat", rows + 1L, "",
      sprintf(paste0("%s, arm \"%s\" appears on %d rows; they will be ",
                     "combined into one arm (Cochrane Handbook 6.5.2.10)."),
              unit[rows[1]], data$treat[rows[1]], length(rows)))
  }
  arms_per_unit <- tapply(as.character(data$treat), unit,
                          function(t) length(unique(t)))
  for (u in names(arms_per_unit)[arms_per_unit != 2]) {
    rows <- which(unit == u)
    findings[[length(findings) + 1L]] <- .pma_finding(
      "error", "treat", rows + 1L, "",
      sprintf("%s has %d arm(s); a pairwise comparison needs exactly 2.",
              u, arms_per_unit[[u]]))
  }
  findings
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
