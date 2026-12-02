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

# Header rules for columns the package's alias list does not know. Matching is
# on whole TOKENS of the normalised header ("risk_of_bias_overall" ->
# risk, of, bias, overall), never on substrings: "stud" in "study_year" or
# "group" in "subgroup" is how a substring rule goes wrong. Per role:
#   whole  - the entire header (score 3)
#   tokens - any one token, or a run of tokens written with "_" (score 2)
#   stems  - a token starting with this stem (score 1; "responders")
#   veto   - any one of these tokens disqualifies the column outright
#            (sample_id is an identifier, std_err a standard error)
# The best-scoring column wins; a TIE leaves the role unset, status
# "ambiguous", because the reviewer has to choose. Roles are resolved in
# this order, most- to least-specific, and a claimed column is gone for the
# rest: `n_events` must reach `event` before the `n` token rule sees it.
PMA_GUESS_RULES <- list(
  indirectness = list(whole = "indirectness", tokens = "indirectness",
                      stems = "indirect", veto = character(0)),
  rob = list(whole = c("rob", "rob2", "risk_of_bias", "rob_overall"),
             tokens = c("rob", "rob2", "risk_of_bias"), stems = character(0),
             veto = c("publication", "pub", "reporting", "selection")),
  sd = list(whole = c("sd", "stdev", "stddev", "std_dev", "s_d",
                      "standard_deviation"),
            tokens = c("sd", "stdev", "stddev", "deviation"),
            stems = character(0),
            veto = c("se", "sem", "err", "error", "age")),
  mean = list(whole = c("mean", "means", "average", "avg"),
              tokens = c("mean", "average", "avg"), stems = character(0),
              veto = c("se", "sem", "err", "error", "sd", "age")),
  event = list(whole = c("event", "events", "responders", "cases", "deaths",
                         "remissions", "remitters", "successes"),
               tokens = c("event", "events", "responders", "responder",
                          "response", "remission", "remitters", "cases",
                          "deaths", "death", "successes"),
               stems = c("respon", "remi"),
               veto = c("id", "rate", "pct", "percent", "prop", "proportion",
                        "time", "mean", "sd")),
  studlab = list(whole = c("study", "author", "trial", "reference",
                           "citation", "name", "label", "first_author"),
                 tokens = c("study", "author", "trial", "reference",
                            "citation", "studlab"),
                 stems = character(0),
                 veto = c("year", "date", "n", "size", "design", "type",
                          "country", "registration", "registry", "duration",
                          "weeks", "mean", "sd", "arm", "arms")),
  treat = list(whole = c("arm", "arms", "treatment", "treat", "intervention",
                         "condition", "allocation"),
               tokens = c("arm", "arms", "treat", "treatment", "intervention",
                          "condition", "allocation"),
               stems = c("interv", "allocat"),
               veto = c("n", "size", "mean", "sd", "duration", "type", "id",
                        "weeks", "dose")),
  n = list(whole = c("n", "total", "randomized", "randomised", "n_total",
                     "sample_size", "participants", "patients", "subjects"),
           tokens = c("n", "total", "randomized", "randomised",
                      "participants", "patients", "subjects"),
           stems = character(0),
           veto = c("id", "event", "events", "responders", "cases", "deaths",
                    "mean", "sd", "se", "year", "age", "female", "male",
                    "dropout", "dropouts", "withdrawn", "lost"))
)

# Lower-case, non-alphanumerics folded to "_", so "Risk of bias" and
# "risk-of-bias" meet the same rule; "studyYear" splits at the case change.
.pma_normalise_header <- function(x) {
  x <- gsub("([a-z])([A-Z][a-z])", "\\1_\\2", x)
  gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(x)))
}

# 0-3 per header for one role's rule (see PMA_GUESS_RULES); 0 when vetoed.
.pma_guess_score <- function(normalised, rule) {
  vapply(normalised, function(header) {
    tokens <- strsplit(header, "_", fixed = TRUE)[[1]]
    if (any(tokens %in% rule$veto)) return(0)
    if (header %in% rule$whole) return(3)
    if (any(tokens %in% rule$tokens)) return(2)
    # A multi-word token ("risk_of_bias") matches a whole run of tokens.
    phrases <- rule$tokens[grepl("_", rule$tokens, fixed = TRUE)]
    padded <- paste0("_", header, "_")
    if (any(vapply(paste0("_", phrases, "_"), grepl, logical(1),
                   x = padded, fixed = TRUE))) return(2)
    if (length(rule$stems) &&
        any(startsWith(rep(tokens, each = length(rule$stems)),
                       rep(rule$stems, times = length(tokens))))) return(1)
    0
  }, numeric(1), USE.NAMES = FALSE)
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
# "ambiguous" = several columns fit equally well, so none is picked,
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
  for (role in names(PMA_GUESS_RULES)) {
    if (!is.na(column[[role]])) next
    if (measure_found && role %in% c("event", "mean", "sd")) next
    score <- .pma_guess_score(normalised, PMA_GUESS_RULES[[role]])
    if (role %in% PMA_NUMERIC_ROLES) {
      score[!vapply(unclaimed, function(col) {
        .pma_is_mostly_numeric(data[[col]])
      }, logical(1))] <- 0
    }
    if (!length(score) || max(score) == 0) next
    best <- which(score == max(score))
    if (length(best) > 1) {
      status[[role]] <- "ambiguous"
      next
    }
    pick <- best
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
  tryCatch(
    utils::read.table(text = text, sep = sep, header = TRUE,
                      stringsAsFactors = FALSE, quote = "\"",
                      na.strings = PMA_BLANK_CELLS, comment.char = ""),
    error = function(e) stop(.pma_paste_error_message(conditionMessage(e)),
                             call. = FALSE))
}

# read.table's complaints when a row's cell count differs from the header's -
# most often a comma inside a cell that was quoted with ' (not a quote here) -
# say nothing a reviewer can act on. "duplicate 'row.names' are not allowed"
# is read.table promoting the extra column to row names.
.pma_paste_error_message <- function(msg) {
  is_ragged <- grepl("row.names|more columns than column names|did not have",
                     msg)
  if (!is_ragged) return(msg)
  line <- regmatches(msg, regexpr("line [0-9]+", msg))
  paste0(
    "Some rows do not have as many cells as the header row",
    if (length(line)) paste0(" (", line, ")"), ". ",
    "Use double quotes around cells that contain commas or tabs, ",
    "e.g. \"Smith, 2020\"")
}

# "12.3 KB". Base 1024, one decimal above bytes.
pma_format_bytes <- function(bytes) {
  if (is.null(bytes) || is.na(bytes)) return("")
  units <- c("bytes", "KB", "MB", "GB")
  power <- if (bytes < 1024) 0 else min(floor(log(bytes, 1024)), 3)
  if (power == 0) return(sprintf("%d bytes", as.integer(bytes)))
  sprintf("%.1f %s", bytes / 1024^power, units[power + 1])
}
