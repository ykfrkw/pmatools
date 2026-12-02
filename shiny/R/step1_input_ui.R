# step1_input_ui.R - Step 1's drop zone, column mapping table and live check
#
# The on-screen half of the Step 1 input aids, plus the small server function
# that feeds them. Three pieces, in the order a reviewer meets them:
#
#   - the drop zone around fileInput("data_file"); the upload stays Shiny's,
#     www/data-input.js only hands a dropped file to that input.
#   - the column mapping table, one native <select id="map_<role>"> per role:
#     open when a field needs the reviewer, collapsed as a confirmation.
#   - the live check: problems by spreadsheet address plus the first rows
#     with offending cells marked, before Load data is pressed.
#
# Reads the pure rules in R/step1_input.R and R/step1_table_check.R; called
# from R/step1_data.R, which owns raw() and the load. Styles and scripts ship
# as one htmltools dependency (www/data-input.*), shared with Step 2.
#
# THE RULE FOR A NEW FUNCTION: it belongs here when it renders, or reactively
# feeds, one of the three pieces above. A rule about what a column or cell
# means belongs in the pure files; anything about the loaded, ingested data
# belongs in R/step1_data.R.

PMA_UPLOAD_TYPES <- c(".csv", ".tsv", ".xlsx")
PMA_PREVIEW_ROWS <- 6L
# Listed problems; past this a "+N more" line stands in for the rest.
PMA_CHECK_MAX_LISTED <- 200L

# Loaded into <head> once, however often the step body is rebuilt. href "."
# resolves against the app root, so it survives the shinyapps.io sub-path.
pma_data_input_dependency <- function() {
  htmltools::htmlDependency(
    "pma-data-input", "1.0.0", src = c(href = "."),
    stylesheet = "data-input.css", script = "data-input.js")
}

pma_file_dropzone <- function() {
  htmltools::div(
    class = "pma-dropzone", id = "data_file_dropzone",
    htmltools::p(class = "pma-dropzone-title",
                 "Drag a file here, or click to choose one"),
    shiny::fileInput("data_file", "Data file", accept = PMA_UPLOAD_TYPES,
                     width = "100%"),
    htmltools::p(class = "pma-dropzone-hint", id = "data_file_hint",
                 sprintf("Accepted: %s. Up to 10 MB; larger files are rejected.",
                         paste(PMA_UPLOAD_TYPES, collapse = ", "))),
    shiny::uiOutput("data_file_meta")
  )
}

pma_file_meta_ui <- function(file) {
  if (is.null(file)) return(NULL)
  htmltools::p(
    class = "pma-dropzone-meta", role = "status",
    htmltools::strong(file$name[1]),
    paste0(" - ", pma_format_bytes(file$size[1]),
           ". Check the columns below, then press Load data."))
}

.pma_status_text <- c(detected = "Recognised",
                      guessed  = "Guessed - please check",
                      chosen   = "Your choice",
                      ambiguous = "Several columns fit - please choose",
                      missing  = "Not found",
                      absent   = "Not in data (optional)")

# One row of the mapping table. The <label> sits in the row header and points
# at the select, so the field name is the select's accessible name; the
# status (and any problem) is tied to it with aria-describedby.
.pma_mapping_row <- function(row, columns, selected, problem) {
  id <- paste0("map_", row$role)
  status_id <- paste0(id, "_status")
  problem_id <- paste0(id, "_problem")
  is_blank <- is.na(selected) || !nzchar(selected)
  status <- if (is_blank) {
    if (identical(row$status, "ambiguous")) "ambiguous"
    else if (row$required) "missing" else "absent"
  } else if (!identical(selected, row$column)) {
    "chosen"
  } else {
    row$status
  }
  name <- paste0(row$label, if (row$required) " (required)")
  choices <- c(stats::setNames("", "(not in my data)"),
               stats::setNames(columns, columns))
  select <- htmltools::tags$select(
    id = id, class = "form-select form-select-sm",
    `aria-describedby` = paste(c(status_id, if (length(problem)) problem_id),
                               collapse = " "),
    `aria-invalid` = if (length(problem) || (row$required && is_blank)) "true",
    lapply(seq_along(choices), function(i) {
      htmltools::tags$option(value = choices[[i]], names(choices)[i],
                             selected = if (identical(choices[[i]], selected %||% "")) NA)
    }))
  htmltools::tags$tr(
    class = paste0("pma-map-", status),
    htmltools::tags$th(scope = "row", htmltools::tags$label(`for` = id, name)),
    htmltools::tags$td(
      htmltools::div(class = "shiny-input-container pma-map-select", select),
      if (length(problem)) {
        htmltools::div(class = "pma-field-error", id = problem_id, problem)
      }),
    htmltools::tags$td(htmltools::span(class = "pma-map-status", id = status_id,
                                       .pma_status_text[[status]])))
}

# `selected` is a named character vector, role -> column, already resolved
# from the reviewer's last choices or the guess.
#
# Open when a field needs the reviewer, and also once they have changed any
# field: the table is re-rendered on every choice, and must not snap shut on
# someone who opened it to edit.
pma_mapping_table_ui <- function(guess, columns, selected, problems) {
  needs_review <- pma_mapping_needs_review(guess)
  guessed <- ifelse(is.na(guess$column), "", guess$column)
  is_edited <- !identical(unname(selected[guess$role]), guessed)
  is_open <- needs_review || is_edited || length(problems) > 0
  rows <- lapply(seq_len(nrow(guess)), function(i) {
    role <- guess$role[i]
    .pma_mapping_row(guess[i, ], columns, selected[[role]],
                     if (role %in% names(problems)) problems[[role]])
  })
  summary_text <- if (needs_review) {
    "Column mapping - some fields need your choice"
  } else {
    "Column mapping - all required columns recognised"
  }
  htmltools::tags$details(
    class = "pma-mapping", id = "column_mapping", open = if (is_open) NA,
    htmltools::tags$summary(summary_text),
    if (needs_review) {
      htmltools::p(class = "pma-card-subtitle",
        "Tell the app which of your columns holds each field. Guesses are ",
        "pre-selected; the file itself is not changed. A binary outcome needs ",
        "Events, a continuous one Mean and SD.")
    },
    htmltools::tags$table(
      class = "pma-mapping-table",
      htmltools::tags$caption(class = "visually-hidden",
                              "Required field to your column"),
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th(scope = "col", "Field"),
        htmltools::tags$th(scope = "col", "Your column"),
        htmltools::tags$th(scope = "col", "Status"))),
      htmltools::tags$tbody(rows)))
}

# The first rows of the table, offending cells marked. `findings` carries
# sheet addresses; the cell text is repeated for screen readers because a
# coloured background says nothing to them.
# Headers are the reviewer's own, with the field each now fills beneath it
# (`roles` = the mapped frame's names, position for position).
.pma_preview_table <- function(data, roles, findings) {
  shown <- utils::head(data, PMA_PREVIEW_ROWS)
  flagged <- findings[nzchar(findings$cell), , drop = FALSE]
  header <- lapply(seq_along(shown), function(j) {
    role <- roles[j]
    htmltools::tags$th(scope = "col", names(shown)[j],
      if (role %in% PMA_MAPPABLE_ROLES) {
        htmltools::span(class = "pma-role-chip",
                        paste0("= ", PMA_ROLE_LABELS[[role]]))
      })
  })
  body <- lapply(seq_len(nrow(shown)), function(i) {
    htmltools::tags$tr(
      htmltools::tags$th(scope = "row", i + 1L),
      lapply(seq_along(shown), function(j) {
        ref <- pma_cell_ref(j, i)
        hit <- flagged$message[flagged$cell == ref]
        value <- shown[[j]][i]
        htmltools::tags$td(
          class = if (length(hit)) "pma-cell-error",
          title = if (length(hit)) paste(hit, collapse = " "),
          if (is.na(value)) "" else as.character(value),
          if (length(hit)) htmltools::span(class = "visually-hidden",
                                           paste0(" (", ref, ": ", hit[1], ")")))
      }))
  })
  htmltools::div(
    class = "pma-check-preview", tabindex = "0", role = "region",
    `aria-label` = sprintf("First %d rows of your table", nrow(shown)),
    htmltools::tags$table(
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th(scope = "col", htmltools::span(class = "visually-hidden", "Row")),
        header)),
      htmltools::tags$tbody(body)))
}

# `raw_data` is the frame as read (or list(error = ...)); `mapped` the same
# frame with the mapping applied.
pma_table_check_ui <- function(raw_data, mapped) {
  if (pma_is_error_result(raw_data)) {
    return(htmltools::div(
      class = "pma-check", id = "data_check",
      htmltools::p(class = "pma-check-summary pma-check-bad",
                   id = "data_check_summary", role = "status",
                   raw_data$error)))
  }
  findings <- pma_check_study_table(mapped)
  is_clean <- !any(findings$severity == "error")
  # The list is capped; the summary line above it still counts everything.
  n_hidden <- max(nrow(findings) - PMA_CHECK_MAX_LISTED, 0L)
  items <- lapply(seq_len(min(nrow(findings), PMA_CHECK_MAX_LISTED)), function(i) {
    f <- findings[i, ]
    where <- if (nzchar(f$cell)) f$cell else if (nzchar(f$rows)) paste("Rows", f$rows)
    htmltools::tags$li(
      class = paste0("pma-finding-", f$severity),
      htmltools::span(class = "pma-finding-tag",
                      if (f$severity == "error") "Fix" else "Note"),
      if (!is.null(where)) htmltools::strong(paste0(where, ": ")),
      f$message)
  })
  htmltools::div(
    class = "pma-check", id = "data_check",
    htmltools::p(class = paste("pma-check-summary",
                               if (is_clean) "pma-check-ok" else "pma-check-bad"),
                 id = "data_check_summary", role = "status",
                 sprintf("%d rows, %d columns. ", nrow(raw_data), ncol(raw_data)),
                 pma_check_summary(findings)),
    if (length(items)) {
      htmltools::tags$ul(
        class = "pma-check-list", id = "data_check_list", items,
        if (n_hidden) {
          htmltools::tags$li(class = "pma-check-more",
            sprintf("+%d more not listed. Fix the ones above and the list updates.",
                    n_hidden))
        })
    },
    .pma_preview_table(raw_data, names(mapped), findings))
}

# Feeds the three outputs and returns list(mapping = <reactive>): the
# role -> column vector step1_server() applies before ingest_data(). `raw` is
# step1_server()'s reader; `is_table_input` says whether the current source is
# the reviewer's own table (upload or paste) rather than a bundled sample.
step1_input_server <- function(input, output, session, raw, is_table_input) {
  # Set only when a table with different column NAMES arrives, so editing a
  # pasted table's cells - or a paste that is momentarily unparseable, or a
  # detour through the sample dataset - keeps the reviewer's choices.
  columns <- shiny::reactiveVal(NULL)
  guess   <- shiny::reactiveVal(NULL)
  # role -> column: the guess for the current table, overwritten by each
  # select the reviewer actually changes. Server-side, so a rebuilt Step 1
  # body (app.R re-renders it on every step change) gets the choices back.
  mapping <- shiny::reactiveVal(NULL)

  shiny::observe({
    table <- if (isTRUE(is_table_input())) raw()
    if (!is.data.frame(table)) return()
    if (identical(names(table), shiny::isolate(columns()))) return()
    g <- pma_guess_column_mapping(table)
    columns(names(table))
    guess(g)
    mapping(stats::setNames(ifelse(is.na(g$column), "", g$column), g$role))
  })

  # Only a select whose value CHANGED is applied. An input value outlives its
  # widget, so the selects of a previous table still hold that table's
  # choices; reading them wholesale would carry a stale "(not in my data)"
  # over onto a new table whose guess had found the column.
  last_seen <- list()
  shiny::observe({
    current <- shiny::isolate(mapping())
    cols <- shiny::isolate(columns())
    for (role in PMA_MAPPABLE_ROLES) {
      v <- input[[paste0("map_", role)]]
      if (identical(v, last_seen[[role]])) next
      last_seen[[role]] <<- v
      if (is.null(v) || is.null(current) || (nzchar(v) && !v %in% cols)) next
      current[[role]] <- v
    }
    if (!identical(current, shiny::isolate(mapping()))) mapping(current)
  })

  # Re-rendered on every choice so each row's status and clash message stay
  # true; www/data-input.js puts focus back on the select that was changed.
  output$column_mapping_ui <- shiny::renderUI({
    g <- guess()
    cols <- columns()
    m <- mapping()
    if (is.null(g) || is.null(cols) || is.null(m)) return(NULL)
    pma_mapping_table_ui(g, cols, m, pma_mapping_problems(m))
  })

  output$data_check_ui <- shiny::renderUI({
    if (!isTRUE(is_table_input())) return(NULL)
    table <- raw()
    if (is.null(table)) return(NULL)
    m <- mapping()
    problems <- pma_mapping_problems(m)
    mapped <- if (is.data.frame(table)) pma_apply_column_mapping(table, m) else table
    htmltools::tagList(
      if (length(problems)) {
        pma_banner(htmltools::strong("Column mapping: "), unique(problems)[1])
      },
      pma_table_check_ui(table, mapped))
  })

  output$data_file_meta <- shiny::renderUI(pma_file_meta_ui(input$data_file))

  list(mapping = mapping)
}
