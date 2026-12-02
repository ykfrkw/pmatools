# session_summary.R - the two dialogs Load session shows: "Load this
# session?" before anything is replaced, and what came back afterwards
#
# Pure: a parsed session (R/session_io.R) or the restore record
# R/session_server.R keeps, in; a shiny::modalDialog(), out. Every string that
# came from the file (outcome names, ids, warnings) reaches the page through
# htmltools tags, which escape it.
#
# THE ADMISSION RULE: what the reviewer is TOLD about a load belongs here; what
# the load DOES belongs in R/session_server.R.

pma_session_confirm_modal <- function(parsed) {
  s <- parsed$session
  shiny::modalDialog(
    title = "Load this session?",
    htmltools::p(sprintf("Saved %s: %d data rows, %d saved outcome(s).",
                         s$saved_at %||% "(unknown time)", nrow(s$data),
                         length(s$outcomes))),
    htmltools::p(paste0("Loading replaces the data, the Step 2 and Step 3 ",
                        "answers and the saved outcomes in this window. ",
                        "Save the current session first if you need it.")),
    if (length(parsed$warnings)) {
      htmltools::tags$ul(lapply(parsed$warnings, htmltools::tags$li))
    },
    footer = htmltools::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton("session_load_confirm", "Load session",
                          class = "btn-primary")))
}

# `r` is the restore record: parsed, bank (rebuild results), unresolved_step2 /
# unresolved_step3 (ids the browser could not restore), pubias_missing_ok.
pma_session_summary_modal <- function(r, ma_ran) {
  s <- r$parsed$session
  li <- htmltools::tags$li
  bank <- r$bank %||% list()
  bank_lines <- lapply(bank, function(b) {
    if (isTRUE(b$ok) && is.null(b$note)) return(NULL)
    li(sprintf("Saved outcome \"%s\": %s", b$name,
               if (isTRUE(b$ok)) b$note else paste("not restored -", b$note)))
  })
  n_bank <- sum(vapply(bank, function(b) isTRUE(b$ok), logical(1)))
  restored <- function(saved, unresolved) {
    sprintf("%d of %d restored.", length(saved) - length(unresolved),
            length(saved))
  }
  missing <- c(r$unresolved_step2, r$unresolved_step3)
  if (!is.null(s$pubias_missing) && !isTRUE(r$pubias_missing_ok)) {
    missing <- c(missing, "the publication-bias missing-results table")
  }
  shiny::modalDialog(
    title = if (ma_ran) "Session loaded" else "Session partly loaded",
    htmltools::div(class = "pma-session-summary",
      htmltools::tags$ul(
        li(sprintf("Data: %d rows.", nrow(s$data))),
        li(sprintf("Saved outcomes: %d of %d restored.", n_bank,
                   length(bank))),
        li(paste("Step 2 settings:", restored(s$inputs$step2,
                                              r$unresolved_step2))),
        if (ma_ran) {
          li(paste("Step 3 answers:", restored(s$inputs$step3,
                                               r$unresolved_step3)))
        } else {
          li(paste0("The analysis did not run, so the Step 3 answers were ",
                    "not restored. Check the Step 2 settings and run it."))
        },
        li(paste0("Domain confirmations are not restored: re-confirm each ",
                  "domain in Step 3."))),
      if (length(missing)) htmltools::tagList(
        htmltools::p("Could not be restored:"),
        htmltools::tags$ul(lapply(missing, li))),
      if (length(bank_lines) || length(r$parsed$warnings)) htmltools::tagList(
        htmltools::p("Notes:"),
        htmltools::tags$ul(bank_lines, lapply(r$parsed$warnings, li)))),
    easyClose = TRUE, footer = shiny::modalButton("OK"))
}
