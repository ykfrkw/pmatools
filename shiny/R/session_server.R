# session_server.R - the Save session / Load session controls and the
# restore sequence behind them
#
# Owns the two buttons (in a Step 4 card and in a compact header menu), the
# download handler that writes R/session_io.R's JSON, the upload handler that
# reads it back, and the restore sequence. Nothing is stored on the server:
# a shinyapps.io instance is ephemeral, so the file the reviewer downloads IS
# the saved session.
#
# WHY THE RESTORE IS A SEQUENCE. Step 2 and Step 3 widgets exist only while
# their step is on screen, several are built by renderUI from other answers
# (the arm values from the treatment column, the threshold boxes from the
# clinical question, the publication-bias wizard one question at a time), and
# Step 3 needs an analysis before it has anything to answer. So the restore
# runs in phases, each acknowledged by the browser:
#
#   0. server: data, per-study table, mirrored state, rebuilt outcome bank;
#      a fresh outcome generation, so no answer remembered from before the
#      load can be put back (R/outcome_provenance.R); then go to Step 2.
#   1. browser (www/session.js): apply the Step 2 inputs through their own
#      bindings, retrying until each widget exists and holds its value, then
#      press Run analysis; report what would not take.
#   2. server: wait for state$ma, go to Step 3.
#   3. browser: the same for the Step 3 answers.
#   4. server: show what was restored and what was not.
#
# Domain confirmations are NOT restored, for the reason pma_restorable_input_ids()
# gives: a confirmation says "I have looked at what is on screen", and a
# re-tick is cheap. The summary says so.
#
# Reads: state, input; R/session_io.R, R/session_rebuild.R. Produces: UI
# functions, outputs `session_save` / `session_save_header`, and the
# `pma-session-apply` custom message. Called from step4_server().
#
# THE ADMISSION RULE: a helper belongs here when it needs `session`, `input`,
# `output` or `state`. A pure helper about the file belongs in R/session_io.R.

PMA_SESSION_SUFFIXES <- c("", "_header")
PMA_SESSION_MA_WAIT_MS <- 20000

# The two buttons. `suffix` keeps the ids of the Step 4 copy and the header
# copy apart; both are wired by pma_session_server().
pma_session_controls_ui <- function(suffix = "") {
  htmltools::tagList(
    pma_ux_dependency(script = "session.js"),
    htmltools::div(
      class = "pma-session-controls",
      shiny::downloadButton(paste0("session_save", suffix), "Save session",
                            class = "btn btn-outline-secondary btn-sm"),
      shiny::fileInput(paste0("session_load", suffix), NULL,
                       accept = c(".json", "application/json"),
                       buttonLabel = "Load session...",
                       placeholder = "a .json session file")
    )
  )
}

# The compact header menu, for the app shell to place.
pma_session_menu_ui <- function() {
  htmltools::tags$details(
    class = "pma-session-menu",
    htmltools::tags$summary("Session"),
    pma_session_controls_ui("_header"))
}

pma_session_server <- function(input, output, session, state) {
  restore <- shiny::reactiveVal(NULL)

  snapshot <- function() {
    shiny::isolate(pma_session_build(
      inputs = shiny::reactiveValuesToList(input),
      state_values = lapply(stats::setNames(nm = PMA_SESSION_STATE_FIELDS),
                            function(f) state[[f]]),
      data = state$data, rob_table = state$rob_table,
      outcomes = state$outcomes))
  }

  for (suffix in PMA_SESSION_SUFFIXES) local({
    sfx <- suffix
    output[[paste0("session_save", sfx)]] <- shiny::downloadHandler(
      filename = function() {
        sprintf("pmatools-session-%s.json", format(Sys.time(), "%Y%m%d-%H%M"))
      },
      content = function(file) {
        writeLines(pma_session_to_json(snapshot()), file, useBytes = TRUE)
      },
      contentType = "application/json")

    shiny::observeEvent(input[[paste0("session_load", sfx)]], {
      f <- input[[paste0("session_load", sfx)]]
      text <- tryCatch(paste(readLines(f$datapath, warn = FALSE,
                                       encoding = "UTF-8"), collapse = "\n"),
                       error = function(e) "")
      parsed <- pma_session_parse(text)
      if (!isTRUE(parsed$ok)) {
        shiny::showNotification(parsed$errors, type = "error", duration = 10)
        return()
      }
      restore(list(parsed = parsed, token = NULL))
      shiny::showModal(shiny::modalDialog(
        title = "Load this session?",
        htmltools::p(sprintf(paste0("Saved %s: %d data rows, %d saved ",
                                    "outcome(s)."),
                             parsed$session$saved_at %||% "(unknown time)",
                             nrow(parsed$session$data),
                             length(parsed$session$outcomes))),
        htmltools::p(paste0("Loading replaces the data, the Step 2 and Step 3 ",
                            "answers and the saved outcomes in this window. ",
                            "Save the current session first if you need it.")),
        if (length(parsed$warnings)) {
          htmltools::tags$ul(lapply(parsed$warnings, htmltools::tags$li))
        },
        footer = htmltools::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("session_load_confirm", "Load session",
                              class = "btn-primary"))))
    }, ignoreInit = TRUE)
  })

  # The token ties the browser's acknowledgement to this restore, so a late
  # reply from an abandoned one cannot advance a newer one.
  send_phase <- function(phase, inputs, click = NULL) shiny::isolate({
    token <- paste0(phase, "-", format(as.numeric(Sys.time()) * 1000,
                                       digits = 15))
    r <- restore()
    r$token <- token
    restore(r)
    items <- lapply(names(inputs), function(id) {
      list(id = id, value = inputs[[id]])
    })
    session$sendCustomMessage("pma-session-apply", list(
      token = token, phase = phase, inputs = items, click = click))
  })

  shiny::observeEvent(input$session_load_confirm, {
    shiny::removeModal()
    r <- restore()
    if (is.null(r)) return()
    s <- r$parsed$session
    rebuilt <- pma_session_rebuild_outcomes(s$outcomes)
    r$bank <- rebuilt$results
    restore(r)
    .pma_session_apply_state(state, s, rebuilt$outcomes, session)
    send_phase("step2", s$inputs$step2, click = "run_ma")
  }, ignoreInit = TRUE)

  waiting_since <- shiny::reactiveVal(NULL)

  shiny::observeEvent(input$pma_session_phase_done, {
    done <- input$pma_session_phase_done
    r <- restore()
    if (is.null(r) || !identical(done$token, r$token)) return()
    r[[paste0("unresolved_", done$phase)]] <- unlist(done$unresolved)
    restore(r)
    if (identical(done$phase, "step2")) {
      waiting_since(Sys.time())
    } else {
      .pma_session_finish(r, ma_ran = TRUE)
      restore(NULL)
    }
  }, ignoreInit = TRUE)

  # Phase 2: Step 3 needs the analysis Step 2 has just been asked to run.
  shiny::observe({
    since <- waiting_since()
    if (is.null(since)) return()
    if (!is.null(state$ma)) {
      waiting_since(NULL)
      state$step <- 3L
      send_phase("step3", shiny::isolate(restore())$parsed$session$inputs$step3)
      return()
    }
    if (difftime(Sys.time(), since, units = "secs") * 1000 >
        PMA_SESSION_MA_WAIT_MS) {
      waiting_since(NULL)
      .pma_session_finish(shiny::isolate(restore()), ma_ran = FALSE)
      restore(NULL)
      return()
    }
    shiny::invalidateLater(300)
  })
}

# Phase 0. Everything that is state rather than an input, in one place.
.pma_session_apply_state <- function(state, s, outcomes, session) {
  saved <- s$state
  # Clearing the signature first makes the restored analysis read as the
  # FIRST analysis of a fresh outcome to app.R's provenance guard, so it does
  # not void the answers about to be restored.
  state$outcome_sig <- NULL
  state$ma <- NULL
  state$ma_blocked <- NULL
  state$regular_ma <- NULL
  state$rare <- NULL
  state$grade <- NULL
  state$domain_confirmed <- NULL
  uid_numbers <- suppressWarnings(as.integer(sub("^outcome-", "",
    c(saved$outcome_uid, vapply(outcomes, pma_outcome_uid, character(1))))))
  gen <- max(c(shiny::isolate(state$outcome_gen), saved$outcome_gen,
               uid_numbers, 1L), na.rm = TRUE) + 1L
  state$outcome_gen <- gen
  state$outcome_uid <- saved$outcome_uid %||% paste0("outcome-", gen)
  for (f in c("outcome_name", "small_values", "outcome_type",
              "outcome_follow_up", "outcome_unit", "arm_e", "arm_c")) {
    state[[f]] <- saved[[f]]
  }
  state$rob_some_concerns <- saved$rob_some_concerns %||% "low"
  state$rule_set <- saved$rule_set %||% "core_grade_guide"
  state$sof_primary <- intersect(saved$sof_primary %||% character(0),
                                 names(outcomes))
  # data_edits as well as data: Step 1 re-commits data_edits over its own
  # last load whenever the per-study table changes, and without this it would
  # put the PREVIOUS dataset back.
  state$data <- s$data
  state$data_edits <- s$data
  state$rob_table <- s$rob_table
  state$outcomes <- outcomes
  if (is.function(state$step2_reset)) state$step2_reset()
  if (is.function(state$step3_reset)) state$step3_reset()
  pma_clear_outcome_confirmations(session)
  state$step <- 2L
  invisible(NULL)
}

# Phase 4. The modal that says what came back.
.pma_session_finish <- function(r, ma_ran) {
  s <- r$parsed$session
  li <- htmltools::tags$li
  bank_lines <- lapply(r$bank %||% list(), function(b) {
    if (isTRUE(b$ok) && is.null(b$note)) return(NULL)
    li(sprintf("Saved outcome \"%s\": %s", b$name,
               if (isTRUE(b$ok)) b$note else paste("not restored -", b$note)))
  })
  n_bank <- sum(vapply(r$bank %||% list(), function(b) isTRUE(b$ok), logical(1)))
  missing <- c(r$unresolved_step2, r$unresolved_step3)
  shiny::showModal(shiny::modalDialog(
    title = if (ma_ran) "Session loaded" else "Session partly loaded",
    htmltools::div(class = "pma-session-summary",
      htmltools::tags$ul(
        li(sprintf("Data: %d rows.", nrow(s$data))),
        li(sprintf("Saved outcomes: %d of %d restored.", n_bank,
                   length(r$bank %||% list()))),
        li(sprintf("Step 2 settings: %d of %d restored.",
                   length(s$inputs$step2) - length(r$unresolved_step2),
                   length(s$inputs$step2))),
        if (ma_ran) {
          li(sprintf("Step 3 answers: %d of %d restored.",
                     length(s$inputs$step3) - length(r$unresolved_step3),
                     length(s$inputs$step3)))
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
    easyClose = TRUE, footer = shiny::modalButton("OK")))
}
