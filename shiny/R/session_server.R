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
PMA_SESSION_RESTORE_TIMEOUT_MS <- 180000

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


# What app.R's provenance guard does with a new analysis signature: "ignore"
# it (none yet, or unchanged), "record" it (the first analysis of an outcome,
# or any analysis while a session is being restored - Step 2 can run on its
# default arm values before the saved ones land, and that intermediate
# analysis is not a change of outcome), or "void" the assessment. Pure, so
# that "a normal session behaves exactly as before" is a test.
pma_outcome_guard_action <- function(previous_sig, sig, restoring = FALSE) {
  if (length(sig) != 1L || is.na(sig) || identical(previous_sig, sig)) {
    return("ignore")
  }
  if (is.null(previous_sig) || isTRUE(restoring)) return("record")
  "void"
}

pma_session_server <- function(input, output, session, state) {
  restore <- shiny::reactiveVal(NULL)

  snapshot <- function() {
    shiny::isolate(pma_session_build(
      inputs = shiny::reactiveValuesToList(input),
      state_values = lapply(stats::setNames(nm = PMA_SESSION_STATE_FIELDS),
                            function(f) state[[f]]),
      data = state$data, rob_table = state$rob_table,
      outcomes = state$outcomes, pubias_missing = state$pubias_missing))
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
      shiny::showModal(pma_session_confirm_modal(parsed))
    }, ignoreInit = TRUE)
  })

  # The token ties the browser's acknowledgement to this restore, so a late
  # reply from an abandoned one cannot advance a newer one. `after` is applied
  # once the button has been pressed.
  send_phase <- function(phase, inputs, click = NULL, after = list()) {
    shiny::isolate({
      token <- paste0(phase, "-", format(as.numeric(Sys.time()) * 1000,
                                         digits = 15))
      r <- restore()
      r$token <- token
      restore(r)
      as_items <- function(x) lapply(names(x), function(id) {
        list(id = id, value = x[[id]])
      })
      session$sendCustomMessage("pma-session-apply", list(
        token = token, phase = phase, inputs = as_items(inputs),
        click = click, after = as_items(after)))
    })
  }

  finish <- function(ma_ran) shiny::isolate({
    r <- restore()
    state$restoring <- FALSE
    waiting_since(NULL)
    restore(NULL)
    if (is.null(r)) return(invisible(NULL))
    r$pubias_missing_ok <- identical(state$pubias_missing,
                                     r$parsed$session$pubias_missing)
    shiny::showModal(pma_session_summary_modal(r, ma_ran))
  })

  shiny::observeEvent(input$session_load_confirm, {
    shiny::removeModal()
    r <- restore()
    if (is.null(r)) return()
    s <- r$parsed$session
    rebuilt <- pma_session_rebuild_outcomes(s$outcomes)
    r$bank <- rebuilt$results
    r$started <- Sys.time()
    restore(r)
    .pma_session_apply_state(state, s, rebuilt$outcomes, session)
    # Auto-rerun off first, so Step 2 does not analyse half-restored
    # settings; the saved value goes back after Run analysis.
    step2 <- s$inputs$step2
    auto <- step2$auto_rerun
    step2$auto_rerun <- NULL
    send_phase("step2", c(list(auto_rerun = FALSE), step2), click = "run_ma",
               after = list(auto_rerun = if (is.logical(auto)) auto else TRUE))
  }, ignoreInit = TRUE)

  waiting_since <- shiny::reactiveVal(NULL)

  shiny::observeEvent(input$pma_session_phase_done, {
    done <- input$pma_session_phase_done
    r <- restore()
    if (is.null(r) || !identical(done$token, r$token)) return()
    r[[paste0("unresolved_", done$phase)]] <- as.character(unlist(
      done$unresolved))
    restore(r)
    if (identical(done$phase, "step2")) waiting_since(Sys.time())
    else finish(ma_ran = TRUE)
  }, ignoreInit = TRUE)

  # Phase 2: Step 3 needs the analysis Step 2 has just been asked to run.
  # state$restoring stays on until the summary: the guard must keep recording
  # rather than voiding until every value has landed.
  shiny::observe({
    since <- waiting_since()
    if (is.null(since)) return()
    if (!is.null(state$ma)) {
      waiting_since(NULL)
      s <- shiny::isolate(restore())$parsed$session
      # Re-asserted: the uid ties this outcome to its banked row, and the
      # missing-results table is the outcome's own.
      if (!is.null(s$state$outcome_uid)) state$outcome_uid <- s$state$outcome_uid
      state$pubias_missing <- s$pubias_missing
      state$step <- 3L
      send_phase("step3", s$inputs$step3)
      return()
    }
    if (difftime(Sys.time(), since, units = "secs") * 1000 >
        PMA_SESSION_MA_WAIT_MS) {
      finish(ma_ran = FALSE)
      return()
    }
    shiny::invalidateLater(300)
  })

  # A restore the browser never acknowledges must not leave the provenance
  # guard switched off for the rest of the session.
  shiny::observe({
    r <- restore()
    if (is.null(r$started)) return()
    if (difftime(Sys.time(), r$started, units = "secs") * 1000 >
        PMA_SESSION_RESTORE_TIMEOUT_MS) {
      finish(ma_ran = !is.null(shiny::isolate(state$ma)))
      return()
    }
    shiny::invalidateLater(2000)
  })
}

# Phase 0. Everything that is state rather than an input, in one place. It
# clears what begin_new_outcome(identity = TRUE) in app.R clears, then writes
# the saved values.
.pma_session_apply_state <- function(state, s, outcomes, session) {
  saved <- s$state
  state$restoring <- TRUE
  state$outcome_sig <- NULL
  for (f in c("ma", "ma_blocked", "regular_ma", "rare", "rare_diagnostics",
              "rare_primary_method", "grade", "domain_confirmed",
              "pubias_missing")) {
    state[[f]] <- NULL
  }
  state$rare_mode_active <- FALSE
  for (f in c("threshold_label", "baseline_risk", "follow_up", "unit")) {
    state$display[[f]] <- NULL
  }
  state$display$convert <- FALSE
  state$display$chinn_invert <- FALSE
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
  state$pubias_missing <- s$pubias_missing
  pma_clear_outcome_confirmations(session)
  state$step <- 2L
  invisible(NULL)
}
