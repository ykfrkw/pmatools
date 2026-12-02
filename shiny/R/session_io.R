# session_io.R - what a saved session IS: the schema, the inputs and state it
# carries, how it is built, read back and checked, and how a banked outcome is
# rebuilt from it
#
# A session file is JSON with a schema name and an integer schema version. It
# carries the loaded data, the per-study risk-of-bias / indirectness table, the
# Step 2 and Step 3 inputs, the few state fields Step 2 mirrors, and every
# banked outcome - each as the material needed to RE-RATE it (its data, its
# run_ma() settings and its grade_meta() arguments) plus the judgments it was
# banked with. No rated object is stored: a pmatools object embeds whole
# {meta} fits and calls, and the codec (R/session_codec.R) refuses anything
# that is not plain data. R/session_rebuild.R re-runs the package's own
# reproducibility path - the same one the exported analysis.R takes - and lays
# the banked judgments back on top, reporting any domain where the re-run
# disagrees.
#
# Reads: input values, `state` fields, the outcome bank (R/outcome_bank.R:
# pma_outcomes_list(), pma_outcome_grade_args(), the attribute names) and the
# Step 3 input registry (R/outcome_provenance.R: pma_restorable_input_ids()).
# Produces: the session list, its JSON, and a validated parse. Nothing here is
# reactive; R/session_server.R does the wiring.
#
# THE ADMISSION RULE: a helper belongs here when it needs to know what a
# session contains. Converting values belongs in R/session_codec.R; anything
# that touches `session`, `output` or the browser belongs in
# R/session_server.R. ADDING A STEP 2 / STEP 3 INPUT? Step 3 ids come from
# PMA_OUTCOME_INPUT_IDS automatically; a new Step 2 id must be added to
# PMA_SESSION_STEP2_INPUT_IDS below (test-session-io.R checks the list against
# step2_ma.R).

PMA_SESSION_SCHEMA         <- "pmatools-session"
PMA_SESSION_SCHEMA_VERSION <- 1L
PMA_SESSION_MAX_ROWS       <- 100000L

# In the order they are applied: identity, then the columns (the treatment
# column before the arm values chosen from it), then the model. auto_rerun is
# deliberately absent - the restore presses Run analysis itself.
PMA_SESSION_STEP2_INPUT_IDS <- c(
  "outcome_name", "small_values", "outcome_type", "outcome_follow_up",
  "outcome_unit", "col_studlab", "col_treat", "experimental_label",
  "control_label", "col_n", "col_event", "col_mean", "col_sd",
  "col_score_type", "use_rare_workflow", "rare_primary_method", "sm_bin",
  "sm_cont", "model", "method", "method_tau", "random_ci", "incr",
  "subgroup_col", "subgroup_order")

# Review-wide Step 3 settings that are not in the per-outcome registry.
PMA_SESSION_STEP3_REVIEW_IDS <- c("rule_set", "rob_some_concerns", "per",
                                  "prediction")

# The publication-bias wizard shows one question at a time, so its answers go
# last and in the order the wizard asks them; the restore loop retries until
# each question appears.
PMA_SESSION_PUBIAS_WIZARD_ORDER <- c(
  "pubias_small_industry", "pubias_registry_complete",
  "pubias_funnel_asymmetry", "pubias_fa_rationale", "pubias_unpublished")

pma_session_step3_input_ids <- function() {
  ids <- pma_restorable_input_ids()
  c(PMA_SESSION_STEP3_REVIEW_IDS,
    setdiff(ids, c(PMA_SESSION_STEP3_REVIEW_IDS,
                   PMA_SESSION_PUBIAS_WIZARD_ORDER)),
    intersect(PMA_SESSION_PUBIAS_WIZARD_ORDER, ids))
}

# Mirrored into `state` by Step 2 / Step 3 because their widgets are torn down
# with the step; restored straight into state.
PMA_SESSION_STATE_FIELDS <- c(
  "outcome_name", "small_values", "outcome_type", "outcome_follow_up",
  "outcome_unit", "arm_e", "arm_c", "rob_some_concerns", "rule_set",
  "sof_primary", "outcome_uid", "outcome_gen", "step")

# The fields of a rated object that carry the JUDGMENT rather than the
# computation, laid back over a re-run rating. Plain data by construction.
PMA_SESSION_OVERLAY_FIELDS <- c("domain_assessments", "certainty",
                                "certainty_score", "other_text",
                                "other_downgrade")

pma_session_versions <- function() {
  pkg <- tryCatch(.pmatools_version(), error = function(e) NULL) %||%
    pma_pmatools_version()
  list(pmatools = as.character(pkg)[1L])
}

# ----- Building ------------------------------------------------------------
# `inputs` is a plain named list (reactiveValuesToList(input) under isolate);
# only the registered ids are kept, and empty values are dropped.
pma_session_pick_inputs <- function(inputs, ids) {
  out <- list()
  for (id in ids) {
    v <- inputs[[id]]
    if (is.null(v) || !is.atomic(v) || length(v) == 0L) next
    if (length(v) == 1L && is.na(v)) next
    out[[id]] <- v
  }
  out
}

pma_session_encode_outcome <- function(name, g) {
  uid <- pma_outcome_uid(g)
  if (.is_not_reported(g)) {
    return(list(kind = "not_reported", name = name, uid = uid,
                fields = pma_session_pack(unclass(g))))
  }
  src <- attr(g, PMA_OUTCOME_SOURCE_ATTR, exact = TRUE) %||% list()
  display <- attr(g, PMATOOLS_DISPLAY_ATTR, exact = TRUE) %||% list()
  # The rare-event suite object is a fitted model, not data; it is rebuilt by
  # Step 2 when the outcome is re-run, not carried.
  display$rare <- NULL
  display_packed <- pma_session_pack_safely(display)
  meta <- g$meta
  hakn <- identical(meta$method.random.ci %||% "classic", "HK")
  list(
    kind = "rated", name = name, uid = uid,
    saved_at = format(attr(g, PMA_SAVED_AT_ATTR, exact = TRUE) %||% Sys.time(),
                      "%Y-%m-%dT%H:%M:%S%z"),
    rare = is.list(g$rare) && isTRUE(g$rare$flow),
    ma = pma_session_pack(list(
      outcome_type = if (!is.null(meta$event.e)) "binary" else "continuous",
      sm = meta$sm, method = meta$method, method.tau = meta$method.tau,
      random = isTRUE(meta$random), common = isTRUE(meta$common),
      hakn = hakn, incr = if (is.numeric(meta$incr)) meta$incr[1L])),
    source = pma_session_pack(src),
    grade_args = pma_session_pack(pma_outcome_grade_args(g)),
    grade_specs = pma_session_pack(attr(g, PMA_GRADE_ARGS_ATTR, exact = TRUE)),
    display = display_packed$value,
    overlay = pma_session_pack(g[intersect(PMA_SESSION_OVERLAY_FIELDS,
                                           names(g))]))
}

pma_session_build <- function(inputs, state_values, data, rob_table = NULL,
                              outcomes = NULL, saved_at = Sys.time()) {
  state_values <- state_values[intersect(names(state_values),
                                         PMA_SESSION_STATE_FIELDS)]
  outs <- pma_outcomes_list(outcomes)
  list(
    schema = PMA_SESSION_SCHEMA,
    schema_version = PMA_SESSION_SCHEMA_VERSION,
    versions = pma_session_versions(),
    saved_at = format(saved_at, "%Y-%m-%dT%H:%M:%S%z"),
    data = pma_session_pack(data),
    rob_table = pma_session_pack(rob_table),
    state = pma_session_pack(state_values),
    inputs = list(
      step2 = pma_session_pack(pma_session_pick_inputs(
        inputs, PMA_SESSION_STEP2_INPUT_IDS)),
      step3 = pma_session_pack(pma_session_pick_inputs(
        inputs, pma_session_step3_input_ids()))),
    outcomes = unname(Map(pma_session_encode_outcome, names(outs), outs))
  )
}

pma_session_to_json <- function(session_list) {
  as.character(jsonlite::toJSON(session_list, auto_unbox = TRUE,
                                null = "null", digits = NA, pretty = FALSE))
}

# ----- Reading and checking ------------------------------------------------
# Returns list(ok, session, errors, warnings). `session` holds UNPACKED values:
# data (a data frame), rob_table, state (list), inputs$step2 / $step3 (named
# lists, unknown ids removed), outcomes (the encoded rows, rebuilt later).
pma_session_parse <- function(text, current_version = NULL) {
  fail <- function(msg) list(ok = FALSE, session = NULL, errors = msg,
                             warnings = character(0))
  raw <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE),
                  error = function(e) NULL)
  if (!is.list(raw)) return(fail("The file is not valid JSON."))
  if (!identical(raw$schema, PMA_SESSION_SCHEMA)) {
    return(fail("The file is not a pmatools session (wrong schema)."))
  }
  ver <- suppressWarnings(as.integer(raw$schema_version))
  if (length(ver) != 1L || is.na(ver)) {
    return(fail("The session file has no schema version."))
  }
  if (ver > PMA_SESSION_SCHEMA_VERSION) {
    return(fail(sprintf(paste0("The session was saved by a newer version of ",
      "the app (schema %d; this app reads up to %d)."),
      ver, PMA_SESSION_SCHEMA_VERSION)))
  }
  warnings <- character(0)
  saved_pkg <- raw$versions$pmatools %||% "unknown"
  current_version <- current_version %||% pma_session_versions()$pmatools
  if (!identical(saved_pkg, current_version)) {
    warnings <- c(warnings, sprintf(paste0("Saved with pmatools %s; this app ",
      "runs %s. Ratings are re-computed with the current version."),
      saved_pkg, current_version))
  }
  out <- tryCatch({
    data <- pma_session_unpack(raw$data)
    if (!is.data.frame(data) || nrow(data) == 0L) {
      stop("the session file has no data", call. = FALSE)
    }
    if (nrow(data) > PMA_SESSION_MAX_ROWS) {
      stop("the session data has more rows than the app accepts", call. = FALSE)
    }
    rob_table <- pma_session_unpack(raw$rob_table %||% list(t = "null"))
    if (!is.null(rob_table) && !is.data.frame(rob_table)) {
      stop("the per-study ratings are not a table", call. = FALSE)
    }
    state <- pma_session_unpack(raw$state %||% list(t = "null")) %||% list()
    state <- state[intersect(names(state), PMA_SESSION_STATE_FIELDS)]
    inputs <- list(
      step2 = .pma_session_keep_inputs(
        pma_session_unpack(raw$inputs$step2 %||% list(t = "null")),
        PMA_SESSION_STEP2_INPUT_IDS),
      step3 = .pma_session_keep_inputs(
        pma_session_unpack(raw$inputs$step3 %||% list(t = "null")),
        pma_session_step3_input_ids()))
    list(data = data, rob_table = rob_table, state = state, inputs = inputs,
         outcomes = if (is.list(raw$outcomes)) raw$outcomes else list(),
         versions = raw$versions, saved_at = raw$saved_at)
  }, error = function(e) conditionMessage(e))
  if (is.character(out)) return(fail(paste0("The session file could not be ",
                                            "read: ", out, ".")))
  ignored <- c(attr(out$inputs$step2, "ignored"),
               attr(out$inputs$step3, "ignored"))
  if (length(ignored)) {
    warnings <- c(warnings, paste0("Ignored fields this app does not have: ",
                                   paste(ignored, collapse = ", "), "."))
  }
  list(ok = TRUE, session = out, errors = character(0), warnings = warnings)
}

# Known ids only, and only short atomic values: anything else in an uploaded
# file is not something the app wrote.
.pma_session_keep_inputs <- function(x, ids) {
  if (is.null(x)) x <- list()
  if (!is.list(x)) stop("the saved inputs are not a list", call. = FALSE)
  ok <- vapply(names(x), function(id) {
    v <- x[[id]]
    id %in% ids && is.atomic(v) && length(v) <= 500L &&
      (!is.character(v) || all(nchar(v[!is.na(v)]) <= 20000L))
  }, logical(1))
  out <- x[ok]
  attr(out, "ignored") <- names(x)[!ok]
  out
}

