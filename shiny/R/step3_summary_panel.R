# step3_summary_panel.R - the live certainty summary beside Step 3
#
# A sticky aside visible on every Step 3 tab: the running certainty with its
# circles, the starting level, the analysis set, how many of the six gated
# tabs are reviewed (and so whether the certainty is still provisional), and
# one row per domain with its downgrade chip, Auto / Manual badge and reviewed
# tick. Each row is a button that opens that domain's tab. On a viewport of
# 1200px or more it is a right-hand column; narrower, a compact bar stuck to
# the top (www/shadcn.css, "Certainty summary panel").
#
# What it reads: the rated object from grade_obj() (R/step3_grade.R), the
# confirmation vector pma_domain_confirmations() returns (R/ui_helpers.R),
# and one step3_domain_mode() result per domain (R/step3_verdict.R). What it
# produces: step3_summary_model(), a plain list that is the panel's whole
# state, and the HTML that paints it - a static shell for step3_ui() plus
# three fillers for the outputs cert_summary_value, cert_summary_meta and
# cert_summary_rows. A row click reaches the server as
# input$grade_summary_jump through www/step3-ui.js; the observer that switches
# the tab is in step3_server().
#
# Depends on R/step3_verdict.R (STEP3_SUMMARY_DOMAINS, step3_domain_mode(),
# step3_mode_badge()), R/judgment_display.R (pma_judgment_label(),
# pma_downgrade_chip()) and R/column_roles.R (pma_analysis_set_info()).
#
# THE RULE FOR A NEW HELPER: it belongs here when it summarises the whole
# assessment for the panel. The certainty itself is never computed here - it
# is read off the rating, which already includes the "other considerations"
# downgrade - so the panel and the Final certainty tab cannot disagree. A
# helper about a single domain's card belongs in R/step3_verdict.R.
# step3_summary_model() is pure, so tests/testthat/test-step3-summary-panel.R
# calls it without Shiny.

# The label each row shows below 1200px, where the panel is a one-line bar.
STEP3_SUMMARY_SHORT_LABELS <- c(
  threshold     = "Config",
  rob           = "RoB",
  inconsistency = "Incons.",
  indirectness  = "Indir.",
  imprecision   = "Imprec.",
  pubias        = "Pub. bias"
)

# The summary panel's whole state, from a rating and the confirmation vector.
# `modes` is a named list (by domain key) of step3_domain_mode() results;
# `pending` names domains whose questions are not answered yet (Publication
# bias before its wizard reaches the result), which are shown unrated rather
# than as the default the package assumed.
step3_summary_model <- function(g, confirmed = NULL, modes = NULL,
                                pending = character(0)) {
  keys <- names(STEP3_SUMMARY_DOMAINS)
  da <- if (!is.null(g)) g$domain_assessments
  row_of <- function(domain) {
    if (is.null(da) || !"domain" %in% names(da)) return(NULL)
    hit <- which(da$domain == domain)
    if (length(hit)) da[hit[1L], , drop = FALSE]
  }
  reviewed <- function(key) {
    !is.null(confirmed) && key %in% names(confirmed) &&
      isTRUE(unname(confirmed[[key]]))
  }
  rows <- do.call(rbind, lapply(keys, function(key) {
    r <- if (!key %in% pending) row_of(STEP3_SUMMARY_DOMAINS[[key]])
    judgment <- if (is.null(r)) NA_character_ else as.character(r$judgment)
    dg <- if (is.null(r)) NA_integer_ else as.integer(r$downgrade)
    if (!is.null(r) && is.na(dg)) {
      dg <- as.integer(.grade_level_downgrade(judgment))
    }
    mode <- modes[[key]] %||% step3_domain_mode(character(0))
    data.frame(key = key, label = PMA_DOMAIN_LABELS[[key]],
               short = STEP3_SUMMARY_SHORT_LABELS[[key]],
               judgment = judgment,
               judgment_label = if (key %in% pending) "Not answered yet"
                                else if (is.na(judgment)) "Not rated"
                                else pma_judgment_label(judgment),
               downgrade = dg, mode = mode$mode, mode_label = mode$label,
               mode_detail = mode$detail, reviewed = reviewed(key),
               stringsAsFactors = FALSE)
  }))
  n_reviewed <- sum(vapply(names(PMA_DOMAIN_LABELS), reviewed, logical(1)))
  n_total <- length(PMA_DOMAIN_LABELS)
  score <- suppressWarnings(as.integer(g$certainty_score %||% NA_integer_))
  info <- if (!is.null(g)) {
    tryCatch(pma_analysis_set_info(g), error = function(e) NULL)
  }
  k_all <- suppressWarnings(as.integer((g$meta_full %||% g$meta)$k %||% NA))
  analysis_set <- if (is.null(g)) {
    ""
  } else if (is.null(info)) {
    if (is.na(k_all)) "All studies" else sprintf("All studies (k = %d)", k_all)
  } else if (isTRUE(info$refit)) {
    sprintf("Low risk of bias only (%d of %d studies)", info$k_used,
            info$k_full)
  } else {
    sprintf("All %d studies (low risk of bias restriction not applied)",
            info$k_full)
  }
  list(
    rated = !is.null(g) && !is.null(g$certainty),
    certainty = if (is.null(g)) NA_character_ else g$certainty %||% NA_character_,
    score = if (length(score) == 1L) score else NA_integer_,
    start = if (is.null(g)) "High" else g$starting_quality %||% "High",
    other_downgrade = as.integer(g$other_downgrade %||% 0L),
    config_reviewed = reviewed("threshold"),
    rows = rows, n_reviewed = n_reviewed, n_total = n_total,
    provisional = n_reviewed < n_total,
    analysis_set = analysis_set
  )
}

# ----- UI shells and fillers ----------------------------------------------

# The certainty as GRADE writes it: filled circles for the levels kept.
step3_certainty_symbols <- function(score) {
  if (is.null(score) || length(score) != 1L || is.na(score)) return(NULL)
  score <- max(1L, min(4L, as.integer(score)))
  htmltools::span(class = "pma-sum-symbols", `aria-hidden` = "true",
    htmltools::HTML(paste0(strrep("&#8853;", score),
                           strrep("&#9675;", 4L - score))))
}

# The summary panel's static shell. The certainty sits in a static
# aria-live region so a re-rating is announced; the rows are refilled. Below
# 768px only the head line shows (certainty and reviewed count) and the toggle
# opens the body; www/step3-ui.js flips it, and as the shell is static the
# choice survives every re-render inside it.
step3_summary_panel <- function() {
  htmltools::tags$aside(
    class = "pma-cert-summary", `aria-label` = "Certainty summary",
    htmltools::div(class = "pma-sum-head",
      htmltools::span(class = "pma-sum-title", "Certainty"),
      htmltools::div(class = "pma-sum-value", `aria-live` = "polite",
                     `aria-atomic` = "true",
                     shiny::uiOutput("cert_summary_value", inline = TRUE)),
      shiny::uiOutput("cert_summary_count", inline = TRUE),
      htmltools::tags$button(type = "button", class = "pma-sum-toggle",
                             `aria-expanded` = "false",
                             `aria-controls` = "cert_summary_body",
                             "Details")),
    htmltools::div(id = "cert_summary_body", class = "pma-sum-body",
      shiny::uiOutput("cert_summary_meta"),
      shiny::uiOutput("cert_summary_rows")))
}

# The reviewed count for the one-line bar below 768px.
step3_summary_count_ui <- function(model) {
  htmltools::span(class = "pma-sum-count",
                  sprintf("%d/%d reviewed", model$n_reviewed, model$n_total))
}

step3_summary_value_ui <- function(model) {
  if (!isTRUE(model$rated)) {
    return(htmltools::span(class = "pma-sum-level pma-sum-unrated",
                           "Not rated yet"))
  }
  htmltools::tagList(
    step3_certainty_symbols(model$score),
    htmltools::span(class = "pma-sum-level", model$certainty),
    if (isTRUE(model$provisional)) {
      htmltools::span(class = "pma-sum-provisional", "(provisional)")
    })
}

step3_summary_meta_ui <- function(model) {
  htmltools::div(class = "pma-sum-meta",
    htmltools::span(sprintf("Starts at %s", model$start)),
    htmltools::span(
      class = if (isTRUE(model$provisional)) "pma-sum-progress-todo"
              else "pma-sum-progress-done",
      sprintf("%d/%d reviewed%s", model$n_reviewed, model$n_total,
              if (isTRUE(model$provisional)) " - provisional" else "")),
    if (nzchar(model$analysis_set)) {
      htmltools::span(class = "pma-sum-set",
                      paste0("Analysis set: ", model$analysis_set))
    },
    if (!identical(model$other_downgrade, 0L)) {
      htmltools::span(sprintf("Other considerations: %d",
                              model$other_downgrade))
    })
}

.step3_summary_row <- function(key, label, short, chip, mode, reviewed,
                               spoken, current) {
  htmltools::tags$li(class = "pma-sum-item",
    htmltools::tags$button(
      type = "button", class = "pma-sum-row", `data-key` = key,
      `data-tab` = label,
      `aria-label` = spoken,
      `aria-current` = if (isTRUE(current)) "page" else NULL,
      htmltools::span(class = "pma-sum-label",
        htmltools::span(class = "pma-sum-label-long", label),
        htmltools::span(class = "pma-sum-label-short", short)),
      chip, mode,
      htmltools::span(class = paste("pma-sum-tick",
                                    if (reviewed) "is-done" else "is-todo"),
                      `aria-hidden` = "true",
                      htmltools::HTML(if (reviewed) "&#10003;" else "&#9675;"))))
}

# The rows: Configuration first (no rating of its own), then the five
# domains. `current_tab` is the selected tab's value, marked aria-current;
# step3_server() passes none and www/step3-ui.js moves the mark on a tab
# switch, so a click does not re-render the list and lose keyboard focus.
step3_summary_rows_ui <- function(model, current_tab = NULL) {
  tick_word <- function(r) if (r) "reviewed" else "not yet reviewed"
  config <- .step3_summary_row(
    "threshold", PMA_DOMAIN_LABELS[["threshold"]],
    STEP3_SUMMARY_SHORT_LABELS[["threshold"]],
    htmltools::span(), htmltools::span(),
    model$config_reviewed,
    sprintf("Configuration: %s. Open tab.", tick_word(model$config_reviewed)),
    identical(current_tab, PMA_DOMAIN_LABELS[["threshold"]]))
  rows <- lapply(seq_len(nrow(model$rows)), function(i) {
    r <- model$rows[i, ]
    rated <- !is.na(r$judgment)
    chip <- if (rated) pma_downgrade_chip(r$judgment) else
      htmltools::span(class = "pma-badge pma-chip grade-unrated", "-")
    spoken <- sprintf("%s: %s%s, %s, %s. Open tab.", r$label,
                      r$judgment_label,
                      if (rated) sprintf(" (%+d)", r$downgrade) else "",
                      r$mode_label, tick_word(r$reviewed))
    .step3_summary_row(r$key, r$label, r$short, chip,
                       step3_mode_badge(list(mode = r$mode,
                                             label = r$mode_label,
                                             detail = r$mode_detail)),
                       r$reviewed, spoken,
                       identical(current_tab, r$label))
  })
  htmltools::tags$ul(class = "pma-sum-list", config, rows)
}
