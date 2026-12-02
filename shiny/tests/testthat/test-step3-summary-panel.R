# test-step3-summary-panel.R - the live certainty summary beside Step 3
# (R/step3_summary_panel.R). step3_summary_model() is the panel's whole
# state, so it is tested as a pure function of a rating, the confirmation
# vector and the per-domain modes; the renderers are checked for the
# accessibility contract the panel promises (a list of buttons, the
# certainty in a live region, the current tab marked).

library(testthat)

.all_confirmed <- function(value = TRUE) {
  stats::setNames(rep(value, length(PMA_DOMAIN_LABELS)),
                  names(PMA_DOMAIN_LABELS))
}

.rated <- function() {
  pkg <- pma_vendored_pkg()
  if (is.null(pkg)) skip("No staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if_not_installed("meta")
  m <- meta::metagen(TE = log(c(0.6, 0.8, 0.7, 1.1, 0.5)),
                     seTE = c(0.2, 0.25, 0.3, 0.2, 0.35),
                     studlab = paste0("S", 1:5), sm = "RR")
  suppressMessages(suppressWarnings(pkg$grade_meta(
    m, rob = c("no", "no", "very_serious", "no", "no"),
    small_values = "undesirable", threshold = 1.1,
    threshold_scale = "ratio", outcome_name = "X")))
}

test_that("before a rating the panel is unrated and provisional", {
  model <- step3_summary_model(NULL, confirmed = NULL)
  expect_false(model$rated)
  expect_identical(model$n_reviewed, 0L)
  expect_identical(model$n_total, length(PMA_DOMAIN_LABELS))
  expect_true(model$provisional)
  expect_identical(model$rows$key, names(STEP3_SUMMARY_DOMAINS))
  expect_true(all(is.na(model$rows$judgment)))
  expect_true(all(model$rows$mode == "auto"))
  expect_match(as.character(step3_summary_value_ui(model)), "Not rated yet")
})

test_that("a rating fills one row per domain from $domain_assessments", {
  g <- .rated()
  modes <- list(imprecision = step3_domain_mode("OIS target overridden"))
  conf <- .all_confirmed(FALSE)
  conf[["rob"]] <- TRUE
  model <- step3_summary_model(g, conf, modes)

  expect_true(model$rated)
  expect_identical(model$certainty, g$certainty)
  expect_identical(model$score, as.integer(g$certainty_score))
  expect_identical(model$start, g$starting_quality)
  da <- g$domain_assessments
  for (key in names(STEP3_SUMMARY_DOMAINS)) {
    r <- model$rows[model$rows$key == key, ]
    hit <- da[da$domain == STEP3_SUMMARY_DOMAINS[[key]], ]
    expect_identical(r$judgment, hit$judgment, info = key)
    expect_identical(r$downgrade, as.integer(hit$downgrade), info = key)
  }
  expect_identical(model$rows$mode[model$rows$key == "imprecision"], "manual")
  expect_identical(model$rows$mode[model$rows$key == "rob"], "auto")
  expect_identical(model$rows$reviewed,
                   names(STEP3_SUMMARY_DOMAINS) == "rob")
  expect_identical(model$n_reviewed, 1L)
  expect_true(model$provisional)
  expect_match(model$analysis_set, "^All studies \\(k = 5\\)$")
})

test_that("six ticks make the certainty final rather than provisional", {
  model <- step3_summary_model(.rated(), .all_confirmed(TRUE))
  expect_identical(model$n_reviewed, 6L)
  expect_false(model$provisional)
  meta <- as.character(step3_summary_meta_ui(model))
  expect_match(meta, "6/6 reviewed<", fixed = TRUE)
  expect_false(grepl("provisional", as.character(
    step3_summary_value_ui(model))))
})

test_that("a low risk of bias refit is named with k of K", {
  g <- list(certainty = "Low", certainty_score = 2L,
            starting_quality = "High",
            domain_assessments = data.frame(
              domain = "Risk of bias", judgment = "serious", downgrade = -1L,
              stringsAsFactors = FALSE),
            rob_analysis_set = "low_only", rob_refit = TRUE,
            meta = list(k = 3L, studlab = c("A", "B", "C")),
            meta_full = list(k = 5L, studlab = c("A", "B", "C", "D", "E")))
  model <- step3_summary_model(g)
  expect_identical(model$analysis_set,
                   "Low risk of bias only (3 of 5 studies)")
  # A domain absent from the rating is unrated, not "not serious".
  expect_true(is.na(model$rows$judgment[model$rows$key == "pubias"]))
})

test_that("the certainty is drawn with filled and open circles", {
  html <- as.character(step3_certainty_symbols(3L))
  expect_match(html, "&#8853;&#8853;&#8853;&#9675;", fixed = TRUE)
  expect_match(html, "aria-hidden=\"true\"", fixed = TRUE)
  expect_null(step3_certainty_symbols(NA_integer_))
})

test_that("rows are a list of buttons, the open tab marked current", {
  model <- step3_summary_model(.rated(), .all_confirmed(FALSE))
  ui <- step3_summary_rows_ui(model, current_tab = "Imprecision")
  expect_identical(ui$name, "ul")
  buttons <- htmltools::tagQuery(ui)$find("button.pma-sum-row")$selectedTags()
  keys <- unname(vapply(buttons, function(b) b$attribs[["data-key"]],
                        character(1)))
  expect_identical(keys, names(PMA_DOMAIN_LABELS))
  for (b in buttons) {
    expect_identical(b$attribs$type, "button")
    expect_match(b$attribs[["aria-label"]], "Open tab\\.$")
  }
  current <- vapply(buttons, function(b) {
    identical(b$attribs[["aria-current"]], "page")
  }, logical(1))
  expect_identical(keys[current], "imprecision")
})

test_that("the panel shell puts the certainty in a polite live region", {
  html <- as.character(step3_summary_panel())
  expect_match(html, "<aside class=\"pma-cert-summary\"", fixed = TRUE)
  expect_match(html, "aria-live=\"polite\"", fixed = TRUE)
  expect_match(html, "id=\"cert_summary_value\"", fixed = TRUE)
  expect_match(html, "id=\"cert_summary_rows\"", fixed = TRUE)
  # And step3_ui() places it once, inside the two-column layout.
  ui <- as.character(step3_ui())
  expect_identical(lengths(regmatches(ui, gregexpr("pma-cert-summary", ui))),
                   1L)
  expect_match(ui, "class=\"pma-step3-layout\"", fixed = TRUE)
  # The phone form: a reviewed count and a toggle bound to the body.
  expect_match(html, "id=\"cert_summary_count\"", fixed = TRUE)
  expect_match(html, "aria-controls=\"cert_summary_body\"", fixed = TRUE)
  expect_match(html, "id=\"cert_summary_body\"", fixed = TRUE)
})

test_that("a pending domain is shown unanswered, not at the assumed level", {
  model <- step3_summary_model(.rated(), .all_confirmed(FALSE),
                               pending = "pubias")
  row <- model$rows[model$rows$key == "pubias", ]
  expect_true(is.na(row$judgment))
  expect_identical(row$judgment_label, "Not answered yet")
  html <- as.character(step3_summary_rows_ui(model))
  expect_match(html, "Publication bias: Not answered yet, Auto", fixed = TRUE)
  # The other domains still carry their rating.
  expect_false(anyNA(model$rows$judgment[model$rows$key != "pubias"]))
  expect_match(as.character(step3_summary_count_ui(model)), "0/6 reviewed",
               fixed = TRUE)
})
