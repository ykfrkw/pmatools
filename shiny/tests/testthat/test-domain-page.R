# test-domain-page.R - the Step 3 domain page template (R/step3_domain_page.R)
# and the inline glossary (R/glossary.R). All pure; step3_ui() is rendered
# without a session. The section 2 models and pictures are tested in
# test-domain-evidence.R.

library(testthat)

# ----- Glossary ----------------------------------------------------------------

test_that("glossary markers parse into text and terms, in order", {
  parts <- pma_glossary_parse("A {{i2}} and {{zone|zones}} end.")
  expect_identical(vapply(parts, `[[`, "", "type"),
                   c("text", "term", "text", "term", "text"))
  expect_identical(parts[[2]]$key, "i2")
  expect_null(parts[[2]]$label)
  expect_identical(parts[[4]]$label, "zones")
  expect_identical(pma_glossary_parse("plain")[[1]]$text, "plain")
  expect_identical(pma_glossary_plain("A {{zone|zones}}."), "A zones.")
})

test_that("a glossary term is a keyboard button with a hidden popover", {
  html <- as.character(pma_glossary_term("i2", "I2", scope = "t"))
  expect_match(html, '<button type="button" class="pma-gloss-btn"',
               fixed = TRUE)
  expect_match(html, 'aria-expanded="false"', fixed = TRUE)
  expect_match(html, 'aria-controls="gloss-t-i2"', fixed = TRUE)
  expect_match(html, '<dfn>I2</dfn>', fixed = TRUE)
  expect_match(html, 'id="gloss-t-i2" role="note" hidden', fixed = TRUE)
  # No native tooltip: a keyboard or touch user could not open it.
  expect_false(grepl("title=", html, fixed = TRUE))
  # An unknown key degrades to its text rather than erroring.
  expect_identical(as.character(pma_glossary_term("nope", "word")),
                   "<span>word</span>")
})

test_that("rendered copy gives every term its own popover id", {
  html <- as.character(pma_glossary_render(
    "{{zone}} then {{zone|again}}", scope = "s"))
  ids <- regmatches(html, gregexpr('id="gloss-[^"]+"', html))[[1]]
  expect_length(ids, 2L)
  expect_false(anyDuplicated(ids) > 0)
})

test_that("every marked term is defined, and the copy never says MID", {
  gloss <- EDU_COPY$glossary
  for (key in c("i2", "tau2", "ois", "threshold", "zone", "dominance",
                "surrogate", "prediction_interval")) {
    expect_true(nzchar(gloss[[key]]$term), info = key)
    expect_true(nzchar(gloss[[key]]$def), info = key)
  }
  q <- EDU_COPY$domain_page$question
  expect_setequal(names(q), names(STEP3_SUMMARY_DOMAINS))
  for (key in names(q)) {
    for (p in pma_glossary_parse(q[[key]])) {
      if (identical(p$type, "term")) expect_false(is.null(gloss[[p$key]]))
    }
    expect_lte(edu_copy_word_count(pma_glossary_plain(q[[key]])), 60L)
  }
  all_copy <- paste(unlist(list(q, gloss, EDU_COPY$domain_page$tech_notes)),
                    collapse = " ")
  expect_false(grepl("\\bMID\\b", all_copy, perl = TRUE))
})

# ----- The template on all five tabs -------------------------------------------

# Every tag under `x` that carries an id, with whether it sits inside a
# <details> and inside the Technical notes.
.ids_in <- function(x, in_details = FALSE, in_tech = FALSE) {
  if (inherits(x, "shiny.tag")) {
    cls <- x$attribs$class %||% ""
    d <- in_details || identical(x$name, "details")
    t <- in_tech || grepl("pma-dp-tech", paste(cls, collapse = " "))
    here <- if (!is.null(x$attribs$id)) {
      data.frame(id = x$attribs$id, details = d, tech = t)
    }
    return(do.call(rbind, c(list(here),
                            lapply(x$children, .ids_in, d, t))))
  }
  if (is.list(x)) return(do.call(rbind, lapply(x, .ids_in, in_details,
                                                in_tech)))
  NULL
}

STEP3_PAGE_INPUTS <- list(
  rob = c("rob_some_concerns", "rob_dominated_answer",
          "rob_substantial_answer", "rob_flowchart_rationale", "rob_override",
          "rob_override_rationale"),
  inconsistency = c("subgroup_explained", "incon_override"),
  indirectness = c(unname(STEP3_INDIR_SUBDOMAINS), "indir_outcome_rationale",
                   "indirectness", "indir_rationale"),
  imprecision = c("large_effect", "large_effect_rationale", "ois_rrr",
                  "ois_events_override", "ois_n_override", "impre_override"),
  pubias = c("pubias_wizard", "pubias_override")
)
STEP3_PAGE_CONFIRM <- c(rob = "rob_confirm_na",
                        inconsistency = "incon_confirm_na",
                        indirectness = "indir_confirm_na",
                        imprecision = "impre_confirm_na",
                        pubias = "pubias_confirm_na")

test_that("every domain tab renders sections 1-4 in order, then the notes", {
  ui <- step3_ui()
  headings <- unname(EDU_COPY$domain_page$sections)
  for (key in names(STEP3_SUMMARY_DOMAINS)) {
    page <- htmltools::tagQuery(ui)$find(paste0("#domain_page_", key))
    expect_length(page$selectedTags(), 1L)
    kids <- Filter(function(k) inherits(k, "shiny.tag"),
                   page$selectedTags()[[1]]$children)
    classes <- vapply(kids, function(k) paste(k$attribs$class %||% "",
                                              collapse = " "), "")
    sections <- kids[grepl("pma-dp-section", classes)]
    expect_identical(
      unname(vapply(sections, function(s) s$attribs[["data-pma-section"]],
                    "")),
      STEP3_PAGE_SECTION_KEYS, info = key)
    shown <- vapply(sections, function(s) {
      h <- s$children[[1]]
      as.character(h$children[[2]])
    }, "")
    expect_identical(unname(shown), headings, info = key)
    # The verdict card first, the table of contents next, the notes last
    # among the template's own blocks.
    expect_match(as.character(kids[[1]]), "pma-verdict-card", fixed = TRUE)
    tech <- which(grepl("pma-dp-tech", classes))
    expect_length(tech, 1L)
    expect_gt(tech, max(which(grepl("pma-dp-section", classes))))
    expect_true(any(grepl("pma-dp-toc", classes)))
  }
})

test_that("no input sits in the notes, and no confirmation in a <details>", {
  ui <- step3_ui()
  for (key in names(STEP3_SUMMARY_DOMAINS)) {
    page <- htmltools::tagQuery(ui)$find(paste0("#domain_page_", key))
    ids <- .ids_in(page$selectedTags()[[1]])
    for (id in STEP3_PAGE_INPUTS[[key]]) {
      row <- ids[ids$id == id, , drop = FALSE]
      expect_identical(nrow(row), 1L, info = paste(key, id))
      expect_false(row$tech, info = paste(key, id))
    }
    confirm <- ids[ids$id == STEP3_PAGE_CONFIRM[[key]], , drop = FALSE]
    expect_identical(nrow(confirm), 1L, info = key)
    expect_false(confirm$details, info = key)
    expect_false(confirm$tech, info = key)
    # The implementation caveats are in the notes, not the main flow.
    tech_id <- ids[ids$id == paste0("tech_notes_", key), , drop = FALSE]
    expect_true(tech_id$tech, info = key)
  }
})

test_that("each Indirectness question has one collapsed examples block", {
  # The four PICO radios' cards; the four read-only node cards have none.
  html <- vapply(htmltools::tagQuery(step3_ui())$find(
    "#domain_page_indirectness .pma-node-input")$selectedTags(),
    as.character, "")
  expect_length(html, 4L)
  for (q in html) {
    expect_identical(lengths(regmatches(q, gregexpr("Show Core GRADE examples",
                                                    q, fixed = TRUE))), 1L)
    expect_false(grepl("<details[^>]*open", q))
  }
})

test_that("the OIS block is marked when a setting departs from its default", {
  expect_length(step3_ois_settings_changed(), 0L)
  expect_length(step3_ois_settings_changed(
    ois_rrr = "0.20", ci_ratio_shortcut = STEP3_RULE_SET_DEFAULT_CHOICE,
    ci_ratio_scale = STEP3_RULE_SET_DEFAULT_CHOICE,
    ois_events_override = NA, ois_n_override = NA), 0L)
  expect_identical(step3_ois_settings_changed(ois_rrr = "0.25"),
                   "relative risk reduction")
  expect_identical(
    step3_ois_settings_changed(ci_ratio_shortcut = "never",
                               ci_ratio_scale = "rr"),
    c("CI-ratio rule", "CI-ratio scale"))
  expect_identical(step3_ois_settings_changed(ois_n_override = 900),
                   "target N")
  # The marker's slot sits in the block's summary, visible while closed.
  summary <- htmltools::tagQuery(step3_ui())$find("#more_impre_ois > summary")
  expect_match(as.character(summary$selectedTags()[[1]]),
               'id="impre_ois_changed"', fixed = TRUE)
})

test_that("Inconsistency says 'answered from the data' only once rated", {
  expect_match(step3_incon_answers_intro(TRUE, TRUE), "answered from the data")
  expect_false(grepl("answered from the data",
                     step3_incon_answers_intro(FALSE, FALSE), fixed = TRUE))
  expect_false(grepl("answered from the data",
                     step3_incon_answers_intro(TRUE, FALSE), fixed = TRUE))
})

test_that("the Inconsistency forest starts open; the decision blocks do not", {
  ui <- htmltools::tagQuery(step3_ui())
  is_open <- function(id) {
    tag <- ui$find(paste0("#", id))$selectedTags()
    expect_length(tag, 1L)
    !is.null(tag[[1]]$attribs$open)
  }
  # The section 3 copy says "Check the forest plot": it must be on screen.
  expect_true(is_open("more_incon_forest"))
  for (key in names(STEP3_SUMMARY_DOMAINS)) {
    if (key != "indirectness") {
      expect_false(is_open(paste0("facts_", key)), info = key)
    }
    expect_false(is_open(paste0("tech_", key)), info = key)
  }
  expect_false(is_open("more_rob_forest"))
})

STEP3_PAGE_FLOWCHART <- c(rob = "rob_flowchart",
                          inconsistency = "incon_flowchart",
                          indirectness = "indir_flowchart",
                          imprecision = "impre_flowchart",
                          pubias = "pubias_flowchart")

test_that("the flowchart is open beside the answers, in no <details>", {
  ui <- step3_ui()
  for (key in names(STEP3_SUMMARY_DOMAINS)) {
    page <- htmltools::tagQuery(ui)$find(paste0("#domain_page_", key))
    ids <- .ids_in(page$selectedTags()[[1]])
    chart <- ids[ids$id == STEP3_PAGE_FLOWCHART[[key]], , drop = FALSE]
    expect_identical(nrow(chart), 1L, info = key)
    expect_false(chart$details, info = key)
    expect_false(chart$tech, info = key)
    # In section 3's chart column, after the answers column.
    pair <- htmltools::tagQuery(ui)$find(
      paste0("#dp_", key, "_answers .pma-dp-pair"))
    expect_length(pair$selectedTags(), 1L)
    cols <- vapply(Filter(function(k) inherits(k, "shiny.tag"),
                          pair$selectedTags()[[1]]$children),
                   function(k) k$attribs$class, "")
    expect_identical(cols, c("pma-dp-col-answers", "pma-dp-col-chart"),
                     info = key)
    chart_col <- htmltools::tagQuery(ui)$find(
      paste0("#dp_", key, "_answers .pma-dp-col-chart"))
    expect_match(as.character(chart_col$selectedTags()[[1]]),
                 sprintf('id="%s"', STEP3_PAGE_FLOWCHART[[key]]),
                 fixed = TRUE, info = key)
  }
  # The old closed "Show how this was decided" disclosure is gone.
  expect_false(grepl("Show how this was decided",
                     as.character(ui), fixed = TRUE))
  expect_null(EDU_COPY$domain_page$decision_summary)
  # The chart is drawn above the answers, not hidden.
  css <- paste(readLines(file.path(PMA_APP_ROOT, "www", "domain-page.css")),
               collapse = "\n")
  expect_match(css, ".pma-dp-col-chart { order: -1; }", fixed = TRUE)
})

test_that("the chart never renders below a readable width", {
  css <- paste(readLines(file.path(PMA_APP_ROOT, "www", "domain-page.css")),
               collapse = "\n")
  # The rule: chart text at 11px or more. Every figure is drawn 960 units
  # wide; its smallest text size sets the minimum svg width.
  fig_dir <- Filter(dir.exists, c(
    file.path(PMA_APP_ROOT, "_pmatools_inst", "figures"),
    file.path(dirname(PMA_APP_ROOT), "inst", "figures")))
  skip_if(!length(fig_dir), "no figures directory in this checkout")
  for (fig in c("rob", "incon", "impre", "indirect", "pubias")) {
    svg <- paste(readLines(file.path(fig_dir[[1]], paste0(fig, ".svg")),
                           warn = FALSE), collapse = "\n")
    width <- as.numeric(sub('^.*viewBox="0 0 ([0-9.]+) .*$', "\\1",
                            regmatches(svg, regexpr('viewBox="[^"]+"', svg))))
    sizes <- as.numeric(sub("font-size:\\s*([0-9.]+).*", "\\1",
                            regmatches(svg, gregexpr("font-size:\\s*[0-9.]+",
                                                     svg))[[1]]))
    smallest <- min(sizes[sizes > 0], 14)
    expect_gte(STEP3_CHART_MIN_WIDTH_PX * smallest / width, 11 - 1e-9)
  }
  # The stylesheet applies that minimum to the chart svg, and the svg sits
  # in its own sideways-scrolling box, so the page never scrolls.
  min_css <- regmatches(css, regexpr(
    "\\.pma-fc-scroll \\.pma-flowchart svg[^{]*\\{[^}]*\\}", css))
  expect_length(min_css, 1L)
  expect_match(min_css, sprintf("min-width: %dpx", STEP3_CHART_MIN_WIDTH_PX),
               fixed = TRUE)
  expect_match(css, "overflow-x: auto", fixed = TRUE)
  # Side by side only when both columns fit at their minimums.
  expect_match(css, "@container (min-width: 1320px)", fixed = TRUE)
  expect_match(css, sprintf("minmax(420px, 1fr) minmax(%dpx, 960px)",
                            STEP3_CHART_MIN_WIDTH_PX), fixed = TRUE)
  # The narrow-screen aids are in the chart column.
  col <- as.character(step3_answers_pair("answers", "chart"))
  expect_match(col, "Scroll the chart sideways", fixed = TRUE)
  expect_match(col, 'data-pma-fc-open="true"', fixed = TRUE)
  expect_match(col, "Open full size", fixed = TRUE)
  expect_match(col, 'class="pma-fc-scroll"', fixed = TRUE)
})
