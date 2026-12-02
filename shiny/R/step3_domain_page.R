# step3_domain_page.R - the one page template every Step 3 domain tab uses
#
# Each of the five domain tabs (Risk of bias, Inconsistency, Indirectness,
# Imprecision, Publication bias) is the same page: the verdict card, a mini
# table of contents, then four numbered sections - 1 The question, 2 The
# evidence at a glance, 3 Your answers, 4 Decision - and a collapsed
# Technical notes block last. The reviewer's task (section 3) is never below
# the reasoning, the numbers that drive a verdict are drawn rather than
# buried in a table (section 2), and implementation caveats are out of the
# main flow (Technical notes).
#
# What it reads: the section headings and per-domain question copy in
# EDU_COPY$domain_page (R/educational_copy.R), and whatever tags step3_ui()
# hands it for each section. What it produces: static shells. Nothing here
# renders an output; step3_server() fills the uiOutputs placed inside, and
# R/step3_evidence_ui.R paints section 2.
#
# Depends on R/glossary.R (pma_glossary_render()) and R/step3_verdict.R (the
# verdict card the page opens on). www/domain-page.css styles it;
# www/glossary.js opens the inline definitions and moves focus for the
# contents links; www/step3-ui.js remembers which blocks were open and tells
# Shiny when a collapsed block is opened, so the outputs inside are measured.
#
# THE RULE FOR A NEW HELPER: it belongs here when it is page structure shared
# by all five tabs. A domain's own widgets stay in step3_ui(); copy goes in
# EDU_COPY. Every function is pure, and tests/testthat/test-domain-page.R
# renders step3_ui() to check that all five tabs keep the template.

STEP3_PAGE_SECTION_KEYS <- c("question", "evidence", "answers", "decision")

step3_section_id <- function(key, section) paste0("dp_", key, "_", section)

# The stylesheet and the glossary / disclosure script, linked once in <head>.
# `href = "."` keeps the URLs relative under shinyapps.io's /pmatools/ prefix.
pma_domain_page_dependency <- function() {
  htmltools::htmlDependency(
    name = "pma-domain-page", version = "1.0.0", src = c(href = "."),
    stylesheet = "domain-page.css", script = "glossary.js")
}

# "1 Question - 2 Evidence - 3 Your answers - 4 Decision", as in-page links.
step3_domain_toc <- function(key, copy = EDU_COPY$domain_page) {
  htmltools::tags$nav(
    class = "pma-dp-toc",
    `aria-label` = paste(PMA_DOMAIN_LABELS[[key]], "page sections"),
    htmltools::tags$ol(lapply(seq_along(STEP3_PAGE_SECTION_KEYS), function(i) {
      s <- STEP3_PAGE_SECTION_KEYS[i]
      htmltools::tags$li(htmltools::tags$a(
        href = paste0("#", step3_section_id(key, s)),
        htmltools::span(class = "pma-dp-num", `aria-hidden` = "true", i),
        copy$toc_short[[s]]))
    })))
}

# One numbered section card. The heading is the section's name from EDU_COPY,
# identical on every tab, so a reviewer finds section 3 by its name anywhere.
step3_domain_section <- function(key, section, ...,
                                 copy = EDU_COPY$domain_page) {
  n <- match(section, STEP3_PAGE_SECTION_KEYS)
  id <- step3_section_id(key, section)
  htmltools::tags$section(
    class = paste0("pma-dp-section pma-dp-", section), id = id,
    `data-pma-section` = section, `aria-labelledby` = paste0(id, "_h"),
    # tabindex -1: the contents links move focus here (www/glossary.js).
    htmltools::h5(class = "pma-dp-heading", id = paste0(id, "_h"),
                  tabindex = "-1",
                  htmltools::span(class = "pma-dp-num", n),
                  copy$sections[[section]]),
    ...)
}

# A question the reviewer answers, as a numbered card. `examples` is the
# per-question "Show Core GRADE examples" disclosure, when there is one.
step3_question_card <- function(n, title, ..., examples = NULL) {
  htmltools::div(
    class = "pma-dp-qcard",
    htmltools::div(class = "pma-dp-qhead",
                   htmltools::span(class = "pma-dp-qnum", n),
                   htmltools::span(class = "pma-dp-qtitle", title)),
    ...,
    examples)
}

# A block the reviewer can open, whose open state www/step3-ui.js keeps
# across a rebuild of the Step 3 body. Static, so a re-rating that refills
# the outputs inside never closes it.
step3_collapsible <- function(id, summary, ..., open = FALSE,
                              class = "pma-dp-more") {
  htmltools::tags$details(
    class = class, id = id, `data-pma-persist` = id,
    open = if (isTRUE(open)) NA else NULL,
    htmltools::tags$summary(summary),
    htmltools::div(class = paste0(class, "-body"), ...))
}

# The Technical notes block - unnumbered, closed, always last:
# implementation caveats, function and file names, references.
step3_tech_notes <- function(key, ..., copy = EDU_COPY$domain_page) {
  step3_collapsible(paste0("tech_", key), copy$tech_title, ...,
                    class = "pma-dp-tech")
}

# Section 1's copy for one domain, with its glossary terms live.
step3_question_text <- function(key, copy = EDU_COPY$domain_page) {
  htmltools::p(class = "pma-dp-question",
               pma_glossary_render(copy$question[[key]],
                                   scope = paste0(key, "-q")))
}

# The whole page. `evidence`, `answers` and `decision` are tag lists for
# sections 2-4, `tech` the body of the Technical notes, `nav` the Back / Next
# pair, which stays outside the template as the last thing on the tab.
step3_domain_page <- function(key, verdict, evidence, answers, decision,
                              tech, nav = NULL) {
  htmltools::div(
    class = "pma-dp", id = paste0("domain_page_", key),
    verdict,
    step3_domain_toc(key),
    step3_domain_section(key, "question", step3_question_text(key)),
    step3_domain_section(key, "evidence", evidence),
    step3_domain_section(key, "answers", answers),
    step3_domain_section(key, "decision", decision),
    step3_tech_notes(key, tech),
    nav)
}

# Inconsistency's section 3 when no question is showing. "Answered from the
# data" is true only once a rating against a threshold exists; before that
# the line says what will happen instead.
step3_incon_answers_intro <- function(is_rated, has_threshold) {
  if (isTRUE(is_rated) && isTRUE(has_threshold)) {
    return(paste0("Nothing to answer on this route: both of the algorithm's ",
                  "questions were answered from the data. Check the forest ",
                  "plot, then confirm or override in Decision."))
  }
  paste0("Nothing to answer yet. Once the analysis is rated against a ",
         "threshold, a question appears here if the studies fall on both ",
         "sides of it. The forest plot is below.")
}

# Section 4's common tail: the override (with its rationale) and the
# confirmation, in that order. The confirmation is a direct child of the
# section, never inside a <details>, so it is visible without expanding
# anything.
step3_decision_tail <- function(override, confirm) {
  htmltools::tagList(
    htmltools::div(class = "pma-dp-override", override),
    htmltools::div(class = "pma-dp-confirm", confirm))
}
