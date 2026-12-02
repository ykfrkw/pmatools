# step3_domain_page.R - the one page template every Step 3 domain tab uses
#
# Each of the five domain tabs (Risk of bias, Inconsistency, Indirectness,
# Imprecision, Publication bias) is the same page: the verdict card, a mini
# table of contents, then four numbered sections - 1 The question, 2 The
# evidence at a glance, 3 Your answers and the flowchart, 4 Decision - and a
# collapsed Technical notes block last. The reviewer's task (section 3) is
# never below the reasoning, and it is answered on the decision flowchart it
# feeds: each node (Q1, Q2, ...) opens its detail panel, the node card of
# R/step3_node_cards.R. The numbers that drive a verdict are drawn
# rather than buried in a table (section 2), and implementation caveats are
# out of the main flow (Technical notes).
#
# What it reads: the section headings and per-domain question copy in
# EDU_COPY$domain_page (R/educational_copy.R), and whatever tags step3_ui()
# hands it for each section. What it produces: static shells. Nothing here
# renders an output; step3_server() fills the uiOutputs placed inside, and
# R/step3_evidence_ui.R paints section 2.
#
# Depends on R/glossary.R (pma_glossary_render()) and R/step3_verdict.R (the
# verdict card the page opens on), and R/step3_node_cards.R for the node
# panels placed in section 3, opened by www/flowchart-panels.js.
# www/domain-page.css styles it; www/glossary.js opens the inline
# definitions and moves focus for the contents links; www/step3-ui.js
# remembers which blocks were open and tells Shiny when a collapsed block
# is opened, so the outputs inside are measured.
#
# THE RULE FOR A NEW HELPER: it belongs here when it is page structure shared
# by all five tabs. A domain's own widgets stay in step3_ui(); copy goes in
# EDU_COPY. Every function is pure, and tests/testthat/test-domain-page.R
# renders step3_ui() to check that all five tabs keep the template.

STEP3_PAGE_SECTION_KEYS <- c("question", "evidence", "answers", "decision")

# Outputs that sit inside a node's detail panel, which is display:none while
# closed. Shiny suspends a hidden output and only re-checks on a `shown`
# event, so these are kept running: a panel must open on its current answer,
# never on an empty or stale one. step3_domain_page_server() applies it.
STEP3_PANEL_OUTPUT_IDS <- c("rob_dominated_computed", "rob_substantial_computed",
                            "incon_answers_intro", "large_effect_rationale_msg",
                            "indir_outcome_fallback_note")

step3_section_id <- function(key, section) paste0("dp_", key, "_", section)

# The stylesheet and the glossary / disclosure script, linked once in <head>.
# `href = "."` keeps the URLs relative under shinyapps.io's /pmatools/ prefix.
pma_domain_page_dependency <- function() {
  htmltools::htmlDependency(
    name = "pma-domain-page", version = "1.0.0", src = c(href = "."),
    stylesheet = c("domain-page.css", "node-panels.css"),
    script = "glossary.js")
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

# A card for a setting that is not a flowchart node (Risk of bias's
# "some concerns" split): same look as a node card, no badge, so it can
# never be mistaken for a step of the chart. Node cards are
# step3_node_card() / step3_derived_card() in R/step3_node_cards.R.
step3_setting_card <- function(title, ..., examples = NULL) {
  htmltools::div(
    class = "pma-dp-qcard pma-setting-card",
    htmltools::div(class = "pma-dp-qhead",
                   htmltools::span(class = "pma-dp-qtitle", title)),
    ...,
    examples)
}

# Section 3's body: the chart is the answering surface. Each decision node
# on it is a button that opens that node's panel - the node card of
# R/step3_node_cards.R, which holds the node's real input - as a popover
# beside the node on a wide section, or directly under the chart on a
# narrow one (www/flowchart-panels.js). The panels are always in the DOM,
# closed ones hidden, so every input stays bound and no id is ever
# rendered twice.
#
# DOM order is the reading order for keyboard and screen readers: the
# panels, the "All questions as a list" fallback, then Settings and notes;
# www/domain-page.css draws the chart above all of them, full width, open
# and at a readable size: the figures are 960 units wide and their
# smallest text (the edge labels) is 12 units, so the chart is never drawn
# narrower than STEP3_CHART_MIN_WIDTH_PX (all text at 11px or more). On a
# narrower page it scrolls sideways in its own box (`.pma-fc-scroll`, with
# a hint), and "Open full size" shows it in a dialog.
#
# `answers` are the node panels; `settings` what on the tab is not a node
# question (the RoB "some concerns" setting, the OIS target); `after` the
# plot disclosures. Both go under "Settings and notes". `before` is an
# intro line above it all. `fig` is the figure key, for the list.
STEP3_CHART_MIN_WIDTH_PX <- 880L

step3_answers_pair <- function(answers, chart, before = NULL, after = NULL,
                               settings = NULL, fig = NULL) {
  htmltools::tagList(
    before,
    htmltools::div(
      class = "pma-dp-pair", `data-pma-fig` = fig,
      htmltools::div(
        class = "pma-dp-col-answers",
        htmltools::div(class = "pma-node-panels", answers),
        if (!is.null(fig)) step3_node_list(fig),
        if (!is.null(settings) || !is.null(after)) {
          htmltools::div(
            class = "pma-dp-settings",
            htmltools::h4(class = "pma-dp-settings-title",
                          "Settings and notes"),
            settings, after)
        }),
      htmltools::div(
        class = "pma-dp-col-chart", role = "region",
        `aria-label` = "Decision flowchart",
        # Filled by www/flowchart-panels.js while a question waits for an
        # answer ("Click Q2 on the chart to answer it.").
        htmltools::p(class = "pma-fc-prompt", `aria-live` = "polite"),
        htmltools::div(
          class = "pma-fc-tools",
          htmltools::p(class = "pma-fc-scroll-hint",
                       "Scroll the chart sideways"),
          htmltools::tags$button(type = "button",
                                 class = "btn btn-sm btn-secondary pma-fc-open",
                                 `data-pma-fc-open` = "true",
                                 "Open full size")),
        htmltools::div(class = "pma-fc-scroll", tabindex = "0", role = "group",
                       `aria-label` = "Decision flowchart, scrolls sideways",
                       chart))))
}

# The keyboard and screen-reader way in: every node as a list row with its
# badge, question, current answer (filled by www/flowchart-panels.js) and a
# button that opens the same panel a click on the node opens.
step3_node_list <- function(fig) {
  steps <- pma_flowchart_steps(fig)
  if (!length(steps)) return(NULL)
  htmltools::tags$details(
    class = "pma-node-list",
    htmltools::tags$summary("All questions as a list"),
    htmltools::tags$ol(
      lapply(steps, function(s) {
        htmltools::tags$li(
          htmltools::span(class = "pma-qbadge", `aria-hidden` = "true",
                          s$badge),
          htmltools::span(class = "pma-node-list-title", s$title),
          htmltools::span(class = "pma-node-list-answer",
                          `data-pma-list-node` = s$node),
          htmltools::tags$button(
            type = "button", class = "btn btn-sm btn-link",
            `data-pma-open-node` = s$node,
            `aria-label` = paste0("Open ", s$badge, ": ", s$title),
            paste("Open", s$badge)))
      })))
}

# One input shared by two panels (RoB's rationale): rendered once, here,
# and moved by www/flowchart-panels.js into the open panel's matching
# step3_slot(), then back. Moving keeps the element, so it stays bound.
step3_movable <- function(key, ...) {
  htmltools::div(class = "pma-movable-home", `data-pma-home` = key,
                 htmltools::div(class = "pma-movable", `data-pma-movable` = key,
                                ...))
}
step3_slot <- function(key) {
  htmltools::div(class = "pma-node-slot", `data-pma-slot` = key)
}

# The Auto / Yes / No rule, shown in both RoB node panels.
step3_rob_auto_note <- function() {
  htmltools::p(class = "pma-card-subtitle",
    paste0("Auto uses the answer computed from the data. Choose Yes or No ",
           "only when your judgment differs, and say why."))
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
