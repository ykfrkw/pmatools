# step3_node_cards.R - the numbered steps of each decision flowchart, and the
# detail panels (node cards) that pair one-to-one with them in section 3
#
# Section 3 of every Step 3 domain page ("Your answers and the flowchart",
# R/step3_domain_page.R) makes the chart the answering surface: each node
# opens its panel. This file owns the pairing: PMA_FLOWCHART_STEPS lists every
# decision node of every figure (inst/figures/<fig>.svg, element ids
# containing "-node-") in flowchart order, numbers them Q1, Q2, ..., and says
# whether a reviewer's input answers the node ("input") or the app shows a
# read-only answer ("derived": computed from the data, or from the
# reviewer's answers to other nodes). Every node has exactly one card and
# every card names exactly one node; tests/testthat/test-node-cards.R checks
# both directions against the figures and the built Step 3 UI.
#
# What it reads: the step table below and, on the server, the rated object's
# domain_facts() (through step3_server()'s domain_fact_table()). What it
# produces: pma_flowchart_steps_json(), the `data-pma-steps` attribute
# pma_flowchart() (R/judgment_display.R) writes on each chart, which
# www/flowchart.js reads to draw the Q badges and make the nodes buttons;
# step3_node_card() and step3_derived_card(), the card shells step3_ui()
# (R/step3_grade.R) and the publication-bias wizard (R/step3_pubias.R) place;
# and the nodefacts_<node> outputs that print the deciding numbers inside the
# derived cards. Each card is its node's detail panel: www/flowchart-panels.js
# opens it from the node and paints its route state; www/domain-page.css styles it.
#
# Nothing here rates anything. The table is display metadata, not the
# node -> input map of R/flowchart_nodes.R (which names the input widgets and
# edges, and stays the one place those are wired).
#
# THE ADMISSION RULE: a function belongs here when it knows which flowchart
# step a card stands for. A card's widgets stay in step3_ui() or the wizard;
# the rule that decides a node stays in the package.

# The read-only cards' default source line. Indirectness's derived nodes
# override it: the reviewer's own answers decide them, not the data.
STEP3_NODE_SOURCE_DATA <- "Answered from the data"
STEP3_NODE_SOURCE_PIC <- paste(
  "Answered by your Population, Intervention and Comparator answers")
STEP3_NODE_SOURCE_OUTCOME <- "Answered by your Outcome answer"

.step <- function(node, title, kind = "input", facts = NULL, source = NULL,
                  answer = TRUE) {
  list(node = node, title = title, kind = kind, facts = facts,
       source = source, answer = answer)
}

# Per figure key (PMA_FLOWCHART_FIGS[[domain]]$fig), the decision nodes in
# the order the chart reads, top to bottom and left to right. `facts` names
# the domain_facts() keys printed in a derived card; `answer = FALSE` drops
# the computed Yes / No for a node with no answer of its own (the
# Indirectness start box).
PMA_FLOWCHART_STEPS <- list(
  rob = list(
    .step("pma-rob-node-dominance",
          "Dominance by high risk of bias studies"),
    .step("pma-rob-node-appreciable",
          "Appreciable evidence exists from low risk of bias studies",
          kind = "derived",
          facts = c("high_rob_studies", "high_rob_weight_share")),
    .step("pma-rob-node-magnitude",
          "High versus low risk of bias estimates")),
  incon = list(
    .step("pma-incon-node-step1",
          paste("Step 1: important differences in point estimates and",
                "limited overlap of confidence intervals?"),
          kind = "derived",
          facts = c("i2_assessable", "rare_flow", "i2", "tau2", "q_pvalue")),
    .step("pma-incon-node-step2",
          "Step 2: where do the point estimates fall relative to the threshold?",
          kind = "derived", facts = c("zone_counts", "zone_decision")),
    .step("pma-incon-node-step3",
          "Step 3: subgroup explanation")),
  impre = list(
    .step("pma-impre-node-crosses",
          "Does the pooled 95% confidence interval cross the chosen threshold?",
          kind = "derived",
          facts = c("confidence_interval", "threshold_position")),
    .step("pma-impre-node-both",
          paste("Does it also cross the second threshold (important benefit",
                "and important harm)?"),
          kind = "derived", facts = c("confidence_interval", "threshold_zone")),
    .step("pma-impre-node-large",
          "Implausibly large effect"),
    .step("pma-impre-node-ois",
          "Optimal information size (OIS)",
          facts = c("ois", "ois_used"))),
  indirect = list(
    .step("pma-indirect-node-root",
          "Compare the question of interest with the PICO of the studies",
          kind = "derived", answer = FALSE,
          source = "Answered by the four PICO questions on this page"),
    .step("pma-indirect-node-population",
          "Population"),
    .step("pma-indirect-node-intervention",
          "Intervention"),
    .step("pma-indirect-node-comparison",
          "Comparator"),
    .step("pma-indirect-node-similarity",
          paste("Are the biological or social factors sufficiently similar",
                "to anticipate a similar impact on the target outcome?"),
          kind = "derived", source = STEP3_NODE_SOURCE_PIC),
    .step("pma-indirect-node-surrogate",
          "Outcome: surrogate or not"),
    .step("pma-indirect-node-pathway",
          paste("How far is the surrogate from the patient-important",
                "endpoint in the causal pathway?"),
          kind = "derived", source = STEP3_NODE_SOURCE_OUTCOME),
    .step("pma-indirect-node-definition",
          "Are the outcome definitions and time frames similar to the target?",
          kind = "derived", source = STEP3_NODE_SOURCE_OUTCOME)),
  pubias = list(
    .step("pma-pubias-node-q0", "Did the studies show an important effect?",
          kind = "derived"),
    .step("pma-pubias-node-q1",
          "Small and industry-sponsored studies"),
    .step("pma-pubias-node-registry",
          "Overall reporting-bias judgment"),
    .step("pma-pubias-node-q2",
          "Are there enough studies (10 or more) to examine funnel asymmetry?",
          kind = "derived"),
    .step("pma-pubias-node-q3",
          "Funnel plot asymmetry"),
    .step("pma-pubias-node-q4",
          "Unpublished studies documented"))
)

# The steps of one figure with their badge ("Q1", ...) attached.
pma_flowchart_steps <- function(fig) {
  steps <- PMA_FLOWCHART_STEPS[[fig]]
  if (is.null(steps)) return(list())
  lapply(seq_along(steps), function(i) {
    s <- steps[[i]]
    s$badge <- paste0("Q", i)
    s$fig <- fig
    s
  })
}

# One step by node id, from whichever figure draws it; NULL when unknown.
pma_flowchart_step <- function(node) {
  fig <- sub("^pma-([a-z]+)-node-.*$", "\\1", node)
  for (s in pma_flowchart_steps(fig)) {
    if (identical(s$node, node)) return(s)
  }
  NULL
}

# `data-pma-steps`: {node: {badge, title}} for one figure, "" for none.
pma_flowchart_steps_json <- function(fig) {
  steps <- pma_flowchart_steps(fig)
  if (!length(steps)) return("")
  payload <- stats::setNames(
    lapply(steps, function(s) list(badge = s$badge, title = s$title,
                                   kind = s$kind)),
    vapply(steps, `[[`, "", "node"))
  as.character(jsonlite::toJSON(payload, auto_unbox = TRUE))
}

# Element ids are document-global; a card's id is derived from its node so
# a click on the node can find it, and an output id must be a valid input
# name, hence the underscores.
step3_node_card_id <- function(node) paste0("card-", node)
step3_node_facts_id <- function(node) {
  paste0("nodefacts_", gsub("-", "_", sub("^pma-", "", node)))
}

# The shell shared by both kinds of card. A card is its node's detail
# PANEL: hidden until the node on the chart, or its row in "All questions
# as a list", is activated; then www/flowchart-panels.js shows it as a
# popover beside the node or directly under the chart. It is always in the
# DOM, so the inputs inside stay bound while it is closed. The badge is the
# "Q2" drawn on the node; screen readers hear "Flowchart step Q2" through
# aria-describedby. The status line is filled from the lit route ("Your
# answer needed", "On the route: No", "Not reached on this route").
.step3_card_shell <- function(step, kind_class, ...) {
  id <- step3_node_card_id(step$node)
  htmltools::div(
    class = paste("pma-dp-qcard pma-node-card", kind_class),
    id = id, `data-pma-node` = step$node, `data-pma-fig` = step$fig,
    tabindex = "-1", role = "dialog", `aria-modal` = "false",
    `aria-labelledby` = paste0(id, "-title"),
    `aria-describedby` = paste0(id, "-badge ", id, "-status"),
    htmltools::div(
      class = "pma-dp-qhead",
      htmltools::span(class = "pma-qbadge", id = paste0(id, "-badge"),
                      htmltools::span(class = "pma-visually-hidden",
                                      "Flowchart step "),
                      step$badge),
      htmltools::span(class = "pma-dp-qtitle", id = paste0(id, "-title"),
                      step$title),
      htmltools::tags$button(type = "button", class = "pma-panel-close",
                             `data-pma-panel-close` = "true",
                             `aria-label` = paste("Close", step$badge),
                             htmltools::HTML("&times;"))),
    htmltools::p(class = "pma-node-status", id = paste0(id, "-status")),
    # Off the route only: what a computed node would answer if the route
    # reached it (R/step3_node_answers.R). Empty, and hidden, otherwise.
    htmltools::p(class = "pma-node-ifreached", hidden = NA),
    ...)
}

# A card that holds the reviewer's answer to its node: the domain's own
# widgets go in `...`, unchanged. `examples` is the per-question "Show Core
# GRADE examples" disclosure, when there is one.
step3_node_card <- function(node, ..., examples = NULL) {
  step <- pma_flowchart_step(node)
  stopifnot(!is.null(step))
  .step3_card_shell(
    step, "pma-node-input", ...,
    if (length(step$facts)) {
      shiny::uiOutput(step3_node_facts_id(node), class = "pma-node-detail")
    },
    examples)
}

# A read-only card for a node no widget answers. The answer is worked out
# on the server (R/step3_node_answers.R) and carried on the chart, from
# which www/flowchart-panels.js copies it, so card and chart cannot
# disagree; off the route the card shows only "Not reached on this route"
# and what the node would answer if reached. The deciding numbers are the
# rating's own facts (nodefacts_<node>), or `detail` when the caller
# already has them (the publication-bias wizard's Q0 and k lines).
step3_derived_card <- function(node, detail = NULL, ...) {
  step <- pma_flowchart_step(node)
  stopifnot(!is.null(step))
  .step3_card_shell(
    step, "pma-node-derived",
    htmltools::p(class = "pma-node-source",
                 step$source %||% STEP3_NODE_SOURCE_DATA),
    if (isTRUE(step$answer)) {
      htmltools::p(class = "pma-node-answer",
                   "Answer: ",
                   htmltools::strong(class = "pma-node-answer-value",
                                     "not rated yet"))
    },
    if (!is.null(detail)) htmltools::div(class = "pma-node-detail", detail),
    if (length(step$facts)) {
      shiny::uiOutput(step3_node_facts_id(node), class = "pma-node-detail")
    },
    ...)
}

# Server half: one nodefacts_<node> output per step that names facts. Read
# off the rating, so a card says nothing before there is one.
step3_node_cards_server <- function(output, grade_obj, domain_fact_table) {
  figs <- vapply(PMA_FLOWCHART_FIGS, `[[`, "", "fig")
  for (.domain in names(figs)) {
    for (.step_row in pma_flowchart_steps(figs[[.domain]])) {
      if (!length(.step_row$facts)) next
      local({
        domain <- .domain
        keys <- .step_row$facts
        out_id <- step3_node_facts_id(.step_row$node)
        output[[out_id]] <- shiny::renderUI({
          if (is.null(grade_obj())) return(NULL)
          facts <- tryCatch(domain_fact_table(domain), error = function(e) NULL)
          pma_facts_list(facts, keys = keys)
        })
        shiny::outputOptions(output, out_id, suspendWhenHidden = FALSE)
      })
    }
  }
  invisible(NULL)
}
