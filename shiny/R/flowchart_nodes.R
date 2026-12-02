# flowchart_nodes.R - which flowchart decision nodes an existing Step 3 input
# answers, and the accessible shell the charts are served in
#
# Owns two things pma_flowchart() (R/judgment_display.R) asks for while it
# inlines a Core GRADE figure:
#
#   1. pma_flowchart_node_inputs(): the table that ties a decision node of a
#      figure (an element id inside inst/figures/<fig>.svg) to the EXISTING
#      Step 3 input that answers it - the radio or select in that node's
#      question card - plus the two outgoing edges whose lit state says which
#      way the route currently goes. pma_flowchart_nodes_json() serialises
#      the rows of one figure into the `data-pma-nodes` attribute that
#      www/flowchart.js reads to name a node's current answer in its label;
#   2. pma_flowchart_a11y_svg(): strips the figure's <title>, which browsers
#      show as a hover tooltip on top of the first node, and moves its text
#      to an aria-label so the chart keeps its accessible name.
#
# Since 3.14.0 a node is answered in its detail panel: every decision node
# has a numbered panel (the node card, R/step3_node_cards.R) that a click
# on the node opens (www/flowchart-panels.js), holding the node's own
# widget. This table stays the one place a node is tied to
# its widget; session save / restore never reads it.
#
# Reads only string constants; produces a list, a JSON string and an SVG
# string. Nothing here is reactive and nothing here decides a rating.
# tests/testthat/test-flowchart-nodes-map.R pins every node and edge id
# against the figures and every input id against the Step 3 UI source, so a
# renamed widget fails a test rather than a label.
#
# THE ADMISSION RULE: a node belongs in the table only when an input that
# already exists on Step 3 answers exactly that node's question, with answers
# that map one-to-one onto the node's Yes / No edges. A node the package
# computes with no reviewer input (publication bias Q0, the Inconsistency
# steps 1-2, the Indirectness branches, whose radios carry four-way answers)
# stays out; its card is a read-only one. New widgets are not invented here.

# A function rather than a constant so that it can name STEP3_PUBIAS_USE_EGGER
# (R/step3_threshold.R) without depending on the order app.R sources files in.
pma_flowchart_node_inputs <- function() {
  yes_no <- list(list(value = "yes", label = "Yes"),
                 list(value = "no",  label = "No"))
  rob_choices <- list(list(value = "auto", label = "Auto"),
                      list(value = "yes",  label = "Yes"),
                      list(value = "no",   label = "No"))
  list(
    "pma-rob-node-dominance" = list(
      fig = "rob", input = "rob_dominated_answer",
      question = "Is the evidence dominated by high risk of bias studies?",
      choices = rob_choices, auto = "auto",
      yes_edge = "pma-rob-edge-dominance-yes",
      no_edge  = "pma-rob-edge-dominance-no",
      computed = "rob_dominated_computed",
      rationale = "rob_flowchart_rationale"),
    "pma-rob-node-magnitude" = list(
      fig = "rob", input = "rob_substantial_answer",
      question = paste("Are there substantial differences in estimate of",
                       "effect between high and low risk of bias studies?"),
      choices = rob_choices, auto = "auto",
      yes_edge = "pma-rob-edge-magnitude-different",
      no_edge  = "pma-rob-edge-magnitude-similar",
      computed = "rob_substantial_computed",
      rationale = "rob_flowchart_rationale"),
    # Yes on the chart is "implausibly large", the route to the OIS check.
    "pma-impre-node-large" = list(
      fig = "impre", input = "large_effect",
      question = "Is the effect implausibly large for the evidence behind it?",
      choices = list(list(value = "auto",        label = "Auto"),
                     list(value = "implausible", label = "Yes"),
                     list(value = "plausible",   label = "No")),
      auto = "auto",
      yes_edge = "pma-impre-edge-large-yes",
      no_edge  = "pma-impre-edge-large-no",
      rationale = "large_effect_rationale"),
    "pma-incon-node-step3" = list(
      fig = "incon", input = "subgroup_explained",
      question = paste("Is the opposite-sided difference explained by a",
                       "credible subgroup?"),
      choices = yes_no,
      yes_edge = "pma-incon-edge-step3-yes",
      no_edge  = "pma-incon-edge-step3-no"),
    # The four wizard questions exist on the page only while the wizard is
    # standing on them (R/step3_pubias.R), so www/flowchart.js offers a node
    # only when its input is actually there.
    "pma-pubias-node-q1" = list(
      fig = "pubias", input = "pubias_small_industry",
      question = "Are most or all of the studies small and industry sponsored?",
      choices = yes_no,
      yes_edge = "pma-pubias-edge-q1-yes",
      no_edge  = "pma-pubias-edge-q1-no"),
    "pma-pubias-node-registry" = list(
      fig = "pubias", input = "pubias_registry_complete",
      question = paste("Is registry coverage complete, so that reporting bias",
                       "is unlikely?"),
      choices = yes_no,
      yes_edge = "pma-pubias-edge-registry-yes",
      no_edge  = "pma-pubias-edge-registry-no"),
    "pma-pubias-node-q3" = list(
      fig = "pubias", input = "pubias_funnel_asymmetry",
      question = "Does funnel plot asymmetry strongly suggest publication bias?",
      choices = list(list(value = STEP3_PUBIAS_USE_EGGER,
                          label = "Auto (Egger)"),
                     list(value = "yes", label = "Yes"),
                     list(value = "no",  label = "No")),
      auto = STEP3_PUBIAS_USE_EGGER,
      yes_edge = "pma-pubias-edge-q3-yes",
      no_edge  = "pma-pubias-edge-q3-no",
      rationale = "pubias_fa_rationale"),
    "pma-pubias-node-q4" = list(
      fig = "pubias", input = "pubias_unpublished",
      question = "Did the review team document unpublished studies?",
      choices = yes_no,
      yes_edge = "pma-pubias-edge-q4-yes",
      no_edge  = "pma-pubias-edge-q4-no")
  )
}

# The rows of one figure, keyed by node id, or an empty list.
pma_flowchart_node_map <- function(figkey) {
  rows <- pma_flowchart_node_inputs()
  rows[vapply(rows, function(r) identical(r$fig, figkey), logical(1))]
}

# The `data-pma-nodes` payload: each node's input and its Auto value, the
# two fields www/flowchart.js reads (the rest of the row is for the tests
# and the R side). "" for a figure with no answerable node, so the
# attribute can be written unconditionally and the JS can test for it.
pma_flowchart_nodes_json <- function(figkey) {
  rows <- lapply(pma_flowchart_node_map(figkey), function(r) {
    Filter(Negate(is.null), list(input = r$input, auto = r$auto))
  })
  if (!length(rows)) return("")
  as.character(jsonlite::toJSON(rows, auto_unbox = TRUE, null = "null"))
}

# The <title> of an SVG is rendered by every desktop browser as a hover
# tooltip, and on these charts the pointer is almost always over the first
# node when it appears - so the tooltip covered the very question it names.
# The text is kept as the svg's aria-label and the long <desc> stays its
# description; only the tooltip goes. A figure without a <title> passes
# through untouched. The package's figures are not edited: in the package
# the title is still the right thing for a standalone file.
pma_flowchart_a11y_svg <- function(svg) {
  title_re <- "<title[^>]*>([^<]*)</title>\\s*"
  hit <- regmatches(svg, regexec(title_re, svg, perl = TRUE))[[1L]]
  if (length(hit) < 2L) return(svg)
  title_text <- hit[[2L]]
  title_id <- sub('.*id="([^"]*)".*', "\\1",
                  regmatches(svg, regexpr("<title[^>]*>", svg)))
  svg <- sub(title_re, "", svg, perl = TRUE)
  labelled <- regmatches(svg, regexpr('aria-labelledby="[^"]*"', svg))
  if (length(labelled)) {
    ids <- strsplit(sub('aria-labelledby="([^"]*)"', "\\1", labelled),
                    "\\s+")[[1L]]
    rest <- setdiff(ids, title_id)
    replacement <- sprintf('aria-label="%s"', title_text)
    if (length(rest)) {
      replacement <- paste0(replacement,
                            sprintf(' aria-describedby="%s"',
                                    paste(rest, collapse = " ")))
    }
    svg <- sub('aria-labelledby="[^"]*"', replacement, svg)
  } else {
    svg <- sub("<svg", sprintf('<svg aria-label="%s"', title_text), svg,
               fixed = TRUE)
  }
  svg
}

# The stylesheet for the numbered nodes and session controls, plus
# optionally its scripts (www/flowchart-panels.js and www/flowchart-dialog.js
# for the charts, www/session.js for the session controls), as HTML
# dependencies so Shiny puts each in <head> once however many charts a
# renderUI emits. The stylesheet is a dependency of its own so two callers
# never link it twice. `href = "."` keeps the URLs relative, which is what
# lets them resolve under shinyapps.io's /pmatools/ prefix.
pma_ux_dependency <- function(script = NULL) {
  css <- htmltools::htmlDependency(
    name = "pma-ux", version = "1.0.0", src = c(href = "."),
    stylesheet = "pma-ux.css")
  if (is.null(script)) return(htmltools::tagList(css))
  js <- htmltools::htmlDependency(
    name = paste0("pma-ux-", sub("[.]js$", "", script[[1L]])),
    version = "1.0.0", src = c(href = "."), script = script)
  htmltools::tagList(css, js)
}

# The visually hidden sentence that tells a screen-reader user what the
# numbered nodes are. NULL for a figure with no numbered step.
pma_flowchart_edit_hint <- function(figkey) {
  if (!length(pma_flowchart_steps(figkey))) return(NULL)
  htmltools::p(class = "pma-sr-only",
    paste("Each decision node is numbered Q1, Q2 and so on and shows its",
          "answer. Activate a node to open its question in a panel."))
}
