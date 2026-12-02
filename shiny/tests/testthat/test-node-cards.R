# test-node-cards.R - the one-to-one pairing of flowchart decision nodes and
# question cards (R/step3_node_cards.R), on all five domain pages.
#
# Reads the figures (staged or source copy), the built step3_ui() and, for
# Publication bias, whose cards the wizard renders on the server, the
# wizard's source. Writes nothing. THE ADMISSION RULE: a test of which card
# stands for which node, or of the badge that links them, belongs here; what
# a node is wired to belongs in test-flowchart-nodes-map.R.

library(testthat)

.fig_dir <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "figures"),
             file.path(dirname(PMA_APP_ROOT), "inst", "figures"))
  hit <- Filter(dir.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

.svg_nodes <- function(fig) {
  svg <- paste(readLines(file.path(.fig_dir, paste0(fig, ".svg")),
                         warn = FALSE), collapse = "\n")
  m <- regmatches(svg, gregexpr('id="pma-[a-z]+-node-[^"]+"', svg))[[1]]
  sub('^id="([^"]+)"$', "\\1", m)
}

# The domain page each figure is drawn on.
.page_of <- c(rob = "rob", incon = "inconsistency", impre = "imprecision",
              indirect = "indirectness", pubias = "pubias")

# Every data-pma-node value under a tag, in document order.
.card_nodes <- function(x) {
  if (inherits(x, "shiny.tag")) {
    here <- if (grepl("pma-node-card", paste(x$attribs$class %||% "",
                                             collapse = " "))) {
      x$attribs[["data-pma-node"]]
    }
    return(c(here, unlist(lapply(x$children, .card_nodes))))
  }
  if (is.list(x)) return(unlist(lapply(x, .card_nodes)))
  NULL
}

test_that("every decision node of every figure is a numbered step", {
  skip_if(is.na(.fig_dir), "no figures directory in this checkout")
  for (fig in names(.page_of)) {
    steps <- pma_flowchart_steps(fig)
    nodes <- vapply(steps, `[[`, "", "node")
    expect_setequal(nodes, .svg_nodes(fig))
    expect_false(anyDuplicated(nodes) > 0, info = fig)
    expect_identical(vapply(steps, `[[`, "", "badge"),
                     paste0("Q", seq_along(steps)), info = fig)
    for (s in steps) {
      expect_true(s$kind %in% c("input", "derived"), info = s$node)
      expect_true(nzchar(s$title), info = s$node)
    }
  }
})

test_that("each node has exactly one card and each card one node", {
  ui <- step3_ui()
  for (fig in setdiff(names(.page_of), "pubias")) {
    page <- htmltools::tagQuery(ui)$find(paste0("#domain_page_",
                                                .page_of[[fig]]))
    cards <- .card_nodes(page$selectedTags())
    nodes <- vapply(pma_flowchart_steps(fig), `[[`, "", "node")
    expect_false(anyDuplicated(cards) > 0, info = fig)
    expect_setequal(cards, nodes)
    # In the chart's order, so Q1, Q2, ... read down the column.
    expect_identical(unname(cards), nodes, info = fig)
  }
})

test_that("the publication-bias wizard renders a card for all six nodes", {
  src <- paste(readLines(file.path(PMA_APP_ROOT, "R", "step3_pubias.R"),
                         warn = FALSE), collapse = "\n")
  nodes <- vapply(pma_flowchart_steps("pubias"), `[[`, "", "node")
  # The four asked nodes through the key -> node table; the two computed
  # ones by name in the wizard.
  expect_setequal(c(unname(STEP3_PUBIAS_NODE_FIG_IDS),
                    "pma-pubias-node-q0", "pma-pubias-node-q2"), nodes)
  expect_match(src, "PUBIAS_NODE_FIG_IDS <- STEP3_PUBIAS_NODE_FIG_IDS",
               fixed = TRUE)
  # The two computed nodes are read-only cards; the four asked ones go
  # through the wizard's key -> node table.
  expect_match(src, 'step3_derived_card("pma-pubias-node-q0"', fixed = TRUE)
  expect_match(src, 'step3_derived_card("pma-pubias-node-q2"', fixed = TRUE)
  for (key in c("q1", "extra", "q3", "q4")) {
    expect_match(src, sprintf('.card("%s")', key), fixed = TRUE, info = key)
  }
  # The breadcrumb's Change links moved into the cards, same input ids.
  expect_match(src, 'shiny::actionLink(paste0("pubias_open_", nd)',
               fixed = TRUE)
  expect_false(grepl('output$pubias_breadcrumb <-', src, fixed = TRUE))
})

test_that("a card carries the node's badge, for sight and for screen readers", {
  html <- as.character(step3_node_card("pma-rob-node-dominance", "body"))
  expect_match(html, 'id="card-pma-rob-node-dominance"', fixed = TRUE)
  expect_match(html, 'data-pma-node="pma-rob-node-dominance"', fixed = TRUE)
  # A panel: focusable by script when opened, not a tab stop while hidden.
  expect_match(html, 'tabindex="-1"', fixed = TRUE)
  expect_match(html, 'role="dialog"', fixed = TRUE)
  expect_match(html, 'data-pma-panel-close="true"', fixed = TRUE)
  expect_match(html, paste0('aria-describedby="card-pma-rob-node-dominance-',
                            'badge card-pma-rob-node-dominance-status"'),
               fixed = TRUE)
  expect_match(html, "Flowchart step </span>\\s*Q1")
  expect_match(html, 'class="pma-node-status"', fixed = TRUE)

  derived <- as.character(step3_derived_card("pma-incon-node-step2"))
  expect_match(derived, "Answered from the data", fixed = TRUE)
  expect_match(derived, "pma-node-answer-value", fixed = TRUE)
  expect_match(derived, 'id="nodefacts_incon_node_step2"', fixed = TRUE)
  expect_match(derived, "Q2", fixed = TRUE)
  # Indirectness's derived nodes are answered by the reviewer's answers.
  expect_match(as.character(step3_derived_card("pma-indirect-node-pathway")),
               STEP3_NODE_SOURCE_OUTCOME, fixed = TRUE)
  expect_error(step3_node_card("pma-rob-node-nonsense"))
})

test_that("the chart carries the same badges the cards do", {
  skip_if(is.na(.fig_dir), "no figures directory in this checkout")
  for (fig in names(.page_of)) {
    html <- paste(as.character(pma_flowchart(fig, dir = .fig_dir)),
                  collapse = "")
    expect_match(html, sprintf('data-pma-fig="%s"', fig), fixed = TRUE)
    steps <- jsonlite::fromJSON(pma_flowchart_steps_json(fig),
                                simplifyVector = FALSE)
    expect_identical(names(steps),
                     vapply(pma_flowchart_steps(fig), `[[`, "", "node"))
    expect_identical(steps[[1]]$badge, "Q1")
    expect_match(html, "data-pma-steps=", fixed = TRUE)
  }
  expect_identical(pma_flowchart_steps_json("nonsense"), "")
})

test_that("the panel script replaces the popover and the card links", {
  www <- file.path(PMA_APP_ROOT, "www")
  expect_false(file.exists(file.path(www, "flowchart-popover.js")))
  expect_false(file.exists(file.path(www, "flowchart-cards.js")))
  panels <- paste(readLines(file.path(www, "flowchart-panels.js"),
                            warn = FALSE), collapse = "\n")
  expect_match(panels, "pmaFlowchartPanelsBound", fixed = TRUE)
  expect_match(panels, "Not reached on this route", fixed = TRUE)
  chart <- paste(readLines(file.path(www, "flowchart.js"), warn = FALSE),
                 collapse = "\n")
  expect_match(chart, "data-pma-steps", fixed = TRUE)
  expect_match(chart, "pmaFlowchartPanels.sync", fixed = TRUE)
  # Each node is a button that names its state and opens its details.
  expect_match(chart, "'. Show details'", fixed = TRUE)
  expect_match(chart, "pma-fc-chip", fixed = TRUE)
  deps <- htmltools::findDependencies(pma_flowchart("rob", dir = .fig_dir))
  scripts <- unlist(lapply(deps, function(d) unlist(d$script)))
  expect_true("flowchart-panels.js" %in% scripts)
  expect_false(any(c("flowchart-popover.js", "flowchart-cards.js") %in%
                     scripts))
})
