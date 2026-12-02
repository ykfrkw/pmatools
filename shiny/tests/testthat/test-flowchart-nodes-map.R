# test-flowchart-nodes-map.R - the table that makes a flowchart decision node
# clickable (R/flowchart_nodes.R), checked against the three things it names:
# the figures' element ids, the Step 3 widgets' input ids, and the values
# those widgets offer. Plus the tooltip-free SVG pma_flowchart() now serves.
#
# Reads the figures (staged or source copy) and the Step 3 UI source text.
# Writes nothing. THE ADMISSION RULE: a test of what a chart node is wired to,
# or of the accessible shell around the SVG, belongs here; a test of the
# highlighted route belongs in test-flowchart-ui.R.

library(testthat)

.fig_dir <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "figures"),
             file.path(dirname(PMA_APP_ROOT), "inst", "figures"))
  hit <- Filter(dir.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

.svg_text <- function(fig) {
  paste(readLines(file.path(.fig_dir, paste0(fig, ".svg")), warn = FALSE),
        collapse = "\n")
}

.step3_ui_source <- paste(unlist(lapply(
  c("R/step3_grade.R", "R/step3_pubias.R", "R/step3_threshold.R"),
  function(f) readLines(file.path(PMA_APP_ROOT, f), warn = FALSE))),
  collapse = "\n")

.html <- function(x) paste(as.character(x), collapse = "")

test_that("every mapped node and both of its edges exist in its figure", {
  skip_if(is.na(.fig_dir), "no figures directory in this checkout")
  for (id in names(pma_flowchart_node_inputs())) {
    row <- pma_flowchart_node_inputs()[[id]]
    svg <- .svg_text(row$fig)
    for (el in c(id, row$yes_edge, row$no_edge)) {
      expect_true(grepl(sprintf('id="%s"', el), svg, fixed = TRUE),
                  info = paste(id, el))
    }
    expect_true(grepl(sprintf('id="%s" class="pma-fc-node"', id), svg,
                      fixed = TRUE), info = id)
  }
})

test_that("every mapped input is a real Step 3 widget and a registered answer", {
  registered <- pma_outcome_input_ids()
  for (row in pma_flowchart_node_inputs()) {
    expect_true(grepl(sprintf('"%s"', row$input), .step3_ui_source,
                      fixed = TRUE), info = row$input)
    expect_true(row$input %in% registered, info = row$input)
    if (!is.null(row$rationale)) {
      expect_true(row$rationale %in% registered, info = row$rationale)
    }
    if (!is.null(row$computed)) {
      expect_true(grepl(sprintf('"%s"', row$computed), .step3_ui_source,
                        fixed = TRUE), info = row$computed)
    }
  }
})

test_that("the popover offers exactly the values each widget accepts", {
  rows <- pma_flowchart_node_inputs()
  values <- function(id) vapply(rows[[id]]$choices, `[[`, "", "value")
  expect_setequal(values("pma-rob-node-dominance"), PMA_ROB_NODE_CHOICE_VALUES)
  expect_setequal(values("pma-rob-node-magnitude"), PMA_ROB_NODE_CHOICE_VALUES)
  expect_setequal(values("pma-impre-node-large"),
                  unname(STEP3_LARGE_EFFECT_CHOICES))
  expect_setequal(values("pma-pubias-node-q3"),
                  c(STEP3_PUBIAS_USE_EGGER, "yes", "no"))
  for (id in c("pma-pubias-node-q1", "pma-pubias-node-registry",
               "pma-pubias-node-q4", "pma-incon-node-step3")) {
    expect_setequal(values(id), c("yes", "no"))
  }
  # An Auto value, when there is one, is one of the choices.
  for (row in rows) {
    if (!is.null(row$auto)) {
      expect_true(row$auto %in% vapply(row$choices, `[[`, "", "value"))
    }
  }
  # Yes on the chart is the implausible answer: that edge leads to the OIS.
  impre <- rows[["pma-impre-node-large"]]$choices
  expect_identical(impre[[which(vapply(impre, `[[`, "", "label") == "Yes")]]$value,
                   "implausible")
})

test_that("nodes with no reviewer input stay out of the table", {
  ids <- names(pma_flowchart_node_inputs())
  expect_false("pma-pubias-node-q0" %in% ids)
  expect_false(any(grepl("^pma-indirect-", ids)))
  expect_identical(pma_flowchart_nodes_json("indirect"), "")
  parsed <- jsonlite::fromJSON(pma_flowchart_nodes_json("rob"),
                               simplifyVector = FALSE)
  expect_setequal(names(parsed),
                  c("pma-rob-node-dominance", "pma-rob-node-magnitude"))
  # The browser gets only what www/flowchart.js reads: input and Auto value.
  expect_identical(parsed[["pma-rob-node-dominance"]],
                   list(input = "rob_dominated_answer", auto = "auto"))
  incon <- jsonlite::fromJSON(pma_flowchart_nodes_json("incon"),
                              simplifyVector = FALSE)
  expect_identical(incon[["pma-incon-node-step3"]],
                   list(input = "subgroup_explained"))
})

test_that("the served chart has no <title> tooltip but keeps its name", {
  skip_if(is.na(.fig_dir), "no figures directory in this checkout")
  for (fig in c("rob", "incon", "impre", "pubias", "indirect")) {
    html <- .html(pma_flowchart(fig, dir = .fig_dir))
    expect_false(grepl("<title", html, fixed = TRUE), info = fig)
    expect_match(html, '<svg[^>]*aria-label="[^"]+"', info = fig)
    expect_match(html, sprintf('aria-describedby="%s-desc"', fig), info = fig)
    expect_false(grepl("aria-labelledby", html, fixed = TRUE), info = fig)
  }
  rob <- .html(pma_flowchart("rob", dir = .fig_dir))
  expect_match(rob, 'aria-label="Risk of bias: the Core GRADE Guide', fixed = TRUE)
  expect_match(rob, "data-pma-nodes=", fixed = TRUE)
  expect_match(rob, "pma-sr-only", fixed = TRUE)
})

test_that("the a11y rewrite leaves an SVG without a title alone", {
  svg <- '<svg viewBox="0 0 1 1"><g id="a"/></svg>'
  expect_identical(pma_flowchart_a11y_svg(svg), svg)
})
