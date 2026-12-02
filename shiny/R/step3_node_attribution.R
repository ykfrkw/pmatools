# step3_node_attribution.R - who answered each flowchart decision node, as
# the chip on the node says it ("No · auto", "Yes · you")
#
# A node's chip names its answer and who gave it. Until this file the
# browser guessed the second half from the input's value, so a manual RoB
# answer the rating had set aside (no rationale, or a scalar override in
# force) still read "you". The rating is the record of what was applied, so
# the attribution is read off it here: a manual answer counts as "you" only
# when the domain's facts record it as applied.
#
# What it reads: the reviewer's current inputs for one figure (a plain list,
# never `input` itself, so every function is pure and testable) and the
# domain's domain_facts() rows. What it produces: step3_node_attribution(), a
# named list node id -> list(by, by_note), which pma_flowchart_node_answers()
# (R/step3_node_answers.R) folds into `data-pma-answers`; and
# step3_indir_check_prompt(), the line above the Indirectness chart while a
# PICO answer is still the preset default. Called from step3_server()'s
# .domain_flowchart() (R/step3_grade.R) and the publication-bias chart
# (R/step3_pubias.R).
#
# THE ADMISSION RULE: a function belongs here when it decides who gave a
# node its answer. What the answer is belongs in R/step3_node_answers.R;
# which input answers a node, in R/flowchart_nodes.R.

STEP3_BY_AUTO <- "auto"
STEP3_BY_YOU <- "you"
STEP3_BY_DATA <- "data"
STEP3_BY_DEFAULT <- "default"
STEP3_BY_PICO <- "from your PICO answers"

# The manual RoB and Imprecision nodes: the input, the input's "leave it to
# the algorithm" value, the rationale input, and the fact the package
# records only when the manual answer was applied.
STEP3_MANUAL_NODES <- list(
  "pma-rob-node-dominance" = list(input = "rob_dominated_answer", auto = "auto",
    rationale = "rob_flowchart_rationale", fact = "manual_dominance",
    override = "rob_override"),
  "pma-rob-node-magnitude" = list(input = "rob_substantial_answer",
    auto = "auto", rationale = "rob_flowchart_rationale",
    fact = "manual_substantial_difference", override = "rob_override"),
  "pma-impre-node-large" = list(input = "large_effect", auto = "auto",
    rationale = "large_effect_rationale", fact = "large_effect")
)

# The four Indirectness radios and the node each answers.
STEP3_INDIR_NODE_INPUTS <- c(
  "pma-indirect-node-population"   = "indir_population",
  "pma-indirect-node-intervention" = "indir_intervention",
  "pma-indirect-node-comparison"   = "indir_comparator",
  "pma-indirect-node-surrogate"    = "indir_outcome")

# The publication-bias wizard's four asked nodes and their inputs.
STEP3_PUBIAS_NODE_INPUTS <- c(
  "pma-pubias-node-q1"       = "pubias_small_industry",
  "pma-pubias-node-registry" = "pubias_registry_complete",
  "pma-pubias-node-q3"       = "pubias_funnel_asymmetry",
  "pma-pubias-node-q4"       = "pubias_unpublished")

.step3_value <- function(inputs, id) {
  v <- inputs[[id]]
  if (is.null(v) || length(v) != 1L || is.na(v)) "" else as.character(v)
}

.step3_has_fact <- function(facts, key) {
  is.data.frame(facts) && key %in% facts$key
}

# A manual node: "you" when the rating applied it, otherwise "auto" with the
# reason the reviewer's answer is not in force.
.step3_manual_by <- function(spec, inputs, facts) {
  value <- .step3_value(inputs, spec$input)
  if (!nzchar(value) || identical(value, spec$auto)) {
    return(list(by = STEP3_BY_AUTO))
  }
  if (.step3_has_fact(facts, spec$fact)) return(list(by = STEP3_BY_YOU))
  note <- if (!is.null(spec$override) &&
              nzchar(trimws(.step3_value(inputs, spec$override)))) {
    "your answer is set aside by the override"
  } else if (!nzchar(trimws(.step3_value(inputs, spec$rationale)))) {
    "your answer needs a rationale"
  } else {
    "your answer was not applied"
  }
  list(by = STEP3_BY_AUTO, by_note = note)
}

# Node id -> list(by, by_note) for every numbered node of `fig`. `inputs` is
# a named list of the reviewer's current input values; `confirmed` whether
# the domain's "I have reviewed this domain" box is ticked.
step3_node_attribution <- function(fig, inputs = list(), facts = NULL,
                                   confirmed = FALSE) {
  out <- list()
  for (s in pma_flowchart_steps(fig)) {
    node <- s$node
    out[[node]] <- if (!is.null(STEP3_MANUAL_NODES[[node]])) {
      .step3_manual_by(STEP3_MANUAL_NODES[[node]], inputs, facts)
    } else if (node %in% names(STEP3_INDIR_NODE_INPUTS)) {
      id <- STEP3_INDIR_NODE_INPUTS[[node]]
      is_default <- identical(.step3_value(inputs, id),
                              unname(STEP3_INDIR_DEFAULT_ANSWERS[[id]]))
      list(by = if (is_default && !isTRUE(confirmed)) STEP3_BY_DEFAULT
                else STEP3_BY_YOU)
    } else if (identical(fig, "indirect")) {
      list(by = STEP3_BY_PICO)
    } else if (node %in% names(STEP3_PUBIAS_NODE_INPUTS)) {
      value <- .step3_value(inputs, STEP3_PUBIAS_NODE_INPUTS[[node]])
      # "Accept the automated Egger test" leaves the call to the package.
      is_egger <- identical(value, STEP3_PUBIAS_USE_EGGER)
      list(by = if (is_egger) STEP3_BY_AUTO else STEP3_BY_YOU)
    } else if (identical(node, "pma-incon-node-step3")) {
      list(by = STEP3_BY_YOU)
    } else {
      # Everything else is computed: the derived nodes, and the OIS check
      # (worked out from the data against the OIS settings).
      list(by = STEP3_BY_DATA)
    }
  }
  out
}

# The line above the Indirectness chart while any PICO answer is still the
# preset default: the radios start on "No differences", so nothing else
# would ask. NULL once each has been changed or the domain confirmed.
step3_indir_check_prompt <- function(by) {
  steps <- pma_flowchart_steps("indirect")
  waiting <- Filter(function(s) {
    identical(by[[s$node]]$by, STEP3_BY_DEFAULT)
  }, steps)
  if (!length(waiting)) return(NULL)
  names <- vapply(waiting, function(s) {
    paste(s$badge, sub("^(\\w+).*$", "\\1", s$title))
  }, "")
  paste0("Check ", paste(names, collapse = ", "),
         ": click each box to confirm or change.")
}
