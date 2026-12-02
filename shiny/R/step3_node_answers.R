# step3_node_answers.R - what each flowchart decision node answered, worked
# out on the server, for the node's card and the node's own label
#
# Every Step 3 detail panel (R/step3_node_cards.R) and node chip says where
# the route stands at its node: "On the route: Yes", "Your answer needed", or "Not
# reached on this route" with, for a node the data decide, what it would
# have answered ("If reached: Yes (k = 17 >= 10)"). Until 3.14.0 the browser
# read that answer off the chart's lit edge label, which failed on an edge
# with no label (RoB's "appreciable evidence" node printed "reached") and on
# an edge whose label is not an answer (Imprecision's "Reached"). This file
# decides the answer in R instead.
#
# What it reads: the figure's edge labels (inst/figures/<fig>.svg, parsed
# once per figure), the route's element ids (the `flow_path` fact, or the
# publication-bias wizard's step3_pubias_flow_ids()), and the domain's
# domain_facts() rows. What it produces: pma_flowchart_node_answers(), a
# list node id -> list(answer or statement, by, if_reached), and its JSON, which
# pma_flowchart() (R/judgment_display.R) writes as `data-pma-answers` for
# www/flowchart-panels.js and www/flowchart.js to print. Nothing here rates
# anything: an answer is the edge the package's route took, or a restatement
# of a fact the package recorded.
#
# THE ADMISSION RULE: a function belongs here when it turns the route or the
# facts into the words a panel or chip prints for one node. Who answered it is
# R/step3_node_attribution.R; which panel stands for which node,
# R/step3_node_cards.R; the rule that decides a node stays in the package.

# Edge labels that are not answers to the node's question, reworded. The
# OIS node's edges are labelled with the outcome of the comparison.
PMA_FLOWCHART_EDGE_ANSWERS <- c(
  "pma-impre-edge-ois-nodown" = "Yes, the OIS is met",
  "pma-impre-edge-ois-down1"  = "No, N is below the OIS",
  "pma-impre-edge-ois-down2"  = "No, N is far below the OIS"
)

.pma_edge_label_cache <- new.env(parent = emptyenv())

# Edge id -> its label text, for one figure. An edge drawn without a label
# (RoB's appreciable -> magnitude) maps to "".
pma_flowchart_edge_labels <- function(fig, dir = NULL) {
  key <- paste(fig, dir %||% "", sep = "|")
  if (!is.null(.pma_edge_label_cache[[key]])) return(.pma_edge_label_cache[[key]])
  path <- pma_flowchart_path(fig, dir = dir)
  if (is.na(path)) return(character(0))
  svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
  groups <- regmatches(svg, gregexpr(
    sprintf('(?s)<g[^>]*id="pma-%s-edge-[^"]+".*?</g>', fig), svg, perl = TRUE))[[1]]
  ids <- sub('(?s)^<g[^>]*id="([^"]+)".*$', "\\1", groups, perl = TRUE)
  labels <- vapply(groups, function(g) {
    m <- regmatches(g, regexpr(
      "(?s)pma-fc-edge-label[^>]*>.*?</text>", g, perl = TRUE))
    if (!length(m)) return("")
    trimws(gsub("\\s+", " ", gsub("<[^>]+>", "", sub("^[^>]*>", "", m))))
  }, "", USE.NAMES = FALSE)
  out <- stats::setNames(labels, ids)
  .pma_edge_label_cache[[key]] <- out
  out
}

# One fact's value, or NA.
.pma_fact <- function(facts, key) {
  if (is.null(facts) || !is.data.frame(facts)) return(NA_character_)
  v <- facts$value[facts$key == key]
  if (length(v) != 1L || is.na(v)) NA_character_ else as.character(v)
}

# Nodes that are statements, not questions: no Yes / No, and nothing to
# say off the route. Each takes the domain's facts and returns
# list(statement, detail) - the chip's few words and the panel's sentence -
# or NULL when the facts do not say.
PMA_FLOWCHART_NODE_STATEMENTS <- list(
  # Fig 7-2's "appreciable evidence from low risk of bias studies" is a
  # statement the package never decides (R/domain_rob.R): below the
  # dominance gate it always holds. Shown as the low risk of bias share,
  # judged against that gate, from "38% (dominance threshold 50%;
  # dominated: no)" or its count-share fallback.
  "pma-rob-node-appreciable" = function(facts) {
    v <- .pma_fact(facts, "high_rob_weight_share")
    share <- regmatches(v, regexec("(\\d+)%", v))[[1]]
    gate <- regmatches(v, regexec("dominance threshold (\\d+)%", v))[[1]]
    if (is.na(v) || length(share) != 2L || length(gate) != 2L ||
        grepl("neither", v, fixed = TRUE)) {
      return(NULL)
    }
    low <- 100L - as.integer(share[[2]])
    of_what <- if (grepl("count share", v, fixed = TRUE)) "studies" else
      "weight"
    list(statement = sprintf("%d%% low-RoB %s", low, of_what),
         detail = sprintf(paste0("studies not at high risk of bias hold %d%% ",
                                 "of the %s; the evidence is dominated only ",
                                 "when high risk of bias studies hold at least %s%%"),
                          low, of_what, gate[[2]]))
  }
)

# What each numbered node of `fig` answered on this route. `on_ids` are the
# lit element ids; `facts` the domain's facts (or NULL); `extra` a list
# node -> list(answer, detail) the caller already knows (the publication-bias
# wizard's k check), used only off the route or where no lit edge answers;
# `by` a list node -> list(by, by_note) (step3_node_attribution()).
# A reached node gets `answer` (or `statement`) and its `by`; a node off
# the route gets `if_reached` when `extra` can say what it would answer.
pma_flowchart_node_answers <- function(fig, on_ids = character(0),
                                       facts = NULL, extra = NULL,
                                       dir = NULL, by = NULL) {
  steps <- pma_flowchart_steps(fig)
  if (!length(steps) || !length(on_ids)) return(list())
  labels <- pma_flowchart_edge_labels(fig, dir = dir)
  out <- list()
  for (s in steps) {
    node <- s$node
    statement <- PMA_FLOWCHART_NODE_STATEMENTS[[node]]
    if (!is.null(statement)) {
      said <- if (node %in% on_ids) statement(facts)
      if (!is.null(said)) out[[node]] <- said
      next
    }
    known <- extra[[node]]
    if (node %in% on_ids) {
      prefix <- paste0(sub("-node-", "-edge-", node, fixed = TRUE), "-")
      lit <- on_ids[startsWith(on_ids, prefix)]
      words <- ifelse(lit %in% names(PMA_FLOWCHART_EDGE_ANSWERS),
                      PMA_FLOWCHART_EDGE_ANSWERS[lit], labels[lit])
      words <- unique(words[!is.na(words) & nzchar(words)])
      # The lit edge is the route the package took: it wins over anything
      # the caller knows.
      answer <- if (length(words)) paste(words, collapse = " / ") else
        known$answer
      if (!is.null(answer)) {
        out[[node]] <- c(list(answer = answer), Filter(Negate(is.null), list(
          by = by[[node]]$by, by_note = by[[node]]$by_note)))
      }
    } else if (!is.null(known$answer)) {
      out[[node]] <- list(if_reached = if (is.null(known$detail)) {
        known$answer
      } else {
        sprintf("%s (%s)", known$answer, known$detail)
      })
    }
  }
  out
}

# `data-pma-answers`, "" when nothing is answered.
pma_flowchart_answers_json <- function(answers) {
  if (!length(answers)) return("")
  as.character(jsonlite::toJSON(answers, auto_unbox = TRUE))
}

# The figure node each publication-bias wizard key stands for
# (inst/figures/pubias.svg). Read by R/step3_pubias.R too.
STEP3_PUBIAS_NODE_FIG_IDS <- c(q1 = "pma-pubias-node-q1",
                               extra = "pma-pubias-node-registry",
                               q3 = "pma-pubias-node-q3",
                               q4 = "pma-pubias-node-q4")

# The figure node the wizard is waiting on, or NULL: its current node
# (`node`, a wizard key) while `answers[[node]]` is still empty.
step3_pubias_pending_node <- function(node, answers) {
  if (length(node) != 1L || is.na(node) ||
      !node %in% names(STEP3_PUBIAS_NODE_FIG_IDS)) {
    return(NULL)
  }
  value <- answers[[node]]
  if (!is.null(value) && length(value) == 1L && !is.na(value) &&
      nzchar(value)) {
    return(NULL)
  }
  unname(STEP3_PUBIAS_NODE_FIG_IDS[[node]])
}

# The publication-bias wizard's Q2 (statistical analysis feasible?) as an
# `extra` entry, so the card can say what it would answer before the route
# gets there. Same test the wizard and assess_pubias() use.
step3_pubias_q2_known <- function(k, rare_flow = FALSE) {
  k <- suppressWarnings(as.numeric(k))
  if (length(k) != 1L || is.na(k)) return(NULL)
  feasible <- step3_pubias_statistical(k, rare_flow)
  detail <- if (isTRUE(rare_flow) && !feasible) {
    sprintf("rare-event analysis, k = %g", k)
  } else {
    # ASCII ">=" on purpose: a non-UTF-8 R locale mangles a literal
    # U+2265; www/flowchart-panels.js prints it as the symbol.
    sprintf("k = %g %s %d", k, if (feasible) ">=" else "<",
            STEP3_PUBIAS_MIN_K)
  }
  list(answer = if (feasible) "Yes" else "No", detail = detail)
}

# Inconsistency's step 3 (a credible subgroup?) is the one node there the
# reviewer answers. With no answer yet the package still lights a route
# through it, so without this the chip would read "No · auto" and nothing
# would ask. The node, or NULL once answered or off the route.
step3_incon_pending_node <- function(fig, on_ids, subgroup_explained) {
  node <- "pma-incon-node-step3"
  if (!identical(fig, "incon") || !node %in% on_ids) return(NULL)
  answered <- length(subgroup_explained) == 1L &&
    !is.na(subgroup_explained) && nzchar(subgroup_explained)
  if (answered) NULL else node
}
