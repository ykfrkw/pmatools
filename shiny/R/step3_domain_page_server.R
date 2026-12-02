# step3_domain_page_server.R - fills section 2 and the Technical notes of
# every Step 3 domain page
#
# The domain page template (R/step3_domain_page.R) places two outputs per
# tab that step3_ui() never had before it: evidence_<key>, the stat tiles and
# compact picture of "The evidence at a glance", and tech_notes_<key>, the
# provenance sentence that used to caption each flowchart ("as implemented by
# assess_rob() in R/domain_rob.R ...", plus where pmatools reads the source
# its own way, or the legacy rule-set note). This file renders both.
#
# What it reads: step3_server()'s own reactives, passed in by name -
# grade_obj() (the rated object), domain_fact_table() (its facts for one
# domain), indir_subdomains() (the PICO answers being sent) and the
# publication-bias wizard's list from step3_pubias_server() (k, Egger's test,
# the trim-and-fill fit, the node) - plus presented_ma() and the wizard's
# input$pubias_unpublished. What it produces: the ten outputs above. It rates
# nothing and computes no judgment: the models in R/step3_evidence.R and
# R/step3_evidence_answers.R only read.
#
# A plain function of input / output like step3_pubias_server(), never a
# module, so the output ids stay bare. Called from step3_server() right after
# the wizard is wired. THE RULE FOR A NEW HELPER: a server half that only
# feeds the page template's own slots belongs here; anything that feeds
# grade_meta() stays in R/step3_grade.R.

step3_domain_page_server <- function(input, output, grade_obj,
                                     domain_fact_table, indir_subdomains,
                                     pubias_wiring, presented_ma, state) {
  facts_of <- function(domain) {
    if (is.null(grade_obj())) return(NULL)
    domain_fact_table(domain)
  }
  .safe <- function(expr, scope) {
    model <- tryCatch(expr, error = function(e) NULL)
    step3_evidence_ui(model, scope)
  }

  output$evidence_rob <- shiny::renderUI({
    g <- grade_obj()
    if (is.null(g)) return(step3_evidence_ui(NULL, "rob-ev"))
    .safe(step3_evidence_rob(facts_of("Risk of bias"),
                             analysis_set = g$rob_analysis_set %||% "all"),
          "rob-ev")
  })
  output$evidence_inconsistency <- shiny::renderUI({
    g <- grade_obj()
    if (is.null(g)) return(step3_evidence_ui(NULL, "incon-ev"))
    .safe(step3_evidence_incon(facts_of("Inconsistency"), meta = g$meta),
          "incon-ev")
  })
  output$evidence_imprecision <- shiny::renderUI({
    g <- grade_obj()
    if (is.null(g)) return(step3_evidence_ui(NULL, "impre-ev"))
    .safe(step3_evidence_impre(facts_of("Imprecision"), g = g), "impre-ev")
  })
  # The reviewer's answers, rated or not: they are what decides the domain.
  output$evidence_indirectness <- shiny::renderUI({
    .safe(step3_evidence_indir(indir_subdomains()), "indir-ev")
  })
  output$evidence_pubias <- shiny::renderUI({
    meta <- presented_ma() %||% state$ma
    if (is.null(meta)) return(step3_evidence_ui(NULL, "pubias-ev"))
    .safe(step3_evidence_pubias(
      k           = pubias_wiring$k(),
      egger       = pubias_wiring$egger(),
      unpublished = input$pubias_unpublished,
      # Below k = 10 Figure 9-1 routes to the unpublished-studies question
      # instead of the funnel test, so an empty answer is "not yet".
      reached_q4  = identical(pubias_wiring$node(), "q4") ||
        isTRUE(pubias_wiring$k() < STEP3_PUBIAS_MIN_K),
      trimfill    = pubias_wiring$trimfill(),
      meta        = meta), "pubias-ev")
  })

  # The provenance sentence, under the rule set the rating was MADE under -
  # read off the rating rather than the dropdown, so the two cannot disagree.
  # Before a rating, the dropdown's rule set is all there is.
  tech_note <- function(domain) {
    g <- grade_obj()
    rule_set <- g[["rule_set", exact = TRUE]] %||% state$rule_set %||%
      STEP3_RULE_SET_DEFAULT
    htmltools::p(pma_algorithm_source(domain, rule_set = rule_set))
  }
  domains <- c(rob = "Risk of bias", inconsistency = "Inconsistency",
               indirectness = "Indirectness", imprecision = "Imprecision",
               pubias = "Publication bias")
  for (.key in names(domains)) {
    local({
      key <- .key
      out_id <- paste0("tech_notes_", key)
      output[[out_id]] <- shiny::renderUI(tech_note(domains[[key]]))
      # In a closed <details>; cheap, and a suspended note would open on
      # the previous rule set's wording.
      shiny::outputOptions(output, out_id, suspendWhenHidden = FALSE)
    })
  }
  invisible(NULL)
}
