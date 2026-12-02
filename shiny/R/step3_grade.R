# step3_grade.R - Step 3: GRADE 5-domain assessment + Final certainty (sub-tabs)
#
# The pure helpers behind the Configuration tab (the threshold conversions, the
# pooled control-group risk, and the presentation pieces that only read their
# arguments) live in R/step3_threshold.R. The publication-bias wizard's server
# half - reactive, so it could not follow that file's no-session rule - lives
# in R/step3_pubias.R and is called from step3_server() below. The Imprecision
# tab's judgment inputs (large effect, threshold-powered OIS, the CI-ratio
# rule's settings) are mapped to grade_meta() arguments by the pure helpers in
# R/step3_imprecision.R.

# --------------------------------------------------------------------------
# Indirectness subdomains (Core GRADE Guide Fig 8-2 / indirectness_subdomains)
# --------------------------------------------------------------------------
# The four PICO questions are inputs to grade_meta(indirectness_subdomains =),
# so the UI and the server have to agree on the input ids, the subdomain
# labels pmatools expects, and the answer codes. File scope, because both
# step3_ui() and step3_server() read them.
#
# The answers are the living Core GRADE Guide's Fig 8-2 routes, one code per
# radio (R/domain_indirectness.R documents the codes). Population,
# Intervention and Comparison share one set, because they share the figure's
# similarity question; Outcome has its own five. The worst-case fold across
# the four is pmatools' (see EDU_COPY$domains$indirectness$gradient).
STEP3_INDIR_SUBDOMAINS <- c(
  Population   = "indir_population",
  Intervention = "indir_intervention",
  Comparison   = "indir_comparator",
  Outcome      = "indir_outcome"
)

STEP3_INDIR_PIC_ANSWERS <- c(
  "No differences versus the target"              = "no_difference",
  "Differences, but factors sufficiently similar" = "similar",
  "Differences; factors dissimilar"               = "dissimilar",
  "Differences; factors very dissimilar"          = "very_dissimilar"
)

STEP3_INDIR_OUTCOME_ANSWERS <- c(
  "Not a surrogate; definition and time frames similar" = "similar_definition",
  "Not a surrogate; definition or time frames differ"   = "different_definition",
  # "(reason required)": the app sends this answer only with a written reason
  # (step3_indir_outcome_effective(), R/step3_threshold.R).
  "Surrogate, very close to the patient-important outcome* (reason required)" =
    "surrogate_very_close",
  "Surrogate, close to the patient-important outcome"   = "surrogate_close",
  "Surrogate, far from the patient-important outcome"   = "surrogate_far"
)

# Every code a subdomain radio can send.
STEP3_INDIR_ANSWERS <- c(STEP3_INDIR_PIC_ANSWERS, STEP3_INDIR_OUTCOME_ANSWERS)

# What each radio ships selected: the "do not rate down" leaf reached without
# a second question.
STEP3_INDIR_DEFAULT_ANSWERS <- c(
  indir_population   = "no_difference",
  indir_intervention = "no_difference",
  indir_comparator   = "no_difference",
  indir_outcome      = "similar_definition"
)

# pmatools maps each Fig 8-2 code onto a GRADE level; mirrored here so the app
# can tell whether an overall rating restates the worst case (no rationale
# needed) or overrides it (rationale required) without a second grade_meta()
# call. test-indirectness-fold.R pins it against the package's own table.
STEP3_INDIR_ANSWER_TO_LEVEL <- c(
  no_difference        = "not_serious",
  similar              = "not_serious",
  dissimilar           = "serious",
  very_dissimilar      = "very_serious",
  similar_definition   = "not_serious",
  different_definition = "serious",
  surrogate_very_close = "not_serious",
  surrogate_close      = "serious",
  surrogate_far        = "very_serious"
)

# --------------------------------------------------------------------------
# Pure helpers of step3_server()
# --------------------------------------------------------------------------
# Lifted out of the server body without a change of text. Each reads only its
# arguments (plus vendored functions), so nothing was gained by holding them in
# a closure over input / output / session / state. The ones that DO read those
# - .rob_some_concerns_setting(), .study_covariate(), .sel_val(), .rat_val(),
# .override_or_ignore(), .step3_validate_value(), .display_args(),
# .step3_bulk_set(), .control_risk_block() - stayed where they were.

.na_null <- function(x) {
  if (is.null(x)) return(NULL)
  if (length(x) == 0) return(NULL)
  # An empty numericInput arrives as logical NA, not NA_real_, so test for
  # NA before looking at the type: is.numeric(NA) is FALSE and a type-first
  # check let empty OIS fields count as user input (W4-A gate) and reach
  # grade_meta() as NA instead of NULL.
  if (all(is.na(x))) return(NULL)
  if (is.character(x) && !any(nzchar(x))) return(NULL)
  x
}

# ----- Which (analysis, question) a stored threshold belongs to -----------
# The identity the Configuration tab's threshold reactiveVals are stamped with.
# A threshold is only meaningful on one scale AND under one clinical question,
# so both go in the key: an OR of 1.25 must not silently become an SMD
# threshold of 1.25, and a threshold of clinical importance suggested for the
# default question must not silently become somebody's non-inferiority margin.
#
# Two callers, and it is one function so they cannot disagree:
# .seed_thresholds() stamps the key it clears and reseeds for, and
# output$threshold_panel compares the stamp against the combination it is
# rendering. That comparison is what makes the render SELF-SUFFICIENT - a
# stored value whose stamp names a different question is not offered, whatever
# order the flush put the render and the clear/reseed observer in.
step3_threshold_seed_key <- function(ma_obj, question) {
  paste(class(ma_obj)[1], .sm_of(ma_obj) %||% "",
        pma_clinical_question(question), sep = "/")
}

# ----- Egger's regression: one tier, one threshold, two call sites --------
# Single tier. pmatools 0.5 removed the p < 0.01 -> "very_serious" (-2) rule
# because Core GRADE 4 never rates down two levels for publication bias. Named
# because the number is now read in three places - the comparison, the
# sentence, and the caveat above the Q3 select - and three literals is how the
# displayed threshold drifts away from the tested one.
STEP3_EGGER_ALPHA <- 0.05

# The colour-coded callout, as a plain function of an Egger result rather than
# a renderUI. Shiny binds one output to one place in the DOM, and this has to
# appear twice: under the funnel it is computed from, and beside the Q3
# question that consumes it two clicks away. `egger` is the list
# pubias_egger() builds - list(feasible =, p =, asymmetric =).
.pubias_egger_callout <- function(egger) {
  if (is.null(egger) || !isTRUE(egger$feasible)) return(NULL)
  if (is.na(egger$p)) {
    return(htmltools::p(
      class = "pma-card-subtitle", style = "font-style: italic;",
      "Egger's test could not be computed."))
  }
  judgment <- if (isTRUE(egger$asymmetric)) {
    list(text = sprintf(paste0("p = %.3f < %.2f - evidence of asymmetry. ",
                               "Auto judgment: some concerns (rate down 1)."),
                        egger$p, STEP3_EGGER_ALPHA),
         color = "#c07020")
  } else {
    list(text = sprintf(paste0("p = %.3f >= %.2f - no strong evidence of ",
                               "asymmetry. Auto judgment: no rate down."),
                        egger$p, STEP3_EGGER_ALPHA),
         color = "#208050")
  }
  htmltools::div(
    style = sprintf(
      "padding: 0.6rem 0.85rem; background: #f5f5f5; border-left: 4px solid %s; margin: 0.5rem 0;",
      judgment$color),
    # The p < 0.05 provenance caveat that used to be repeated here is now
    # stated once, at the Q3 node.
    htmltools::p(style = "margin: 0;",
      htmltools::strong("Egger's regression: "),
      judgment$text)
  )
}

.study_labels_for_grade <- function(obj) {
  studs <- as.character(obj$studlab)
  if (!length(studs)) return(character())
  if (identical(attr(obj, "pma_rare_engine"), "mmeta")) return(studs)
  if (!is.null(obj$k) && length(studs) == obj$k) return(studs)
  keep <- !is.na(obj$TE)
  if (length(keep) == length(studs)) return(studs[keep])
  studs
}

pmatools_GRADE_DOWNGRADE <- function(j) {
  # The table is the package's (vendored .grade_level_downgrade()), not a copy
  # kept in step by hand -- an app-side copy is how the app came to disagree
  # with grade_meta() about what a level costs.
  .grade_level_downgrade(j)
}

.pubias_missing_empty <- function() {
  data.frame(studlab = character(0), n = integer(0),
             results_known = character(0),
             source = character(0),
             stringsAsFactors = FALSE)
}

.outcome_set <- function(outs, primary = character(0)) {
  .new_pmatools_set(outcomes = outs, order = names(outs),
                    primary = intersect(as.character(primary), names(outs)))
}

# Binary consequence of a three-level entry, under the reviewer's chosen
# boundary. "some" and an unrated study follow `some_as`; an explicit "low"
# is always low and an explicit "high" always high. Purely a display of
# what grade_meta() will do; it changes nothing.
.rob_risk_group <- function(v, some_as = "high") {
  side <- if (identical(some_as, "high")) "High" else "Low"
  v <- tolower(trimws(as.character(v)))
  out <- rep(paste0(side, " (unrated)"), length(v))
  out[!is.na(v) & v == "low"]  <- "Low"
  out[!is.na(v) & v == "some"] <- paste0(side, " (some concerns)")
  out[!is.na(v) & v == "high"] <- "High"
  out
}

# Sub-tab navigation inside Step 3. File scope rather than local to
# step3_ui(), because step3_server() renders EVERY copy of it: each Next is
# gated on something that can flip while the tab is on screen, and a statically
# built button could not follow (see output$grade_nav_<key>).
.grade_nav <- function(back_id, back_label, next_id, next_label = "Next",
                       next_disabled = FALSE, next_title = NULL) {
  htmltools::div(
    style = paste(
      "display: flex;",
      "justify-content: space-between;",
      "margin-top: 1.5rem;"),
    shiny::actionButton(back_id, back_label,
      class = "btn btn-secondary"),
    # See pma_wizard_nav(): TRUE / NULL, never a string, never FALSE.
    shiny::actionButton(next_id, next_label,
      class = "btn btn-primary",
      title = next_title,
      disabled = if (isTRUE(next_disabled)) TRUE else NULL)
  )
}

# The Back / Next pair on each of the five domain tabs, keyed by the domain key
# of PMA_DOMAIN_LABELS. step3_ui() places uiOutput("grade_nav_<key>") and
# step3_server() renders it; the ids are the ones the existing
# observeEvent(input$grade_next_*) handlers already listen on.
STEP3_DOMAIN_NAVS <- list(
  rob = list(
    back_id = "grade_back_rob",    back_label = "Back: Configuration",
    next_id = "grade_next_rob",    next_label = "Next: Inconsistency"),
  inconsistency = list(
    back_id = "grade_back_incon",  back_label = "Back: Risk of Bias",
    next_id = "grade_next_incon",  next_label = "Next: Indirectness"),
  indirectness = list(
    back_id = "grade_back_indir",  back_label = "Back: Inconsistency",
    next_id = "grade_next_indir",  next_label = "Next: Imprecision"),
  imprecision = list(
    back_id = "grade_back_impre",  back_label = "Back: Indirectness",
    next_id = "grade_next_impre",  next_label = "Next: Publication bias"),
  pubias = list(
    back_id = "grade_back_pubias", back_label = "Back: Imprecision",
    next_id = "grade_next_pubias", next_label = "Next: Final certainty")
)

# Why the Next is dead, on the button itself: the checkbox that revives it is
# one screen up, and a greyed button with no explanation reads as a bug.
STEP3_CONFIRM_GATE_TITLE <-
  "Tick 'I have reviewed this domain' to continue"

# How long the auto-save waits after the last change before banking the
# outcome. Long enough that typing a rationale is one write rather than one
# per keystroke, short enough that the reviewer never leaves the tab ahead of
# it (shiny/SPEC.md 3.4.14).
STEP3_AUTOSAVE_DEBOUNCE_MS <- 750L

step3_ui <- function(state = NULL) {
  s <- EDU_COPY$steps$step3

  # app.R's step_body renderUI rebuilds this whole body on every step change,
  # and a freshly built widget pushes its declared default back to the server.
  # Everything else on this step is outcome-scoped and is meant to be cleared
  # that way; rob_some_concerns is not. It is a review-wide convention that
  # persists across outcomes, so a hard-coded selected = "low" would silently
  # undo a reviewer's "high" on every 3 -> 2 -> 3 round trip. Seeding from the
  # mirrored state is the same trick step2_ui() uses for the outcome fields.
  rob_some_concerns_default <- "low"
  if (!is.null(state)) {
    v <- shiny::isolate(state$rob_some_concerns)
    if (!is.null(v) && length(v) == 1L && v %in% c("low", "high")) {
      rob_some_concerns_default <- v
    }
  }
  # The rule set is review-wide too (R/step3_threshold.R), and seeded from its
  # mirror for the same reason.
  rule_set_default <- step3_rule_set_value(
    if (!is.null(state)) shiny::isolate(state$rule_set) else NULL)

  # The `.domain_header()` closure that opened each domain tab is
  # step3_verdict_card() in R/step3_verdict.R now: the same <h4> and the same
  # badge / chip outputs, plus the reason, Auto / Manual and reviewed state.

  # House rule for all five domain tabs (R/step3_domain_page.R): the
  # questions the reviewer answers (section 3) come before the decision
  # flowchart (section 4), so the task is never below the reasoning.
  .override_details <- function(..., title = "Override final judgment") {
    htmltools::tags$details(
      htmltools::tags$summary(title),
      htmltools::div(...)
    )
  }
  # Rationale textarea shown only while the paired override select has a
  # non-empty value. A written rationale is mandatory for manual overrides
  # (pmatools v0.4.0 breaking change; Core GRADE transparency principle).
  .override_rationale <- function(select_id, rationale_id) {
    shiny::conditionalPanel(
      sprintf("(input['%s'] || '') != ''", select_id),
      shiny::textAreaInput(
        rationale_id,
        "Rationale (required for override)",
        rows = 2, width = "100%",
        placeholder = "State why the automated assessment was replaced."
      )
    )
  }
  # Title of a gated tab: the label, plus the slot its progress marker is
  # painted into. tabsetPanel accepts a tag list as a title, but tabPanel then
  # has no string to derive its value from, so every gated tab states its
  # `value` explicitly - it is what updateTabsetPanel() and grade_tab_sequence
  # match on, and what PMA_DOMAIN_LABELS maps a domain key to.
  .tab_title <- function(key) {
    htmltools::tagList(
      PMA_DOMAIN_LABELS[[key]],
      shiny::uiOutput(paste0("grade_tab_mark_", key), inline = TRUE)
    )
  }

  # Title of one of the three publication-bias REFERENCE tabs: the label plus
  # the slot its status dot is painted into. Same tagList-title mechanics as
  # .tab_title() above, and the same consequence - tabPanel can no longer
  # derive a `value` from a string title, so every one of these states its
  # own. Nothing matches on those values today; they are stated so that the
  # day something does, it does not match a Bootstrap-generated id.
  .plot_tab_title <- function(label, dot_id) {
    htmltools::tagList(
      label,
      shiny::uiOutput(dot_id, inline = TRUE)
    )
  }

  # The explicit per-domain confirmation checkbox used to be a closure here,
  # under the local name `.confirm_checkbox`. It is pma_confirm_checkbox() in
  # R/ui_helpers.R now: .responder_block() in R/step3_threshold.R renders the
  # Configuration tab's OTHER gating confirmation and could not reach a
  # closure, so that one shipped as a bare checkboxInput() and did not read as
  # a required click at all. Do not reintroduce a local copy.

  htmltools::tagList(
    # Highlights the branch each domain judgment took in its flowchart (see
    # pma_flowchart() and www/flowchart.js). Loaded as part of the
    # Step 3 body, exactly as R/step2_ma.R loads required-fields.js, so it
    # re-executes on every renderUI rebuild of that body -- which is what
    # repaints the highlight after the DOM is thrown away.
    htmltools::tags$script(src = "flowchart.js"),
    # Row clicks on the certainty summary panel, and the open state of each
    # domain page's remembered <details> across a rebuild of this body. Same
    # load-with-the-body shape as flowchart.js.
    htmltools::tags$script(src = "step3-ui.js"),
    # The domain page template's stylesheet and the glossary popovers.
    pma_domain_page_dependency(),

    # One delegated handler for every per-study level dropdown on this step
    # (Risk of Bias and Indirectness). Registered here rather than beside each
    # table so a re-rendered DT needs no re-binding and no change is reported
    # twice.
    pma_study_level_script(),

    pma_step_header(s$title),

    # Which studies the numbers on this step came from. Renders nothing when
    # the analysis rests on all studies, and the bare uiOutput wrapper is
    # unstyled, so the "all studies" case adds no box and no whitespace.
    # (A sticky "FINAL CERTAINTY" bar used to sit above this one; it was
    # removed because the Final certainty tab states the same thing properly.
    # Its successor is the certainty summary panel below, which is a
    # navigation aid over all five domains rather than a second statement of
    # the final rating.)
    shiny::uiOutput("analysis_set_indicator"),

    # The live certainty summary (R/step3_summary_panel.R): a right-hand
    # column from 1200px, a sticky bar above the card below that. First in
    # the DOM so the narrow layout needs no reordering.
    htmltools::div(class = "pma-step3-layout",
    step3_summary_panel(),
    htmltools::div(class = "pma-step3-main",
    pma_card(
      title = htmltools::tagList(
        "Certainty assessment (Core GRADE series)",
        # How much of the assessment is done, beside its name. The same count
        # is on the stepper, where it is visible from the other three steps.
        shiny::uiOutput("grade_progress_badge", inline = TRUE)
      ),
      shiny::tabsetPanel(
        id = "grade_tabs",

        # --- Configuration (cross-cutting; everything the five domains
        #     depend on is established and confirmed here, in the order a
        #     reviewer needs to decide it: control-group risk, then the
        #     threshold, then how the effect is presented) ---
        # The 115-word `EDU_COPY$config_tab$intro` that opened this tab is
        # gone. Every boxed section below states its own purpose beside the
        # control it belongs to, which is where a reviewer reads it.
        shiny::tabPanel(.tab_title("threshold"), value = "Configuration",
          htmltools::h4("Configuration",
                        style = "margin: 0 0 0.5rem; font-size: 1.1rem;"),
          shiny::uiOutput("threshold_panel"),
          # How event rates are DISPLAYED, for the whole app. It used to be a
          # numericInput on the Final certainty tab, three screens away from
          # the control-group risk and the absolute threshold it relabels.
          shiny::uiOutput("per_panel"),
          # The risk-of-bias conventions used to be a boxed section here. Both
          # have gone: `rob_inf_threshold` is deleted outright (the package
          # default `PMA_ROB_INFLATION_THRESHOLD`, 0.20 since 0.5.1, applies
          # unconditionally), and `rob_some_concerns`
          # moved to the Risk of Bias tab, next to the verdict it produces.
          # Its SCOPE is unchanged - still one review-wide setting that
          # persists across outcomes - only the point of edit moved.
          #
          # Which rules rate the evidence (pmatools 0.8): the Core GRADE Guide
          # or the 0.5.x BMJ 2025 rules. Static rather than inside
          # threshold_panel, which is rebuilt per outcome; this is set once
          # for the review.
          step3_rule_set_block(rule_set_default),
          shiny::uiOutput("config_status"),
          pma_confirm_checkbox("threshold_confirm",
            paste0("I have reviewed and confirm this configuration ",
                   "(required before export; the default values are fine ",
                   "if you agree with them)")),
          # Unlike every other sub-tab, this Next IS gated. The threshold
          # drives Risk of Bias, Inconsistency and Imprecision, so it has to
          # be settled before the reviewer works through them; letting them
          # walk the domains against a provisional threshold would mean
          # re-doing the work. Rendered as its own output so the gate can
          # flip without rebuilding the tab. See also output$grade_nav_final.
          shiny::uiOutput("grade_nav_config")
        ),

        # ----- The five domain tabs -----------------------------------------
        # One page template for all five (R/step3_domain_page.R): verdict
        # card, mini table of contents, then 1 The question, 2 The evidence
        # at a glance, 3 Your answers and the flowchart, 4 Decision, and a
        # collapsed Technical notes block last. Section 3 pairs one question
        # card per flowchart node (step3_node_card() / step3_derived_card(),
        # R/step3_node_cards.R) with the chart, open beside them
        # (step3_answers_pair()). Every input and output id is the one the tab
        # had before; only where it sits moved. The confirmation is a direct
        # child of section 4, never inside a <details>.
        #
        # The forest and funnel images sit in closed, remembered <details>
        # (step3_collapsible()): their imageOutputs keep Shiny's default
        # suspendWhenHidden, which is what gives a plot its real width when
        # opened (www/step3-ui.js sends Shiny the `shown` it needs). Nothing
        # the rating depends on is an image.

        # --- Risk of Bias ---
        shiny::tabPanel(.tab_title("rob"), value = "Risk of Bias",
          step3_domain_page("rob",
            verdict = htmltools::tagList(
              step3_verdict_card("rob", "rob_badge", "rob_chip"),
              shiny::uiOutput("analysis_set_banner_rob")),
            evidence = htmltools::tagList(
              shiny::uiOutput("evidence_rob"),
              shiny::uiOutput("threshold_block_rob")),
            answers = step3_answers_pair(
              fig = "rob",
              # Review-wide, and edited here because this is the tab where it
              # decides something: which side of the binary split each study
              # falls on. It persists across outcomes. A setting, not a node
              # of the chart, so it sits under Settings and notes.
              settings = htmltools::tagList(
              step3_setting_card("Studies rated 'some concerns'",
                shiny::radioButtons("rob_some_concerns",
                  "Where do studies rated 'some concerns' belong?",
                  choices = c(
                    "Some concerns count as low risk of bias (default)"  = "low",
                    "Some concerns count as high risk of bias"           = "high"),
                  selected = rob_some_concerns_default, inline = TRUE),
                htmltools::p(class = "pma-card-subtitle",
                  paste0("Sets which side of the low / high split these ",
                         "studies, and unrated ones, fall on. Applies to every ",
                         "outcome.")),
                htmltools::tags$details(
                  class = "pma-edit-details",
                  htmltools::tags$summary(
                    class = "pma-edit-summary",
                    htmltools::HTML(
                      "&#9998;&nbsp; <strong>Edit per-study Risk of Bias</strong> ",
                      "<span class='pma-edit-hint'>(click to expand &middot; ",
                      "manually override each study or apply bulk presets)</span>"
                    )
                  ),
                  htmltools::div(
                    class = "pma-edit-body",
                    htmltools::p(class = "pma-card-subtitle",
                                 "Pick one of Cochrane RoB 2's three judgments per ",
                                 "study, or set them all at once. Synced with ",
                                 "Step 1."),
                    htmltools::div(
                      style = "display: flex; gap: 0.5rem; flex-wrap: wrap; margin-bottom: 0.5rem;",
                      shiny::actionButton("step3_rob_set_low",  "Set all to Low risk of bias",
                                          class = "btn-sm"),
                      shiny::actionButton("step3_rob_set_some", "Set all to Some concerns",
                                          class = "btn-sm"),
                      shiny::actionButton("step3_rob_set_high", "Set all to High risk of bias",
                                          class = "btn-sm"),
                      shiny::actionButton("step3_rob_clear",    "Clear all",
                                          class = "btn-sm")
                    ),
                    DT::DTOutput("step3_rob_editor")
                  )
                )),
              # Shared by both node panels: it lives here, and
              # www/flowchart-panels.js moves it into whichever of the two
              # panels is open (data-pma-slot), and back on close. One
              # element, one input id, bound throughout.
              step3_movable("rob-rationale",
                shiny::conditionalPanel(
                  paste0("(input['rob_dominated_answer'] || 'auto') != 'auto' || ",
                         "(input['rob_substantial_answer'] || 'auto') != 'auto'"),
                  shiny::textAreaInput(
                    "rob_flowchart_rationale",
                    "Rationale (required for a manual answer)",
                    rows = 2, width = "100%",
                    placeholder = paste0("State why the computed answer was ",
                                         "replaced."))))),
              # The reviewer's own answers to Fig 7-2's two decision nodes
              # (pmatools 0.12.0), one panel per node, between them the
              # computed box the chart draws. Auto sends nothing and the
              # computed answer stands; Yes / No replace it at that node, and
              # the shared rationale is required. Static widgets, never
              # updated from the server.
              answers = htmltools::tagList(
              step3_node_card("pma-rob-node-dominance",
                shiny::radioButtons("rob_dominated_answer",
                  "Is the evidence dominated by high risk of bias studies?",
                  choiceNames  = PMA_ROB_NODE_CHOICE_NAMES,
                  choiceValues = PMA_ROB_NODE_CHOICE_VALUES,
                  selected = "auto", inline = TRUE),
                shiny::uiOutput("rob_dominated_computed"),
                step3_rob_auto_note(),
                step3_slot("rob-rationale")),
              step3_derived_card("pma-rob-node-appreciable"),
              step3_node_card("pma-rob-node-magnitude",
                shiny::radioButtons("rob_substantial_answer",
                  paste0("Are there substantial differences in estimate of ",
                         "effect between high and low risk of bias studies?"),
                  choiceNames  = PMA_ROB_NODE_CHOICE_NAMES,
                  choiceValues = PMA_ROB_NODE_CHOICE_VALUES,
                  selected = "auto", inline = TRUE),
                shiny::uiOutput("rob_substantial_computed"),
                step3_rob_auto_note(),
                step3_slot("rob-rationale"))),
              chart = shiny::uiOutput("rob_flowchart"),
              # Two strata, not four: the plot draws the same low/high fold
              # the algorithm analysed (plot_forest_rob(some_concerns_as = )).
              after = step3_collapsible("more_rob_forest",
                "Show the forest plot stratified by risk of bias (as analysed)",
                htmltools::div(class = "pma-forest-image",
                  shinycssloaders::withSpinner(
                    shiny::imageOutput("rob_forest", height = "auto"),
                    type = 4, color = "#0f172a", size = 0.6,
                    proxy.height = "320px")),
                shiny::uiOutput("rob_forest_table"),
                pma_forest_display_panel("rob"))),
            decision = htmltools::tagList(
              step3_collapsible("facts_rob", EDU_COPY$domain_page$facts_summary,
                shiny::uiOutput("rob_evaluation")),
              step3_decision_tail(
                .override_details(
                  shiny::selectInput("rob_override", NULL,
                    choices = pma_judgment_choices()),
                  .override_rationale("rob_override", "rob_override_rationale")
                ),
                pma_confirm_checkbox("rob_confirm_na"))),
            tech = htmltools::tagList(
              pma_domain_reference(EDU_COPY$domains$rob),
              shiny::uiOutput("tech_notes_rob"),
              htmltools::p(EDU_COPY$domain_page$tech_notes$rob_some_concerns)),
            nav = shiny::uiOutput("grade_nav_rob"))
        ),

        # --- Inconsistency ---
        # Core GRADE 3's Steps 1 and 2 are DERIVED (the I-squared surrogate
        # and the zone tally, both reported in sections 2 and 4). Step 3 is
        # not auto-detectable (subgroup credibility; Core GRADE 3 points at
        # ICEMAN), so it is asked - but only when the automated path landed
        # on the opposite-sides branch where it decides anything.
        # suspendWhenHidden = FALSE on the flag, or the panel never appears.
        shiny::tabPanel(.tab_title("inconsistency"), value = "Inconsistency",
          step3_domain_page("inconsistency",
            verdict = step3_verdict_card("inconsistency", "incon_badge",
                                         "incon_chip"),
            evidence = htmltools::tagList(
              shiny::uiOutput("evidence_inconsistency"),
              shiny::uiOutput("threshold_block_inco")),
            answers = step3_answers_pair(fig = "incon",
              answers = htmltools::tagList(
              # Steps 1 and 2 are the package's (the I-squared surrogate and
              # the zone tally): read-only cards with their numbers.
              step3_derived_card("pma-incon-node-step1"),
              step3_derived_card("pma-incon-node-step2"),
              # Step 3's radio is still offered only on the route that asks
              # it (opposite sides of the threshold), as before; off that
              # route the card says why there is nothing to answer.
              step3_node_card("pma-incon-node-step3",
                shiny::conditionalPanel(
                  "output.incon_subgroup_relevant === true",
                  htmltools::p(class = "pma-card-subtitle",
                    paste0("Study estimates fall on both sides of the ",
                           "threshold. Does a credible subgroup explain ",
                           "that?")),
                  shiny::radioButtons("subgroup_explained",
                    "Explained by a credible subgroup analysis?",
                    choices = c("Yes" = "yes", "No" = "no"),
                    selected = character(0))),
                shiny::conditionalPanel(
                  "output.incon_subgroup_relevant !== true",
                  # Worded by step3_incon_answers_intro(): "answered from the
                  # data" only once a rating against a threshold exists.
                  shiny::uiOutput("incon_answers_intro")))),
              chart = shiny::uiOutput("incon_flowchart"),
              # Open by default: the forest plot IS this domain's evidence,
              # and the copy above sends the reviewer to it.
              after = step3_collapsible("more_incon_forest", "The forest plot",
                open = TRUE,
                htmltools::div(class = "pma-forest-image",
                  shinycssloaders::withSpinner(
                    shiny::imageOutput("incon_forest", height = "auto"),
                    type = 4, color = "#0f172a", size = 0.6,
                    proxy.height = "320px")),
                shiny::uiOutput("incon_forest_xlim_note"),
                pma_forest_display_panel("incon"))),
            decision = htmltools::tagList(
              step3_collapsible("facts_inconsistency",
                EDU_COPY$domain_page$facts_summary,
                shiny::uiOutput("incon_evaluation")),
              step3_decision_tail(
                .override_details(
                  shiny::selectInput("incon_override", NULL,
                    choices = pma_judgment_choices()),
                  .override_rationale("incon_override",
                                      "incon_override_rationale")
                ),
                pma_confirm_checkbox("incon_confirm_na"))),
            tech = htmltools::tagList(
              pma_domain_reference(EDU_COPY$domains$inconsistency),
              shiny::uiOutput("tech_notes_inconsistency")),
            nav = shiny::uiOutput("grade_nav_inconsistency"))
        ),

        # --- Indirectness ---
        # The four Fig 8-2 branches are every one PRESELECTED to their "do
        # not rate down" answer (STEP3_INDIR_DEFAULT_ANSWERS), so the default
        # is on screen rather than in the code; the confirmation checkbox is
        # the whole gate. The overall rating radio is this domain's override
        # and sits in Decision; its rationale gate compares the rating with
        # the fold (step3_indir_rationale_required(), read through
        # output$indir_override_active).
        shiny::tabPanel(.tab_title("indirectness"), value = "Indirectness",
          step3_domain_page("indirectness",
            verdict = step3_verdict_card("indirectness", "indir_badge",
                                         "indir_chip"),
            evidence = shiny::uiOutput("evidence_indirectness"),
            # Fig 8-2 has eight decision nodes and the page four radios: each
            # P / I / C radio answers its element's node ("No differences"
            # is that node's No; the other three are its Yes) AND, through
            # its three "Differences..." answers, the shared similarity node;
            # the Outcome radio answers the surrogate node and, through its
            # wording, the pathway or definition node. Those three nodes and
            # the start box get read-only cards whose answer is read off the
            # lit chart (R/step3_node_cards.R).
            answers = step3_answers_pair(fig = "indirect",
              before = htmltools::p(class = "pma-dp-intro",
                paste0("Compare the question of interest with the PICO of ",
                       "the studies, element by element. ",
                       EDU_COPY$domains$indirectness$similarity)),
              answers = htmltools::tagList(
              step3_derived_card("pma-indirect-node-root"),
              step3_node_card("pma-indirect-node-population",
                shiny::radioButtons("indir_population",
                  paste0("Differences in age, condition or disease, or in the ",
                         "population over time, versus the target?"),
                  choices = STEP3_INDIR_PIC_ANSWERS,
                  selected = STEP3_INDIR_DEFAULT_ANSWERS[["indir_population"]],
                  inline = TRUE),
                htmltools::p(class = "pma-card-subtitle",
                             EDU_COPY$domains$indirectness$population),
                examples = step3_indir_examples_details("population")),
              step3_node_card("pma-indirect-node-intervention",
                shiny::radioButtons("indir_intervention",
                  paste0("Differences in dose, duration, route or operator ",
                         "skill, or non-adherence, switching or changing ",
                         "technology, versus the target?"),
                  choices = STEP3_INDIR_PIC_ANSWERS,
                  selected = STEP3_INDIR_DEFAULT_ANSWERS[["indir_intervention"]],
                  inline = TRUE),
                examples = step3_indir_examples_details("intervention")),
              step3_node_card("pma-indirect-node-comparison",
                shiny::radioButtons("indir_comparator",
                  paste0("Differences in dose, duration, route or quality of ",
                         "administration, versus the target?"),
                  choices = STEP3_INDIR_PIC_ANSWERS,
                  selected = STEP3_INDIR_DEFAULT_ANSWERS[["indir_comparator"]],
                  inline = TRUE),
                examples = step3_indir_examples_details("comparison")),
              step3_derived_card("pma-indirect-node-similarity"),
              step3_node_card("pma-indirect-node-surrogate",
                shiny::radioButtons("indir_outcome",
                  paste0("Is it a surrogate of the outcome of interest? If ",
                         "not, are its definition and time frames similar to ",
                         "the target?"),
                  choices = STEP3_INDIR_OUTCOME_ANSWERS,
                  selected = STEP3_INDIR_DEFAULT_ANSWERS[["indir_outcome"]],
                  inline = TRUE),
                # "Very close" is taken only with a reason. Until one is
                # written the server sends "surrogate_close" and the note
                # says so (step3_indir_outcome_effective()).
                shiny::conditionalPanel(
                  "input.indir_outcome == 'surrogate_very_close'",
                  shiny::textAreaInput(
                    "indir_outcome_rationale",
                    EDU_COPY$domains$indirectness$very_close_reason_label,
                    rows = 2, width = "100%",
                    placeholder =
                      EDU_COPY$domains$indirectness$very_close_reason_placeholder),
                  shiny::uiOutput("indir_outcome_fallback_note")
                ),
                htmltools::p(class = "pma-card-subtitle",
                             EDU_COPY$domains$indirectness$surrogate),
                examples = step3_indir_examples_details("outcome")),
              step3_derived_card("pma-indirect-node-pathway"),
              step3_derived_card("pma-indirect-node-definition")),
              chart = shiny::uiOutput("indir_flowchart"),
              after = step3_collapsible("more_indir_forest",
                "Per-study notes and the stratified forest plot (optional)",
                # data-pma-persist: www/step3-ui.js fires `shown` when it
                # opens, so the editor table renders inside a nested block.
                htmltools::tags$details(
                  class = "pma-edit-details",
                  `data-pma-persist` = "edit_indir_studies",
                  htmltools::tags$summary(
                    class = "pma-edit-summary",
                    htmltools::HTML(
                      "&#9998;&nbsp; <strong>Edit per-study Indirectness</strong> ",
                      "<span class='pma-edit-hint'>(optional notes; they label ",
                      "the stratified forest plot only)</span>"
                    )
                  ),
                  htmltools::div(
                    class = "pma-edit-body",
                    htmltools::p(class = "pma-card-subtitle",
                                 "Pick a per-study indirectness level, or set ",
                                 "them all at once. They label the forest plot ",
                                 "only. Synced with Step 1."),
                    htmltools::div(
                      style = "display: flex; gap: 0.5rem; flex-wrap: wrap; margin-bottom: 0.5rem;",
                      shiny::actionButton("step3_indir_set_low",  "Set all to Low",  class = "btn-sm"),
                      shiny::actionButton("step3_indir_set_some", "Set all to Some", class = "btn-sm"),
                      shiny::actionButton("step3_indir_set_high", "Set all to High", class = "btn-sm"),
                      shiny::actionButton("step3_indir_clear",    "Clear all",       class = "btn-sm")
                    ),
                    DT::DTOutput("step3_indir_editor")
                  )
                ),
                shiny::uiOutput("indir_forest_image_block"),
                pma_forest_display_panel("indir"))),
            decision = htmltools::tagList(
              # The visible heading names the radio group for screen readers
              # through a visually hidden label of the same words; the
              # heading itself is hidden from them so it is not read twice.
              htmltools::h6(class = "pma-dp-subhead", `aria-hidden` = "true",
                            "Overall indirectness rating"),
              htmltools::p(class = "pma-card-subtitle",
                paste0("Preselected to the worst of the four answers, which ",
                       "is what the domain is rated on. Move it only to ",
                       "depart from that; a departure needs a reason.")),
              shiny::radioButtons("indirectness",
                htmltools::span(class = "pma-visually-hidden",
                                "Overall indirectness rating"),
                choices = pma_judgment_choices(include_blank = FALSE),
                selected = STEP3_INDIR_DEFAULT_LEVEL, inline = TRUE),
              # Which of the two is actually rating the domain.
              shiny::uiOutput("indir_override_note"),
              step3_decision_tail(
                shiny::conditionalPanel(
                  "output.indir_override_active === true",
                  shiny::textAreaInput(
                    "indir_rationale",
                    paste0("Rationale (required whenever this rating differs ",
                           "from the automatic judgment)"),
                    rows = 2, width = "100%",
                    placeholder = paste0(
                      "State which element (population / intervention / ",
                      "comparison / outcome) drives the rating and why it ",
                      "outweighs the worst-case fold.")
                  )
                ),
                pma_confirm_checkbox("indir_confirm_na"))),
            # The subdomain table is the exact record of what was sent to
            # grade_meta(); its footer carries the package's own
            # implementation caveats, so it lives here rather than in the
            # main flow, where section 2 shows the same four answers.
            tech = htmltools::tagList(
              pma_domain_reference(EDU_COPY$domains$indirectness),
              shiny::uiOutput("tech_notes_indirectness"),
              htmltools::p(EDU_COPY$domains$indirectness$gradient),
              htmltools::p(EDU_COPY$domain_page$tech_notes$indir_strata),
              shiny::uiOutput("indir_subdomain_table")),
            nav = shiny::uiOutput("grade_nav_indirectness"))
        ),

        # --- Imprecision ---
        shiny::tabPanel(.tab_title("imprecision"), value = "Imprecision",
          step3_domain_page("imprecision",
            verdict = step3_verdict_card("imprecision", "impre_badge",
                                         "impre_chip"),
            evidence = htmltools::tagList(
              shiny::uiOutput("evidence_imprecision"),
              shiny::uiOutput("threshold_block_impre"),
              # Rare events only, and NULL otherwise: the suite Step 2 fitted
              # is asked Core GRADE 2's own question, one answer per method.
              # It reports; it rates nothing (shiny/SPEC.md 3.4.14).
              shiny::uiOutput("impre_rare_sensitivity")),
            answers = step3_answers_pair(
              answers = htmltools::tagList(
              # Fig 4's first two nodes are read off the confidence interval.
              step3_derived_card("pma-impre-node-crosses"),
              step3_derived_card("pma-impre-node-both"),
              # Core GRADE 2 Fig 4's "large effect?" node (pmatools 0.11.0),
              # mapped by step3_large_effect_args() (R/step3_imprecision.R).
              step3_node_card("pma-impre-node-large",
                shiny::radioButtons("large_effect",
                  "Is the effect implausibly large for the evidence behind it?",
                  choices = STEP3_LARGE_EFFECT_CHOICES, selected = "auto",
                  inline = TRUE),
                htmltools::p(class = "pma-card-subtitle",
                  paste0("Asked only when the CI does not cross the threshold. ",
                         "Automatic reads a relative risk reduction above 30% ",
                         "(or d of 0.8 or more) as large.")),
                shiny::conditionalPanel(
                  "(input.large_effect || 'auto') != 'auto'",
                  shiny::textAreaInput("large_effect_rationale",
                    "Reason for this judgment (required)",
                    rows = 2, width = "100%",
                    placeholder = paste0("For example, a mechanism that makes ",
                                         "the effect credible, or a sample ",
                                         "that is not limited.")),
                  shiny::uiOutput("large_effect_rationale_msg")
                )),
              step3_node_card("pma-impre-node-ois",
                htmltools::p(class = "pma-card-subtitle",
                  paste0("The OIS target follows Core GRADE 2 by default; ",
                         "change it only if your protocol sets a different ",
                         "one, under Settings and notes below the chart.")))),
              chart = shiny::uiOutput("impre_flowchart"),
              fig = "impre",
              # A setting, not a node: it moves the OIS node's target. The
              # summary carries a marker when any setting inside departs
              # from its default (step3_ois_settings_changed()), so a
              # loaded session cannot rate on a value out of sight.
              settings = step3_collapsible("more_impre_ois",
                  htmltools::tagList("Adjust the OIS target",
                    shiny::uiOutput("impre_ois_changed", inline = TRUE)),
                  shiny::conditionalPanel(
                    "input.outcome_type == 'binary'",
                    shiny::uiOutput("ois_p0_ui"),
                    # Core GRADE 2 parameterises the BINARY OIS by a modest
                    # relative risk reduction and names two values; the
                    # threshold itself is the third (pmatools 0.11.0).
                    shiny::radioButtons("ois_rrr",
                      paste0("Modest relative risk reduction the OIS is ",
                             "powered to detect (Core GRADE 2 names 20% and ",
                             "25%)"),
                      choices = c("20 percent (default)" = "0.20",
                                  "25 percent"           = "0.25",
                                  "Match the threshold"  = PMA_OIS_RRR_FROM_THRESHOLD),
                      selected = "0.20", inline = TRUE),
                    shiny::uiOutput("ois_rrr_equiv"),
                    # The CI-ratio rule's two settings; the rule-set default
                    # choice sends nothing so the 0.5.x rule set keeps its own.
                    htmltools::tags$details(
                      htmltools::tags$summary("CI-ratio rule (advanced)"),
                      shiny::radioButtons("ci_ratio_shortcut",
                        "When to consult the CI-ratio rule",
                        choices = STEP3_CI_RATIO_SHORTCUT_CHOICES,
                        selected = STEP3_RULE_SET_DEFAULT_CHOICE),
                      shiny::radioButtons("ci_ratio_scale",
                        "Which ratio, for an odds ratio fit",
                        choices = STEP3_CI_RATIO_SCALE_CHOICES,
                        selected = STEP3_RULE_SET_DEFAULT_CHOICE),
                      shiny::uiOutput("ci_ratio_settings_line")
                    )
                  ),
                  shiny::conditionalPanel(
                    "input.outcome_type == 'continuous'",
                    shiny::uiOutput("ois_sd_ui"),
                    htmltools::p(class = "pma-card-subtitle",
                      paste0("Core GRADE 2 points the continuous OIS at the ",
                             "threshold rather than a relative risk ",
                             "reduction, so none is asked for."))
                  ),
                  shiny::numericInput("ois_events_override",
                    "Override OIS - target events (binary)",
                    value = NA, min = 0, step = 1),
                  shiny::numericInput("ois_n_override",
                    "Override OIS - target N (continuous)",
                    value = NA, min = 0, step = 1),
                  htmltools::p(class = "pma-card-subtitle",
                    paste0("Either override replaces the calculated OIS. The ",
                           "events override also switches the comparison from ",
                           "participants to events."))
                )),
            decision = htmltools::tagList(
              step3_collapsible("facts_imprecision",
                EDU_COPY$domain_page$facts_summary,
                shiny::uiOutput("impre_evaluation")),
              step3_decision_tail(
                .override_details(
                  # Figure 4's second two-level condition is the one judgment
                  # the algorithm cannot make.
                  htmltools::p(class = "pma-card-subtitle",
                    paste0("Rate down two levels when the plain language ",
                           "summary warrants 'may' rather than 'likely'.")),
                  shiny::selectInput("impre_override", NULL,
                    choices = pma_judgment_choices()),
                  .override_rationale("impre_override",
                                      "impre_override_rationale")
                ),
                pma_confirm_checkbox("impre_confirm_na"))),
            tech = htmltools::tagList(
              pma_domain_reference(EDU_COPY$domains$imprecision),
              shiny::uiOutput("tech_notes_imprecision"),
              htmltools::p(EDU_COPY$domain_page$tech_notes$large_effect),
              htmltools::p(EDU_COPY$domain_page$tech_notes$ci_ratio)),
            nav = shiny::uiOutput("grade_nav_imprecision"))
        ),

        # --- Publication bias ---
        # Figure 9-1 as a wizard: output$pubias_wizard renders exactly the
        # current node, DERIVED from the answers by step3_pubias_node()
        # (R/step3_threshold.R), mirroring assess_pubias()'s short-circuit
        # order, as one card per Fig 9-1 node; an answered card offers a
        # Change link that re-opens it. The chart, lit as the answers arrive,
        # sits beside the cards in section 3.
        #
        # The reference plots tabset is declared STATICALLY: imageOutput and
        # DT::DTOutput do not re-bind cleanly inside a container a renderUI
        # replaces. The three imageOutputs keep Shiny's default
        # suspendWhenHidden (a plot first drawn while hidden reads a width of
        # 0); pubias_missing_editor keeps its suspendWhenHidden = FALSE for
        # the cell-edit round trip.
        shiny::tabPanel(.tab_title("pubias"), value = "Publication bias",
          step3_domain_page("pubias",
            verdict = step3_verdict_card("pubias", "pubias_badge",
                                         "pubias_chip"),
            evidence = shiny::uiOutput("evidence_pubias"),
            # The wizard renders one card per Fig 9-1 node (R/step3_pubias.R):
            # the node it stands on with its question, the answered ones
            # with a Change link, the computed ones read-only.
            answers = step3_answers_pair(fig = "pubias",
              answers = shiny::uiOutput("pubias_wizard"),
              chart = shiny::uiOutput("pubias_flowchart"),
              after = step3_collapsible("more_pubias_plots",
                "Show the funnel, trim-and-fill and missing-results plots",
                shiny::tabsetPanel(
                  id = "pubias_plots", type = "tabs",

                  shiny::tabPanel(
                    .plot_tab_title("Funnel", "pubias_dot_funnel"),
                    value = "Funnel",
                    shinycssloaders::withSpinner(
                      shiny::imageOutput("pubias_funnel", height = "auto"),
                      type = 4, color = "#0f172a", size = 0.6,
                      proxy.height = "320px"),
                    pma_funnel_display_panel("funnel_pub"),
                    shiny::uiOutput("pubias_egger_result")
                  ),

                  shiny::tabPanel(
                    .plot_tab_title("Trim-and-fill", "pubias_dot_trimfill"),
                    value = "Trim-and-fill",
                    htmltools::p(class = "pma-card-subtitle",
                      "How the pooled estimate would shift if the imputed ",
                      "studies existed. Reference only."),
                    shinycssloaders::withSpinner(
                      shiny::imageOutput("pubias_trimfill_funnel", height = "auto"),
                      type = 4, color = "#0f172a", size = 0.6,
                      proxy.height = "320px"),
                    pma_funnel_display_panel("funnel_trim", include_egger = FALSE),
                    shiny::uiOutput("pubias_trimfill_summary")
                  ),

                  shiny::tabPanel(
                    .plot_tab_title("Missing results (RoB-ME)",
                                    "pubias_dot_missing"),
                    value = "Missing results (RoB-ME)",
                    htmltools::p(class = "pma-card-subtitle",
                      "Studies with no extractable estimate arrive ",
                      "automatically; add trials that exist but were never ",
                      "loaded. Act on it through the override in Decision. ",
                      "After RoB-ME (Page MJ, et al. BMJ. 2023)."),
                    htmltools::div(
                      style = "display: flex; gap: 0.5rem; margin-bottom: 0.5rem;",
                      shiny::actionButton("pubias_missing_add",
                                          "+ Add missing trial", class = "btn-sm")
                    ),
                    htmltools::p(class = "pma-card-subtitle",
                      "Click any cell to edit; Results known suggests RoB-ME ",
                      "labels and accepts free text. Auto-classified rows ",
                      "cannot be removed."),
                    # Datalist powering the in-cell autocomplete for
                    # results_known.
                    htmltools::tags$datalist(id = "pubias_rk_datalist",
                      htmltools::tags$option(value = "Reported but data not extractable"),
                      htmltools::tags$option(value = "Not measured"),
                      htmltools::tags$option(value = "Measured but not reported (suspect P > 0.05)"),
                      htmltools::tags$option(value = "Measured but not reported (suspect P < 0.05)"),
                      htmltools::tags$option(
                        value = "Measured but not reported (in the opposite direction)")
                    ),
                    # When DT injects an <input type="text"> on cell edit for
                    # the results_known column (index 2 of the visible
                    # columns), give it a `list` attribute so the browser
                    # shows the datalist while still allowing free text.
                    htmltools::tags$script(htmltools::HTML(
                      "$(document).on('focusin', '#pubias_missing_editor input[type=text]', function(){",
                      "  var $td = $(this).closest('td');",
                      "  var col = $td.parent().children().index($td);",
                      "  if (col === 2) { $(this).attr('list', 'pubias_rk_datalist'); }",
                      "});"
                    )),
                    DT::DTOutput("pubias_missing_editor"),
                    shinycssloaders::withSpinner(
                      shiny::imageOutput("pubias_missing_forest", height = "auto"),
                      type = 4, color = "#0f172a", size = 0.6,
                      proxy.height = "320px"),
                    pma_forest_display_panel("pubias")
                  )
                ))),
            decision = htmltools::tagList(
              step3_collapsible("facts_pubias", EDU_COPY$domain_page$facts_summary,
                # The verdict facts, once the wizard has reached its result
                # node; printing them earlier says the domain was rated when
                # nothing has been answered.
                shiny::conditionalPanel(
                  "output.pubias_show_result === true",
                  shiny::uiOutput("pubias_evaluation")
                )),
              step3_decision_tail(
                .override_details(
                  shiny::selectInput("pubias_override", NULL,
                    choices = pma_judgment_choices()),
                  .override_rationale("pubias_override",
                                      "pubias_override_rationale")
                ),
                pma_confirm_checkbox("pubias_confirm_na"))),
            tech = htmltools::tagList(
              pma_domain_reference(EDU_COPY$domains$pubias),
              shiny::uiOutput("tech_notes_pubias"),
              htmltools::p(EDU_COPY$domain_page$tech_notes$egger)),
            nav = shiny::uiOutput("grade_nav_pubias"))
        ),

        # --- Final certainty (7th tab) ---
        shiny::tabPanel("Final certainty",
          shiny::uiOutput("cert_incomplete_banner"),
          shiny::uiOutput("analysis_set_banner_cert"),
          # The all-studies analysis after a low-RoB refit. Static, so a
          # re-rating fills it in place without collapsing it; shown only
          # while output.rob_sensitivity_shown is TRUE.
          shiny::conditionalPanel("output.rob_sensitivity_shown",
            htmltools::tags$details(
              class = "pma-rob-sensitivity",
              htmltools::tags$summary(
                shiny::textOutput("rob_sensitivity_summary", inline = TRUE)),
              htmltools::p(class = "pma-card-subtitle",
                shiny::textOutput("rob_sensitivity_text", inline = TRUE)),
              htmltools::div(class = "pma-forest-image",
                shiny::imageOutput("rob_sensitivity_forest",
                                   height = "auto")))),
          htmltools::h5("Core GRADE Evidence Profile"),
          htmltools::div(
            style = "margin-top: 0.5rem; margin-bottom: 1rem;",
            shinycssloaders::withSpinner(
              shiny::uiOutput("final_certainty"),
              type = 4, color = "#0f172a", size = 0.6,
              proxy.height = "200px")
          ),
          htmltools::hr(),
          htmltools::h5("Summary of Findings"),
          htmltools::div(
            style = "margin-top: 0.5rem; margin-bottom: 1rem;",
            shinycssloaders::withSpinner(
              shiny::uiOutput("sof_preview"),
              type = 4, color = "#0f172a", size = 0.6,
              proxy.height = "200px")
          ),
          # The Heimke recommendation used to sit here as a standing italic
          # paragraph. It is now a footnote on the table it is about, written
          # by pma_sof_add_notes() - so it travels into the exported .docx
          # too, which it never did as page text.
          htmltools::hr(),

          # "Other considerations" is an ANSWER, so it stays open. Everything
          # else here is a display preference and collapses.
          htmltools::h5("Other considerations"),
          shiny::textInput("other_text",
            "Free text shown in the Evidence Profile", width = "100%",
            placeholder = "e.g., All trials conducted in a single country; reporting bias"),
          shiny::radioButtons("other_downgrade",
            "Apply an additional downgrade for the above?",
            choices = c("No (-0)" = "0",
                        "Yes, by 1 level (-1)" = "-1",
                        "Yes, by 2 levels (-2)" = "-2"),
            selected = "0", inline = TRUE),
          htmltools::tags$details(
            htmltools::tags$summary("Display options"),
            htmltools::div(
              shiny::uiOutput("outcome_name_echo"),
              # input$per moved to the Configuration tab, where it now
              # relabels the control-group risk and the absolute threshold as
              # well as the SoF. This is the read-only echo of that setting.
              shiny::uiOutput("per_echo"),
              shiny::checkboxInput("prediction",
                "Show 95 percent prediction interval in Effect column", FALSE),
              # The responder-conversion controls (the presentation choice,
              # baseline_risk_chinn, threshold_label) used to live here. They
              # moved to the Configuration tab: the control-group responder
              # proportion and the definition of the threshold of clinical
              # interest are not display preferences, they are inputs the
              # rating is read against, and they belong with the threshold
              # they mirror. The old convert_smd_to_or tick-box became the
              # three-way input$sof_presentation radio there; Step 4 reads the
              # guarded state$display mirror rather than the input, so the
              # rename did not reach it. chinn_invert lost its checkbox
              # entirely - it is now derived from the Step 2 direction answer
              # (see chinn_invert_derived()).
              shiny::uiOutput("display_options_config_note")
            )
          ),
          htmltools::hr(),

          # Banking, and starting the next outcome, are Step 4's business now.
          # A "Saved for the Summary of Findings table" section used to end this
          # tab, explaining the automatic save and offering "+ Add next
          # outcome". It said all of that a step away from the table it was
          # about, where the same list, the same count and the same button now
          # sit beside the rows they describe. The save itself is unchanged --
          # it never depended on this UI (see the auto-save observer below).

          # The only Next in Step 3 that leaves the step (every other one
          # just moves to the following sub-tab, which stays free), so it is
          # the only one gated on the domain confirmations. Rendered as its
          # own output so that gate can flip without rebuilding this tab.
          shiny::uiOutput("grade_nav_final")
        )
      )
    )))
  )
}

step3_server <- function(input, output, session, state) {

  grade_tab_sequence <- c(
    "Configuration",
    "Risk of Bias",
    "Inconsistency",
    "Indirectness",
    "Imprecision",
    "Publication bias",
    "Final certainty"
  )

  advance_grade_tab <- function(current = NULL) {
    current <- current %||% shiny::isolate(input$grade_tabs) %||%
      grade_tab_sequence[1]
    idx <- match(current, grade_tab_sequence)
    if (is.na(idx)) idx <- 1L
    if (idx < length(grade_tab_sequence)) {
      shiny::updateTabsetPanel(
        session,
        "grade_tabs",
        selected = grade_tab_sequence[[idx + 1L]]
      )
      session$sendCustomMessage("scroll_top", list())
      return(invisible(TRUE))
    }
    commit <- state$step3_commit %||% function() TRUE
    if (isTRUE(commit())) {
      state$step <- 4L
      session$sendCustomMessage("scroll_top", list())
    }
    invisible(TRUE)
  }

  retreat_grade_tab <- function(current = NULL) {
    current <- current %||% shiny::isolate(input$grade_tabs) %||%
      grade_tab_sequence[1]
    idx <- match(current, grade_tab_sequence)
    if (is.na(idx)) idx <- 1L
    if (idx > 1L) {
      shiny::updateTabsetPanel(
        session,
        "grade_tabs",
        selected = grade_tab_sequence[[idx - 1L]]
      )
      session$sendCustomMessage("scroll_top", list())
      return(invisible(TRUE))
    }
    state$step <- 2L
    session$sendCustomMessage("scroll_top", list())
    invisible(TRUE)
  }

  shiny::observeEvent(input$grade_back_thresh, {
    retreat_grade_tab("Configuration")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_back_rob, {
    retreat_grade_tab("Risk of Bias")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_back_incon, {
    retreat_grade_tab("Inconsistency")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_back_indir, {
    retreat_grade_tab("Indirectness")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_back_impre, {
    retreat_grade_tab("Imprecision")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_back_pubias, {
    retreat_grade_tab("Publication bias")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_back_final, {
    retreat_grade_tab("Final certainty")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_next_thresh, {
    advance_grade_tab("Configuration")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_next_rob, {
    advance_grade_tab("Risk of Bias")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_next_incon, {
    advance_grade_tab("Inconsistency")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_next_indir, {
    advance_grade_tab("Indirectness")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_next_impre, {
    advance_grade_tab("Imprecision")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_next_pubias, {
    advance_grade_tab("Publication bias")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$grade_next_final, {
    advance_grade_tab("Final certainty")
  }, ignoreInit = TRUE)
  # ----- Threshold state (single source of truth: Configuration tab;
  # independent of UI render so Final certainty doesn't flip as the user
  # clicks tabs) -----------------------------------------------------------
  # threshold_state          : relative (ratio) or te-scale value
  # threshold_mode_state     : "absolute" / "relative" (binary ratio SMs only)
  # threshold_abs_state      : absolute threshold, events per 1,000
  # threshold_baseline_state : baseline (control-group) risk, per 1,000
  # question_state           : which of the four clinical questions the
  #                            certainty rating answers (PMA_CLINICAL_QUESTIONS)
  THRESHOLD_MODE_DEFAULT   <- "absolute"
  threshold_state          <- shiny::reactiveVal(NA_real_)
  threshold_mode_state     <- shiny::reactiveVal(THRESHOLD_MODE_DEFAULT)
  threshold_abs_state      <- shiny::reactiveVal(NA_real_)
  threshold_baseline_state <- shiny::reactiveVal(NA_real_)
  # The clinical question. A reactiveVal for exactly the reason the thresholds
  # above are one: the radio is rendered inside output$threshold_panel, so
  # leaving Step 3 and coming back destroys it and a statically declared
  # `selected` would push the default back to the server and silently rate a
  # non-inferiority review as clinically important superiority.
  #
  # ONE KEY, ONE WRITER (shiny/SPEC.md 2.3): this reactiveVal is the single
  # source of truth and input$clinical_question is mirrored INTO it, never read
  # directly by anything downstream. Every consumer - the panel copy, the four
  # gate sites, grade_obj()'s arguments, the SoF footnote - reads
  # question_state().
  question_state <- shiny::reactiveVal(PMA_CLINICAL_QUESTION_DEFAULT)
  # display_per_state        : the per-N DISPLAY unit (100 or 1,000), owned by
  # the Configuration tab and read by every rate on Step 3 plus sof_table().
  # Held in a reactiveVal for exactly the reason the thresholds are: leaving
  # Step 3 and coming back rebuilds every widget from its declared default, so
  # a radio declared with selected = "1000" would silently undo a reviewer's
  # switch to 100 on every 3 -> 2 -> 3 round trip.
  #
  # Deliberately NOT reset by state$step3_reset(): unlike a threshold, the
  # display unit is a property of the review, not of the outcome being rated.
  display_per_state        <- shiny::reactiveVal(STEP3_PER_DEFAULT)

  # Initialise defaults from suggest_threshold() / pooled CER as soon as
  # state$ma is available. These observers live outside renderUI on purpose:
  # renderUI is suspended while the tab is hidden, so grade_obj() would
  # otherwise see NA thresholds until the user first opened the tab.
  # observeEvent on state$ma, with the threshold reactiveVals read under
  # isolate(): a plain observe() also depended on them, so clearing the
  # threshold field immediately re-seeded it from suggest_threshold() and the
  # "no threshold" state was unreachable. Seed once per analysis instead.
  # Which analysis AND WHICH QUESTION the current thresholds were seeded for -
  # step3_threshold_seed_key(), at file scope, is the one spelling of it. A
  # threshold is only meaningful on one scale, so when the summary measure
  # changes (OR -> SMD, say) the old value is discarded and the new suggestion
  # applied; otherwise an OR of 1.25 would silently become an SMD threshold of
  # 1.25. The question is in the key for the same reason: a suggestion offered
  # for a threshold of clinical importance is not a non-inferiority margin, so
  # a change of question makes the stored values stale exactly as a change of
  # scale does - and, because the key is what output$threshold_panel checks
  # before it offers a stored number, it is also what stops the panel
  # re-offering the previous question's value when it renders before the
  # clear/reseed observer below has run.
  threshold_seed_key <- shiny::reactiveVal(NA_character_)

  # Prefill the threshold reactiveVals from suggest_threshold(). Extracted
  # from the observer below so that voiding an outcome can re-run it: the
  # observer only fires on a change of state$ma, and it may already have fired
  # for this analysis by the time the reset lands.
  .seed_thresholds <- function() {
    obj <- shiny::isolate(state$ma)
    question <- shiny::isolate(question_state())
    if (is.null(obj)) {
      # There is no analysis, so there is nothing to key a threshold TO - and a
      # threshold that cannot be keyed cannot be shown to belong to the
      # question now being asked. Void the key and the two values; the observer
      # on state$ma seeds from scratch as soon as Step 2 produces one.
      #
      # This branch used to be a bare return, and the caller that needed it -
      # the question-change observer - cleared the two values itself. It does
      # not any more, so the clear is asserted here: a reviewer who changes the
      # question while Step 2 is momentarily empty (a required field cleared,
      # say) must not carry the previous question's number into the new one.
      threshold_seed_key(NA_character_)
      threshold_state(NA_real_)
      threshold_abs_state(NA_real_)
      return(invisible(NULL))
    }
    key <- step3_threshold_seed_key(obj, question)
    fresh <- !identical(key, shiny::isolate(threshold_seed_key()))
    if (fresh) {
      threshold_seed_key(key)
      threshold_state(NA_real_)
      threshold_abs_state(NA_real_)
      threshold_baseline_state(NA_real_)
    }
    # The two margin questions get NO suggestion, and suggest_threshold() is
    # not even called for them. A threshold of clinical importance belongs to
    # the outcome, so proposing one saves the reviewer a lookup; an equivalence
    # or non-inferiority margin belongs to the review's own protocol, so
    # proposing one does not save a lookup - it answers the question. The clear
    # above still runs, because a fresh analysis must discard the previous
    # outcome's margin whatever the question is - and, since the question is
    # part of the key, so must a change of question.
    if (!isTRUE(step3_threshold_copy(question, .sm_of(obj) %||% "")$prefill)) {
      return(invisible(NULL))
    }
    s <- tryCatch(suggest_threshold(obj), error = function(e) NULL)
    sug <- step3_threshold_suggestions(s)
    # Only ever prefill a reactiveVal that is still NA: a value the user typed
    # must never be overwritten.
    if (is.na(shiny::isolate(threshold_state())) && !is.na(sug$relative)) {
      threshold_state(round(sug$relative, 4))
    }
    if (is.na(shiny::isolate(threshold_abs_state())) &&
        !is.na(sug$absolute1000)) {
      # Quantised to a whole number of events in the DISPLAYED unit: the box
      # the reviewer reads it out of offers integers only.
      threshold_abs_state(step3_quantise_per1000(
        sug$absolute1000, shiny::isolate(display_per_state())))
    }
    invisible(NULL)
  }

  # ----- Voiding this outcome's Step 3 answers ------------------------------
  # Called by app.R's begin_new_outcome(). The threshold values live in
  # reactiveVals, not in input$, so rebuilding the Step 3 body does not touch
  # them: without this, a threshold entered for one outcome would be re-seeded
  # into the next outcome's field and silently rated against.
  #
  # Both the threshold suggestion and the pooled control-group risk are asked
  # for again here rather than left to the observers that normally seed them.
  # Those observers fire on a change of state$ma, which may already have
  # happened by the time the reset lands - and the reset can also be triggered
  # by a change of direction alone, which does not touch state$ma at all.
  state$step3_reset <- function() {
    # BEFORE the seed, and the order is load-bearing: .seed_thresholds() asks
    # step3_threshold_copy() whether the question being rated allows a
    # prefill, so leaving a margin question in force here would suppress the
    # suggestion for the next outcome - which starts on the default question
    # and is entitled to one.
    question_state(PMA_CLINICAL_QUESTION_DEFAULT)
    threshold_seed_key(NA_character_)
    threshold_state(NA_real_)
    threshold_abs_state(NA_real_)
    threshold_baseline_state(NA_real_)
    threshold_mode_state(THRESHOLD_MODE_DEFAULT)
    # The publication-bias wizard goes back to deriving its own node; a
    # breadcrumb click left over from the previous outcome must not decide
    # which question the next one opens on.
    pubias_reopen(NULL)
    # Back to the app convention, not to NA: 0.20 is what .responder_block()
    # offers a fresh outcome, and it is labelled an unconfirmed assumption
    # until the reviewer accepts or replaces it.
    responder_p0_state(RESPONDER_P0_DEFAULT)
    .seed_thresholds()
    cr <- shiny::isolate(control_risk())
    if (is.finite(cr$value)) {
      threshold_baseline_state(step3_quantise_per1000(
        1000 * cr$value, shiny::isolate(display_per_state())))
    }
  }

  # Which outcome was each per-outcome input last answered for? Shiny keeps
  # the last value of an input whose widget has been torn down, so between
  # "the outcome changed" (app.R bumps state$outcome_gen) and "Step 3 was
  # rendered again" every input below still reports the PREVIOUS outcome's
  # answer. That is the whole bug: Step 4's export gate reads
  # state$domain_confirmed, which is computed from these inputs, so an outcome
  # nobody had looked at exported as reviewed.
  #
  # state$outcome_gen is read under isolate() on purpose. A reactive read would
  # make every one of these observers re-fire when the generation is bumped,
  # re-stamping the stale answers as current and defeating the guard.
  #
  # The same observers also remember the answer itself, so it can be put back
  # when app.R rebuilds Step 3 from step3_ui(). A plain environment, not
  # reactiveValues: only the restore observer below reads it, and it reads
  # under isolate(), so making these writes reactive would buy nothing and
  # would invalidate that observer on every keystroke.
  .answer_gen <- shiny::reactiveValues()
  .answer_val <- new.env(parent = emptyenv())
  for (.outcome_input_id in pma_outcome_input_ids()) {
    local({
      id <- .outcome_input_id
      shiny::observeEvent(input[[id]], {
        .answer_gen[[id]] <- shiny::isolate(state$outcome_gen)
        assign(id, input[[id]], envir = .answer_val)
      }, ignoreInit = FALSE, ignoreNULL = FALSE)
    })
  }
  # Leaving Step 3 and coming back destroys every widget on it and builds it
  # again from its declared defaults, discarding whatever the reviewer had
  # entered - see the note at pma_restorable_input_ids(). Put the answers back.
  #
  # Keyed on state$step so it fires on the rebuild and on nothing else. The
  # ordering works out: app.R creates output$step_body (app.R:176) before it
  # calls step3_server() (app.R:189), so the rebuilt HTML is already in this
  # flush's payload, and shiny.js dispatches "values" before "inputMessages" -
  # the restored values land on the new widgets, not on the ones they replaced.
  #
  # sendInputMessage() rather than a typed update*Input(): the ids span
  # numeric, text, textarea, select, radio and checkbox widgets, and every one
  # of those bindings reads `value` off the message. The value being sent came
  # from that same input, so it is already the right type.
  # Counts entries into Step 3. output$threshold_panel depends on THIS and not
  # on state$step directly: a bare state$step read also fires on the way OUT,
  # and re-rendering the panel while Step 3 is being torn down rebuilt its
  # widgets empty inside the still-present div, which reported those blanks to
  # the server and overwrote the very answers this restore is meant to keep.
  # Measured: the control-group rationale survived every rebuild except the one
  # its own panel caused.
  step3_entries <- shiny::reactiveVal(0L)
  shiny::observeEvent(state$step, {
    if (!identical(as.integer(state$step %||% 0L), 3L)) return()
    step3_entries(shiny::isolate(step3_entries()) + 1L)
  }, ignoreInit = FALSE)

  shiny::observeEvent(state$step, {
    if (!identical(as.integer(state$step %||% 0L), 3L)) return()
    gen <- shiny::isolate(state$outcome_gen)
    for (id in pma_restorable_input_ids()) {
      if (!exists(id, envir = .answer_val, inherits = FALSE)) next
      v <- get(id, envir = .answer_val, inherits = FALSE)
      if (!pma_restorable_value(v, shiny::isolate(.answer_gen[[id]]), gen)) next
      # An Indirectness answer remembered on the pre-Fig-8-2 scale is put back
      # as the Fig 8-2 choice that rates the same; anything else unchanged.
      v <- step3_indir_upgrade_answer(id, v)
      session$sendInputMessage(id, list(value = v))
    }
  }, ignoreInit = TRUE)
  # An answer counts only if it was given for the outcome now open. Failing
  # closed is the safe direction: a wrongly-stale answer locks the gate, it
  # never opens it.
  .fresh <- function(id) identical(.answer_gen[[id]], state$outcome_gen)

  # ----- Rare events: the three facts Step 3 reads -------------------------
  # state$ma IS state$rare$primary while the rare-event workflow is on
  # (step2_ma.R), so every domain is already rated on the sparse-data fit.
  # These are what let Step 3 know it, and they are read straight off the
  # state Step 2 already keeps rather than re-diagnosed here - a second
  # rare_event_diagnostics() call is a second chance for the two to disagree.
  #
  # Both conditions are required: a dataset can trip `rare_flow` and still be
  # rated on the regular analysis, because the reviewer can decline the
  # workflow with the Step 2 checkbox. Nothing below applies to a rating made
  # on the regular fit.
  .rare_active <- shiny::reactive({
    isTRUE(state$rare_mode_active) &&
      isTRUE(state$rare_diagnostics$rare_flow)
  })
  .rare_one_arm_zero <- shiny::reactive({
    .rare_active() && isTRUE(state$rare_diagnostics$one_arm_total_zero)
  })

  shiny::observeEvent(state$ma, { .seed_thresholds() }, ignoreNULL = TRUE)

  # ----- Rare events: seed the per-N display unit --------------------------
  # Core GRADE 7 presents absolute effects per 1,000, which prints "0 per
  # 1,000" against "0 per 1,000" at a control-arm risk of 0.05%. The unit is
  # therefore seeded from the control-arm event rate, so the smaller of the two
  # arm risks keeps a figure to show (step3_rare_per_seed()).
  #
  # Once per detection episode, and only while the unit is still the default:
  # the display unit is a property of the review rather than of the outcome
  # (see display_per_state()), so a reviewer who has chosen 100 or 100,000 must
  # not have it taken back on the next recompute. `rare_per_seeded` re-arms
  # when the diagnostics go non-rare, exactly as step2_ma.R's auto-rerun
  # default does.
  #
  # The decision threshold needs no seeding of its own: it is stored per 1,000
  # and displayed through step3_to_per(), so it moves to whatever unit this
  # picks. That is the point of there being one denominator per outcome
  # (shiny/SPEC.md 3.4.14, and 3.4.8b for what two scales cost).
  rare_per_seeded <- shiny::reactiveVal(FALSE)
  shiny::observe({
    if (!.rare_active()) {
      shiny::isolate(rare_per_seeded(FALSE))
      return()
    }
    if (isTRUE(shiny::isolate(rare_per_seeded()))) return()
    shiny::isolate(rare_per_seeded(TRUE))
    if (!identical(shiny::isolate(display_per_state()), STEP3_PER_DEFAULT)) {
      return()
    }
    seeded <- step3_rare_per_seed(state$rare_diagnostics$event_rate_c)
    if (identical(seeded, STEP3_PER_DEFAULT)) return()
    display_per_state(seeded)
    shiny::showNotification(
      sprintf(paste0("Event rates are now reported per %s patients: at this ",
                     "control-arm event rate, per 1,000 would print 0 against ",
                     "0. Change it on the Configuration tab."),
              format(seeded, big.mark = ",", scientific = FALSE, trim = TRUE)),
      id = "pma_rare_per_seeded", type = "message", duration = 8)
  })
  # Pooled control-group risk. One computation, cached in a reactive, feeding
  # BOTH the Configuration threshold baseline and the Imprecision OIS p0, so
  # the two can no longer disagree. Previously each site recomputed a crude
  # sum(event.c) / sum(n.c) of its own while the on-screen copy claimed the
  # number was pooled.
  control_risk <- shiny::reactive({
    step3_control_risk(state$ma)
  })

  shiny::observe({
    cr <- control_risk()
    if (is.na(threshold_baseline_state()) && is.finite(cr$value)) {
      threshold_baseline_state(
        step3_quantise_per1000(1000 * cr$value, display_per_state()))
    }
  })

  # The auto (pooled) value in events per 1,000, or NA. Used to decide
  # whether the reviewer has overridden it - and therefore owes a rationale.
  #
  # Quantised with the same function that quantises the state, or the
  # comparison in baseline_overridden() below would report every fresh
  # analysis as overridden the moment the pooled proportion is not already a
  # whole number of events, and demand a rationale for a value nobody touched.
  control_risk_auto1000 <- shiny::reactive({
    cr <- control_risk()
    if (is.finite(cr$value)) {
      step3_quantise_per1000(1000 * cr$value, display_per_state())
    } else {
      NA_real_
    }
  })

  baseline_overridden <- shiny::reactive({
    auto <- control_risk_auto1000()
    cur  <- threshold_baseline_state()
    if (!is.finite(auto)) return(FALSE)
    if (!is.finite(cur)) return(TRUE)
    !isTRUE(all.equal(auto, cur, tolerance = 1e-8))
  })

  baseline_rationale_ok <- shiny::reactive({
    if (!baseline_overridden()) return(TRUE)
    nzchar(trimws(input$threshold_baseline_rationale %||% ""))
  })

  # Mirror Configuration-tab inputs into the reactiveVals.
  shiny::observeEvent(input$threshold_mode, {
    if (nzchar(input$threshold_mode %||% "")) {
      threshold_mode_state(input$threshold_mode)
    }
  }, ignoreInit = TRUE)
  # The clinical question, mirrored the same way. pma_clinical_question()
  # rather than the raw value: a radio reports NULL before it has rendered and
  # a stale value after an outcome restored from an older build, and the
  # fallback for both is the default question - which is the pre-0.5.1
  # behaviour, the only answer that cannot silently change a rating.
  shiny::observeEvent(input$clinical_question, {
    question_state(pma_clinical_question(input$clinical_question))
  }, ignoreInit = TRUE)
  # The per-N display unit. The reactiveVal is the source of truth for the
  # same reason the thresholds are (see its declaration); the coercion is
  # step3_per_unit(), because a radioButtons value arrives as a character.
  shiny::observeEvent(input$per, {
    display_per_state(step3_per_unit(input$per))
  }, ignoreInit = TRUE)
  # An emptied threshold field now clears the state rather than silently
  # leaving the previous value in force: the reviewer sees an empty box, so
  # the app must not keep rating against a number they removed. NULL (the
  # widget does not exist, e.g. on the continuous branch) is left alone.
  #
  # The two absolute-scale boxes carry the DISPLAYED unit; the reactiveVals
  # behind them stay per-1,000 (see display_per_state). step3_from_per()
  # converts on the way in, step3_to_per() on the way out, and
  # step3_quantise_per1000() keeps the stored value on the integer grid the
  # box offers so a round trip cannot drift.
  shiny::observeEvent(input$threshold_abs, {
    v <- input$threshold_abs
    if (is.null(v) || length(v) != 1) return()
    per <- display_per_state()
    threshold_abs_state(
      if (is.na(v)) NA_real_
      else step3_quantise_per1000(step3_from_per(v, per), per))
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
  shiny::observeEvent(input$threshold_baseline_input, {
    v <- input$threshold_baseline_input
    if (!is.null(v) && length(v) == 1 && !is.na(v)) {
      per <- display_per_state()
      threshold_baseline_state(
        step3_quantise_per1000(step3_from_per(v, per), per))
    }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$threshold_ratio, {
    v <- input$threshold_ratio
    if (is.null(v) || length(v) != 1) return()
    threshold_state(if (is.na(v)) NA_real_ else v)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
  shiny::observeEvent(input$threshold_cont, {
    v <- input$threshold_cont
    if (is.null(v) || length(v) != 1) return()
    threshold_state(if (is.na(v)) NA_real_ else v)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # ... and back the other way, so the box cannot show one number while the
  # app rates against another. The reactiveVals are the single source of
  # truth, but output$threshold_panel only reads them under isolate() (a
  # reactive read would rebuild the panel on every keystroke and destroy the
  # widget being typed into), so a state change that lands AFTER the panel has
  # rendered never reaches the DOM on its own. That is exactly what app.R's
  # provenance guard does when the outcome changes. See the long note at
  # step3_widget_sync_value(), which decides whether a push is warranted.
  #
  # Keyed on the reactiveVal, never on the input: an observer that also
  # depended on the input would fight the reviewer as they type, and would
  # refill a box they had just emptied.
  .sync_widget <- function(id, value) {
    v <- step3_widget_sync_value(value, shiny::isolate(input[[id]]))
    if (is.null(v)) return(invisible(NULL))
    shiny::updateNumericInput(session, id, value = v)
    invisible(NULL)
  }
  # The two absolute-scale boxes also have to be re-pushed when the DISPLAY
  # UNIT changes, not only when their state does - switching to per 100 must
  # turn 156 into 16, and the state behind it does not move. One plain
  # observe() over both reactiveVals plus display_per_state() does that; it is
  # still keyed only on state, never on the inputs.
  shiny::observe({
    per <- display_per_state()
    .sync_widget("threshold_baseline_input",
                 step3_to_per(threshold_baseline_state(), per))
    .sync_widget("threshold_abs", step3_to_per(threshold_abs_state(), per))
  })
  # threshold_state() backs two widgets - the relative box on the binary
  # branch and the single box on the continuous one - and only ever one of
  # them is on screen. An input message addressed to a widget that is not in
  # the DOM is dropped by the client, so both are addressed unconditionally
  # rather than re-deriving which branch output$threshold_panel took.
  shiny::observeEvent(threshold_state(), {
    .sync_widget("threshold_ratio", threshold_state())
    .sync_widget("threshold_cont",  threshold_state())
  }, ignoreNULL = FALSE)

  # ----- The threshold box follows the clinical question -------------------
  # A reviewer who starts on the default question (threshold prefilled from
  # suggest_threshold()) and switches to equivalence or non-inferiority would
  # otherwise INHERIT THAT PLACEHOLDER AS THEIR MARGIN - a number the app made
  # up, standing in a box labelled "Equivalence threshold", already ticked
  # past by a confirmation given for a different configuration. That is the
  # exact failure the no-default decision exists to prevent, and suppressing
  # the prefill in .seed_thresholds() alone does not prevent it: the seed has
  # already run by the time the radio is clicked.
  #
  # So the switch is active in both directions, and BOTH go through
  # .seed_thresholds(). That is what the question in the seed key buys: a
  # change of question makes the stored key stale by itself, so the clear is
  # .seed_thresholds()'s own "fresh seed" branch, and the prefill rule it
  # already asks about is what decides whether a suggestion follows the clear:
  #   into a margin question  -> cleared, and nothing offered in their place,
  #                              because step3_threshold_copy()$prefill is
  #                              FALSE for both margin questions;
  #   out of one              -> cleared, then re-seeded, because the clear has
  #                              removed the margin the reviewer had typed and
  #                              "only ever prefill a reactiveVal that is still
  #                              NA" would otherwise decline to re-offer the
  #                              suggestion over it.
  #
  # An earlier version cleared the two values by hand on the way in and left
  # the seed key alone. The values were right, but an unstamped key is a key
  # that still names the PREVIOUS question, and output$threshold_panel reads
  # the key to decide whether a stored number is its own - so the panel went
  # on displaying the suggestion it had rendered a moment earlier.
  #
  # `.question_previous` rather than trusting observeEvent to fire only on a
  # change: what has to be detected is a change of QUESTION, and this observer
  # has side effects that must not run on a re-assertion of the same value.
  .question_previous <- shiny::reactiveVal(PMA_CLINICAL_QUESTION_DEFAULT)
  shiny::observeEvent(question_state(), {
    question <- question_state()
    if (identical(question, shiny::isolate(.question_previous()))) return()
    .question_previous(question)

    # The reviewer confirmed a configuration that no longer exists: the
    # threshold means something else now, and on two of the four questions it
    # has just been emptied. Failing closed is the direction this app errs in
    # everywhere else (see pma_domain_confirmations()).
    shiny::updateCheckboxInput(session, "threshold_confirm", value = FALSE)

    # step3_threshold_copy()$prefill is the one statement of which questions
    # may be prefilled, and .seed_thresholds() is the only thing that asks it
    # here - so the radio and the seed cannot disagree about it, and this
    # observer does not need a second reading of the rule to branch on.
    #
    # The control-group risk is NOT part of this. It is a property of the
    # outcome's data, not of the question asked about it, and
    # .seed_thresholds() clears it whenever the seed key goes stale - which
    # would throw away an override the reviewer entered and justified in
    # writing. Carried across the reseed rather than left to the observer
    # that re-derives it from the pooled value.
    baseline <- shiny::isolate(threshold_baseline_state())
    .seed_thresholds()
    if (is.finite(baseline)) threshold_baseline_state(baseline)
  }, ignoreInit = TRUE)

  # Responder-conversion state (continuous outcomes). The app-convention
  # starting value is RESPONDER_P0_DEFAULT, at file scope in
  # R/step3_threshold.R beside .responder_block(), which is the widget that
  # offers it.
  #
  # Held in a reactiveVal for the same reason as the thresholds above. It used
  # to be read straight off input$baseline_risk_chinn with the widget rendered
  # from the constant, so every rebuild of output$threshold_panel reset a
  # replaced proportion to 0.20 - including rebuilds WITHIN one outcome, where
  # nothing had changed that should discard the reviewer's number. That failed
  # closed (the freshly built confirmation box is unticked, so Next stayed
  # gated) but it silently threw away an answer they had justified in writing.
  # Scoped to the outcome: state$step3_reset() puts it back to the convention.
  responder_p0_state <- shiny::reactiveVal(RESPONDER_P0_DEFAULT)
  # NA is mirrored through rather than ignored, matching threshold_abs: an
  # emptied box must not leave the app converting against a number the
  # reviewer has removed. responder_p0_valid() then closes the Next gate.
  shiny::observeEvent(input$baseline_risk_chinn, {
    v <- input$baseline_risk_chinn
    if (is.null(v) || length(v) != 1) return()
    responder_p0_state(if (is.na(v)) NA_real_ else v)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
  shiny::observeEvent(responder_p0_state(), {
    .sync_widget("baseline_risk_chinn", responder_p0_state())
  }, ignoreNULL = FALSE)
  responder_p0 <- shiny::reactive({
    v <- responder_p0_state()
    if (is.null(v) || length(v) != 1L || is.na(v)) return(NA_real_)
    v
  })
  responder_p0_valid <- shiny::reactive({
    v <- responder_p0()
    is.finite(v) && v > 0 && v < 1
  })
  responder_p0_overridden <- shiny::reactive({
    v <- responder_p0()
    if (!is.finite(v)) return(TRUE)
    !isTRUE(all.equal(v, RESPONDER_P0_DEFAULT, tolerance = 1e-8))
  })
  # Confirmed = the reviewer either ticked the confirmation box, or replaced
  # the app-convention default and said why. An unconfirmed default is an
  # assumption nobody has looked at, so it gates this tab's Next.
  responder_p0_confirmed <- shiny::reactive({
    if (!responder_p0_valid()) return(FALSE)
    if (responder_p0_overridden()) {
      return(nzchar(trimws(input$responder_p0_rationale %||% "")))
    }
    isTRUE(input$responder_p0_confirm)
  })

  # The one definition of "the reviewer asked for the responder presentation".
  # Everything downstream - the Next gate, sof_convert_args(), the state mirror
  # Step 4 exports from - reads this rather than input$sof_presentation, so the
  # radio's encoding lives in exactly one place. NULL (before the radio reports
  # in, and on every outcome whose sm is not SMD/MD) means the effect itself,
  # which is also the widget's default.
  #
  # "both" runs the conversion too: it shows the responder proportion under
  # the effect, on a second row of the same outcome, so it needs the same
  # responder proportion, the same rationale gate and the same direction as
  # "responder" does. Everything that asks
  # "is the conversion on?" must therefore see both values, and only the one
  # question of whether the effect's own scale is kept is decided separately.
  responder_mode <- shiny::reactive({
    identical(input$sof_presentation, "responder") ||
      identical(input$sof_presentation, "both")
  })

  # The second half of the presentation choice: whether the outcome also keeps
  # a row showing the effect on its own scale. Separate from responder_mode()
  # because they are different questions - one gates the responder
  # proportion's inputs, the other only changes how many rows sof_table()
  # draws once it has them.
  keep_effect_scale_mode <- shiny::reactive({
    identical(input$sof_presentation, "both")
  })

  # chinn_invert is DERIVED from the Step 2 direction answer rather than
  # asked again. Chinn's formula gives OR = exp(SMD * pi / sqrt(3)), so a
  # symptom scale where smaller is better produces a negative SMD for an
  # effective treatment and an OR below 1 - the wrong side. Flipping the sign
  # puts the intervention above 1. Verified empirically on the bundled
  # CBT-I data (pooled SMD -0.49, control 200 per 1,000): invert = TRUE
  # gives 377 per 1,000 for the intervention, invert = FALSE gives 94.
  chinn_invert_derived <- shiny::reactive({
    identical(state$small_values, "desirable")
  })

  # suggest_threshold() carries a $source telling the reader whether the
  # prefilled number comes from Core GRADE 6 itself or is only a pmatools
  # convention. Never present a package convention as a Core GRADE number.
  threshold_suggestion <- shiny::reactive({
    obj <- state$ma
    if (is.null(obj)) return(NULL)
    tryCatch(suggest_threshold(obj), error = function(e) NULL)
  })

  # ----- Configuration tab: control-group risk block (binary) ------------
  # First on the tab. The absolute threshold is only interpretable against a
  # control-group risk, and the same number is the Optimal Information Size
  # baseline in Imprecision, so it is settled before anything else.
  .control_risk_block <- function(per = STEP3_PER_DEFAULT) {
    cr   <- control_risk()
    auto <- control_risk_auto1000()
    # The box now holds the DISPLAYED unit, so the conditionalPanel that asks
    # for a rationale has to compare against the displayed auto value; against
    # the per-1,000 one it would fire on every fresh analysis at per = 100.
    auto_shown <- step3_to_per(auto, per)
    cond <- if (is.finite(auto_shown)) {
      sprintf("input.threshold_baseline_input != %s",
              format(auto_shown, scientific = FALSE))
    } else {
      "true"
    }
    provenance <- if (identical(cr$method, "metaprop")) {
      htmltools::tagList(
        .ok_badge("pooled (random-effects metaprop)"),
        # The badge names the method; what the sentence has to carry is the
        # NUMBERS a reviewer weighs before replacing the value - how many
        # studies it rests on, and how far the crude ratio sits from it.
        .config_note(sprintf(
          "%s pooled over %d stud%s%s; crude ratio %s.",
          step3_per_label(auto, per), cr$k_used,
          if (cr$k_used == 1L) "y" else "ies",
          if (cr$k_dropped > 0L) {
            sprintf(", %d excluded for no control-arm count", cr$k_dropped)
          } else "",
          step3_per_label(1000 * cr$crude, per, digits = 1)))
      )
    } else if (identical(cr$method, "simple_fallback")) {
      htmltools::tagList(
        .warn_badge("not pooled: crude event rate"),
        .config_note(sprintf(paste0(
          "metaprop did not converge, so this is the crude ratio %s over %d ",
          "stud%s. Replace it if you have a pooled estimate."),
          step3_per_label(1000 * cr$crude, per, digits = 1), cr$k_used,
          if (cr$k_used == 1L) "y" else "ies"))
      )
    } else {
      .warn_badge("no control-arm data")
    }

    .config_section(
      htmltools::tagList("Control-group risk", provenance),
      shiny::numericInput("threshold_baseline_input",
        sprintf("Control-group risk (events %s patients)",
                step3_per_unit_label(per)),
        # Fall back to the pooled value directly: this render and the
        # observer that seeds threshold_baseline_state() both hang off
        # control_risk(), and their order is not guaranteed.
        value = {
          v <- shiny::isolate(threshold_baseline_state())
          step3_to_per(if (is.finite(v)) v else auto, per)
        },
        # step = 1 and a whole-number grid: an event rate is a count of
        # patients, and "15.6 per 100" is not one.
        min = 0, max = step3_per_unit(per), step = 1),
      # Same pattern as the domain-tab overrides: replacing an automated
      # value requires a written justification (Core GRADE transparency).
      shiny::conditionalPanel(
        cond,
        shiny::textAreaInput("threshold_baseline_rationale",
          "Rationale (required when the pooled value is replaced)",
          rows = 2, width = "100%",
          placeholder = paste0(
            "e.g., rounded to 175 per 1,000; taken from the untreated arm ",
            "of the Smith 2021 cohort; adjusted downwards for a primary ",
            "care population with milder disease."))
      )
    )
  }

  # ----- Configuration tab: the per-N display unit ------------------------
  # Its own uiOutput, seeded under isolate() from display_per_state() and
  # re-rendered on entry into Step 3, for the same reason
  # output$threshold_panel is: a statically declared radio would push its
  # default back to the server on every rebuild of the step body and undo the
  # reviewer's choice.
  output$per_panel <- shiny::renderUI({
    step3_entries()
    .config_section(
      "Presentation of event rates",
      # Two units for an ordinary analysis, four for a rare-event one. The
      # labels are built from the units rather than written out here, so a
      # unit added to the constants but not here would be unofferable
      # (shiny/SPEC.md 3.4.14). Note step3_per_units_offered() keeps the unit
      # currently in force in the list even when the analysis is no longer
      # rare: a radio that does not offer its own selected value shows no
      # selection and pushes a different unit back on the next rebuild.
      shiny::radioButtons("per", "Report event rates per",
        choices = step3_per_choices(
          step3_per_units_offered(rare = .rare_active(),
                                  selected = shiny::isolate(display_per_state()))),
        selected = as.character(shiny::isolate(display_per_state())),
        inline = TRUE),
      if (.rare_active()) {
        .config_note(
          "Seeded from the control-arm event rate because this is a ",
          "rare-event analysis: per 1,000 would print 0 against 0 at this ",
          "rate. Change it here if you prefer another unit.")
      }
    )
  })
  shiny::outputOptions(output, "per_panel", suspendWhenHidden = FALSE)

  # Read-only echo on the Final certainty tab, where the input used to live.
  output$per_echo <- shiny::renderUI({
    htmltools::p(class = "pma-card-subtitle",
      "Event rates reported ",
      htmltools::tags$strong(step3_per_unit_label(display_per_state())),
      " patients - set on the Configuration tab.")
  })
  shiny::outputOptions(output, "per_echo", suspendWhenHidden = FALSE)

  output$responder_p0_badge <- shiny::renderUI({
    # The badge reports on the responder proportion, which only exists on the
    # responder route. On the effect route there is no assumption to confirm,
    # and an "unconfirmed assumption" warning beside a section the reviewer
    # has declined would be pure noise.
    if (!responder_mode()) return(NULL)
    if (responder_p0_confirmed()) {
      .ok_badge("confirmed")
    } else {
      .warn_badge("unconfirmed assumption")
    }
  })
  shiny::outputOptions(output, "responder_p0_badge",
                       suspendWhenHidden = FALSE)

  # ----- Configuration tab: centralized input panel -----------------
  output$threshold_panel <- shiny::renderUI({
    # Re-render when the outcome changes, so the seeds below are read AFTER
    # app.R's provenance guard has reset them rather than before. The guard
    # bumps outcome_gen and calls state$step3_reset() in one observer, so on a
    # change of state$ma alone this panel rebuilds from the PREVIOUS outcome's
    # thresholds. The dependency on the generation is what forces a second
    # render once the reset has landed: the bump invalidates this output
    # whether it ran before the guard or after, which is the whole reason it is
    # a REACTIVE read. Nothing here rests on which of the two runs first - see
    # the seed-key note below for why that is never assumed.
    #
    # This is the load-bearing half of the fix. The updateNumericInput()
    # observers above cannot cover this case on their own: the reviewer is
    # normally still standing in Step 2 when the guard fires, the Step 3 body
    # is not in the DOM, and an input message addressed to a widget that does
    # not exist is dropped by the client with nothing to re-send it later.
    #
    # outcome_gen is the right trigger precisely because it changes only when
    # the outcome does. Depending on the threshold reactiveVals instead would
    # rebuild the panel on every keystroke and destroy the widget being typed
    # into, which is why they are read under isolate() below.
    state$outcome_gen
    # And on a rebuild of Step 3, for a different reason: this panel is a
    # uiOutput nested inside step3_ui(), so when app.R rebuilds the step body
    # the client re-inserts the last HTML this output sent - which was rendered
    # before the reviewer touched anything, and so re-asserts the seeds it
    # carried then. Re-rendering on entry seeds the boxes from the reactiveVals
    # as they stand now. Entries only - see step3_entries() above for why the
    # exit must not trigger this - and navigation never coincides with a
    # keystroke, so this does not destroy a widget being typed into.
    step3_entries()
    # And on a change of the per-N display unit, which relabels the two
    # absolute-scale boxes and rescales their contents. This one IS a reactive
    # read: a unit switch is a deliberate click on the same tab, never
    # something that happens while a box is being typed into, and the labels
    # would otherwise go on saying "per 1,000" beside a value in hundreds.
    per <- display_per_state()
    obj <- state$ma
    if (is.null(obj)) {
      return(htmltools::p("Run the analysis in Step 2 first."))
    }
    sm <- .sm_of(obj) %||% "OR"
    # Gate on the OUTCOME, not on the summary measure: a binary outcome
    # analysed as ARD, RD or HR used to fall through to the continuous
    # branch and lose the absolute-scale interface entirely.
    is_binary <- step3_is_binary_outcome(obj, input$outcome_type)
    sug_obj <- threshold_suggestion()
    src <- sug_obj$source
    # Same ordering caveat as the control-group risk above: fall back to the
    # suggestion when the seeding observer has not run yet.
    sug <- step3_threshold_suggestions(sug_obj)
    # The question, and this one IS a reactive read - the same exception
    # display_per_state() above is. Everything below depends on it: the
    # heading, the input label, the body copy, whether the box may carry a
    # suggested value and whether a source badge belongs over it. Reading it
    # under isolate() would leave a reviewer who has just picked equivalence
    # looking at "Decision threshold", a prefilled 1.20 and a badge naming
    # where that 1.20 came from.
    #
    # Safe for the reason the per-N radio is: a question change is a
    # deliberate click on this tab, never something that happens while a box
    # is being typed into, so rebuilding the panel destroys no widget mid-edit.
    # And it cannot loop - the rebuilt radio pushes its own `selected` back to
    # input$clinical_question, the mirror writes the same value into
    # question_state(), and a reactiveVal set to the value it already holds
    # does not invalidate.
    #
    # THIS RENDER DOES NOT ASSUME IT RUNS AFTER THE CLEAR / RESEED OBSERVER
    # ABOVE. It used to - the comment here claimed the observer was created
    # earlier in step3_server() and therefore ran first in the flush - and that
    # premise is simply false: both this output and that observer depend on
    # question_state(), Shiny invalidates a reactive's dependents in the
    # lexicographic order of their context ids, and creation order does not
    # decide it. When this render won, it read the previous question's
    # threshold under isolate() and drew a filled box; the observer then set
    # the reactiveVals to NA and nothing invalidated this output a second time,
    # so the reviewer was left with a prefilled Non-inferiority threshold box
    # over a status line reading "No non-inferiority threshold is set" and a
    # disabled Next.
    #
    # The fix is the seed key, not an ordering: .abs_value() / .rel_value()
    # below offer a stored value only when the key it was stamped with names
    # the combination being rendered here, so a value belonging to another
    # question is never displayed whichever of the two runs first.
    question <- pma_clinical_question(question_state())
    # state$small_values is read REACTIVELY: the non-inferiority help names the
    # worse side, a one-sided test whose side the reviewer cannot see is a
    # silent exit (shiny/SPEC.md 2.3), and Step 2's direction radio is never
    # something that moves while a box on this tab is being typed into.
    copy <- step3_threshold_copy(question, sm,
                                 small_values = state$small_values)
    # Is the number in the threshold reactiveVals this render's own? It is
    # exactly when the key it was stamped with names the analysis AND the
    # question being rendered here. A mismatch means one of two things and both
    # have the same answer: the stored value was seeded for a different
    # analysis, or - the case that matters - the reviewer has just changed the
    # question and the clear / reseed observer has not run yet. Either way the
    # value is not this question's, so the seeders below fall through to the
    # prefill rule instead of displaying it.
    #
    # isolate(), like every other read of these reactiveVals here: a reactive
    # dependency would rebuild the panel on every keystroke and destroy the
    # widget being typed into. It is safe because the key changes only when the
    # analysis or the question does, and BOTH of those already invalidate this
    # output through state$ma / question_state() above.
    stored_is_this_questions <- identical(
      shiny::isolate(threshold_seed_key()),
      step3_threshold_seed_key(obj, question))
    # In the DISPLAYED unit, and on the whole-number grid the box offers.
    #
    # NULL rather than the suggestion whenever the question forbids a prefill.
    # NULL renders an empty box; NA renders value="NA", which is an invalid
    # number the browser shows as empty and then reports back as a change the
    # reviewer did not make - so an unusable suggestion returns NULL too.
    .abs_value <- function() {
      v <- shiny::isolate(threshold_abs_state())
      if (!stored_is_this_questions) v <- NA_real_
      if (!is.finite(v)) {
        if (!isTRUE(copy$prefill)) return(NULL)
        v <- sug$absolute1000
        if (!is.finite(v)) return(NULL)
      }
      step3_to_per(step3_quantise_per1000(v, per), per)
    }
    .rel_value <- function() {
      v <- shiny::isolate(threshold_state())
      if (stored_is_this_questions && is.finite(v)) return(v)
      if (!isTRUE(copy$prefill)) return(NULL)
      if (!is.finite(sug$relative)) return(NULL)
      round(sug$relative, 4)
    }
    # The heading of the Decision-threshold section. The source badge names
    # where a PREFILLED number came from, so the two margin questions drop it:
    # there is no source because there is no value, and a badge reading
    # "source: pmatools convention" over an empty box invites the reviewer to
    # believe the app has an opinion about their protocol's margin.
    .threshold_heading <- function() {
      if (isTRUE(copy$prefill)) {
        htmltools::tagList(copy$heading, .source_badge(src))
      } else {
        copy$heading
      }
    }
    # FIRST on the tab, above the Decision threshold on both branches, and
    # rendered INSIDE this renderUI rather than as a statically declared radio
    # in step3_ui(). Both halves of that are load-bearing:
    #
    #   - it is read first because it is the question the threshold answers.
    #     The box below it is labelled from it, may or may not be prefilled by
    #     it, and on two of the four questions is the claim being rated;
    #   - it is rendered here because this output depends on state$outcome_gen
    #     and step3_entries(), so the radio is destroyed and rebuilt from
    #     question_state() when the outcome changes. A statically declared
    #     radio would keep reporting the previous outcome's question while the
    #     next one was being rated.
    #
    # `selected` under isolate(), exactly as the threshold boxes seed
    # themselves: a reactive read would rebuild the panel inside the click
    # that set it.
    .question_block <- function() {
      .config_section(
        EDU_COPY$config_tab$question_section,
        shiny::radioButtons(
          "clinical_question", EDU_COPY$config_tab$question_label,
          choices = stats::setNames(
            PMA_CLINICAL_QUESTIONS,
            unname(EDU_COPY$config_tab$question_labels[
              PMA_CLINICAL_QUESTIONS])),
          selected = question),
        .config_note(EDU_COPY$config_tab$question_intro)
      )
    }

    if (is_binary) {
      htmltools::tagList(
        # Above the control-group risk on purpose: it qualifies every number
        # below it. See .rare_method_block().
        if (.rare_active()) {
          .rare_method_block(state$rare_primary_method,
                             state$rare$effect_scale %||% sm,
                             state$rare_diagnostics)
        },
        .question_block(),
        .control_risk_block(per),
        shiny::uiOutput("direction_echo"),
        shiny::uiOutput("question_margin_banner"),
        .config_section(
          .threshold_heading(),
          shiny::radioButtons("threshold_mode", "Threshold scale",
            choices = stats::setNames(
              c("absolute", "relative"),
              c(sprintf("Absolute (%s patients) - recommended",
                        step3_per_unit_label(per)),
                "Relative (ratio)")),
            selected = shiny::isolate(threshold_mode_state())),
          shiny::conditionalPanel(
            "input.threshold_mode == 'absolute'",
            # The existing sentence describes a threshold of clinical
            # importance ("the smallest difference that would change a
            # decision"), which is not what either margin is. The conversion
            # half of it applies to all four questions and is kept either way:
            # the box is in events, the rating is on the sm scale, and the
            # reviewer has to know which number the two are joined at.
            if (isTRUE(copy$prefill)) {
              .config_note(
                "The smallest difference in events ",
                step3_per_unit_label(per),
                " patients that would change a decision. Converted to the ",
                sm, " scale at the control-group risk above.")
            } else {
              htmltools::tagList(
                .config_note(copy$help),
                .config_note("Converted to the ", sm,
                             " scale at the control-group risk above."))
            },
            shiny::numericInput("threshold_abs",
              if (isTRUE(copy$prefill)) {
                sprintf("Threshold (events %s patients)",
                        step3_per_unit_label(per))
              } else {
                sprintf("%s (events %s patients)", copy$heading,
                        step3_per_unit_label(per))
              },
              value = .abs_value(), min = 0,
              max = step3_per_unit(per), step = 1),
            shiny::uiOutput("threshold_equiv")
          ),
          shiny::conditionalPanel(
            "input.threshold_mode == 'relative'",
            shiny::numericInput("threshold_ratio", copy$label,
              value = .rel_value(), min = 0, step = 0.01),
            .config_note(copy$help)
          )
        )
      )
    } else {
      htmltools::tagList(
        # The threshold comes FIRST on the continuous branch, ahead of the
        # presentation choice: it is the number the certainty rating turns on,
        # while the presentation only changes how the SoF displays the effect.
        # The old order put the responder conversion at the top of the tab,
        # which read as though converting were a step on the way to a rating.
        # The clinical question goes above even the threshold, for the reason
        # at .question_block().
        .question_block(),
        shiny::uiOutput("question_margin_banner"),
        .config_section(
          .threshold_heading(),
          shiny::numericInput("threshold_cont", copy$label,
            value = .rel_value(), min = 0, step = 0.01),
          .config_note(copy$help),
          .config_note(
            "The certainty rating reads this threshold whichever presentation ",
            "is chosen below: Imprecision compares the confidence interval ",
            "with it on the ", sm, " scale itself. ",
            if (identical(sm, "SMD") && isTRUE(copy$prefill)) {
              paste0("The 0.20 prefilled above is Core GRADE 6's own ",
                     "threshold for a small and important effect. ")
            } else "",
            "The responder conversion below changes only how the Summary of ",
            "Findings table presents the effect - it never reaches the ",
            "rating."),
          # Both of these describe a PREFILLED threshold of clinical
          # importance - what the suggested number means, and that a published
          # one is better. Neither is true of a margin: nothing was prefilled,
          # and the published value a reviewer should reach for is their own
          # protocol, which copy$help has already told them.
          if (!isTRUE(copy$prefill)) {
            NULL
          } else if (identical(sm, "SMD")) {
            htmltools::p(
              class = "pma-card-subtitle", style = "font-style: italic;",
              paste0(
                "Core GRADE 6 calls 0.2 a small important effect, then warns ",
                "that scepticism is appropriate: standardized mean ",
                "differences vary widely with how they are calculated."))
          } else {
            .config_note(
              "Prefilled at ",
              if (identical(sm, "MD")) "0.20 x the pooled SD" else "1.10",
              ". Replace it with a published threshold for this instrument ",
              "whenever one exists.")
          }
        ),
        shiny::uiOutput("direction_echo"),
        # isolate() for the same reason as the threshold seeds: a reactive read
        # would rebuild the panel on every keystroke in this very box.
        .responder_block(sm, shiny::isolate(responder_p0_state()))
      )
    }
  })
  shiny::outputOptions(output, "threshold_panel", suspendWhenHidden = FALSE)

  # The direction the pooled effect lies in, and the conversion the app
  # therefore uses. Read from state$ma, the Step 2 all-studies analysis: it
  # is the only analysis available before grade_meta() runs, and it is the
  # one Risk of Bias is assessed on. When Core GRADE 4 sends grade_meta()
  # off to refit on the low-risk subset and that refit flips the sign,
  # grade_obj() re-runs with the corrected direction (see there).
  .threshold_direction <- shiny::reactive(
    step3_threshold_direction(step3_pooled_te(state$ma)))

  # Which side of the absolute threshold is made EXACT by the conversion.
  #
  # grade_meta() takes one scalar threshold and judges against the symmetric
  # band +/- threshold_internal, so exactly one of the two sides can be exact
  # on the absolute scale (see .threshold_grade_args()). For three of the four
  # questions the side that matters is the side the pooled effect lies on -
  # that is the crossing the domains turn on, and .threshold_direction() is it.
  #
  # NON-INFERIORITY IS THE EXCEPTION, and it is a real one rather than a
  # tidiness: the margin is one-sided and the side it is tested on is the WORSE
  # side, which is not in general the side the effect lies on. An intervention
  # that comes out better than the comparator has its pooled effect on the
  # better side while the only threshold anyone is going to compare an interval
  # with sits on the other one - so converting where the effect lies makes the
  # exact number the one number the rating never reads.
  #
  # One reactive, read by .threshold_grade_args() (which rates), by
  # output$threshold_equiv and by threshold_summary() (which report what was
  # rated). Two derivations of this would let the screen name one exact side
  # and the rating use the other.
  .threshold_exact_direction <- shiny::reactive({
    if (!identical(question_state(), "non_inferiority")) {
      return(.threshold_direction())
    }
    if (.threshold_worse_sign(state$small_values) > 0) {
      "increase"
    } else {
      "decrease"
    }
  })

  output$threshold_equiv <- shiny::renderUI({
    obj <- state$ma
    if (is.null(obj)) return(NULL)
    sm <- .sm_of(obj) %||% "OR"
    per <- display_per_state()
    # The reactiveVals, not input$: the boxes now carry the DISPLAYED unit
    # while step3_ard_equivalence() works per-1,000, and the mirror observers
    # above keep the states current on every keystroke anyway. Reading both
    # would mix two scales in one call.
    ta <- threshold_abs_state()
    tb <- threshold_baseline_state()
    eq <- step3_ard_equivalence(sm, ta, tb)
    if (is.null(eq)) {
      return(htmltools::p(
        class = "pma-card-subtitle", style = "font-style: italic;",
        sprintf(paste0(
          "Threshold plus control-group risk must be positive and stay below ",
          "%s to convert."),
          format(step3_per_unit(per), big.mark = ","))))
    }
    dir <- step3_directed_threshold(eq, .threshold_exact_direction())
    ln  <- .equiv_lines(eq, dir, per)
    .exact_first <- identical(dir$exact_side %||% "increase", "decrease")
    # Body copy under the box it is derived from, NOT a bordered block. It used
    # to sit on a solid ground behind a 4px left accent - the wizard question's
    # costume (shiny/SPEC.md 3.4.13) - which made the one thing on the tab with
    # nothing to answer the heaviest thing on it. There is no decision in these
    # numbers: every one of them follows from the threshold typed directly
    # above. Position says where it comes from; decoration would only say
    # "answer me".
    htmltools::div(
      style = paste0(
        "padding: 0.15rem 0 0.35rem; margin: 0.25rem 0 0.5rem; ",
        "font-size: 0.85rem;"),
      # The exact side is emboldened, so the reader can see at a glance which
      # of the two the judgments are anchored to.
      htmltools::div(if (.exact_first) ln$up else htmltools::strong(ln$up)),
      htmltools::div(if (.exact_first) htmltools::strong(ln$dn) else ln$dn),
      htmltools::div(
        style = "margin-top: 0.35rem;",
        sprintf("On other scales, the increase side is RR %.3f / OR %.3f.",
                eq$rr_up, eq$or_up)),
      # Only when the requested direction could not be honoured. The
      # derivation that used to sit here is gone (see .equiv_lines()); this is
      # the one sentence of it that reports something the reviewer cannot work
      # out from the two lines above.
      if (length(ln$caveat)) {
        htmltools::div(
          style = paste0("margin-top: 0.35rem; font-style: italic; ",
                         "color: hsl(var(--muted-foreground));"),
          ln$caveat)
      }
    )
  })
  shiny::outputOptions(output, "threshold_equiv", suspendWhenHidden = FALSE)

  # Human-readable summary of the active threshold (for read-only blocks).
  # Returns a list so the read-only block can show the same two-direction
  # wording as output$threshold_equiv rather than a third variant.
  threshold_summary <- shiny::reactive({
    obj <- state$ma
    if (is.null(obj)) {
      return(list(head = "No threshold set - run the analysis first.",
                  lines = character()))
    }
    sm <- .sm_of(obj) %||% "OR"
    per <- display_per_state()
    if (step3_is_binary_outcome(obj, input$outcome_type) &&
        identical(threshold_mode_state(), "absolute")) {
      ta <- threshold_abs_state()
      tb <- threshold_baseline_state()
      if (!is.finite(ta) || ta <= 0) {
        return(list(head = "Absolute threshold not set yet.",
                    lines = character()))
      }
      eq <- step3_ard_equivalence(sm, ta, tb)
      if (is.null(eq)) {
        return(list(head = sprintf(
          "Absolute threshold: %s (control-group risk missing or invalid)",
          step3_per_label(ta, per)), lines = character()))
      }
      dir <- step3_directed_threshold(eq, .threshold_exact_direction())
      ln  <- .equiv_lines(eq, dir, per)
      return(list(
        head = sprintf(
          "Absolute threshold: %s at a control-group risk of %s",
          step3_per_label(ta, per), step3_per_label(tb, per)),
        lines = c(ln$up, ln$dn),
        approx = ln$caveat))
    }
    th <- threshold_state()
    if (!is.finite(th)) {
      return(list(head = "Threshold not set yet.", lines = character()))
    }
    list(head = sprintf("Threshold: %s = %g", sm, th), lines = character())
  })
  threshold_summary_text <- shiny::reactive(threshold_summary()$head)

  # Read-only threshold display inside RoB / Inconsistency / Imprecision.
  #
  # `detail = FALSE` prints the head line alone, and all three domains take it
  # as of 0.5.1. The equivalence block below it says what the absolute
  # threshold becomes on the analysis scale in each direction, and which of the
  # two conversions is exact: a derivation, not an answer. Risk of Bias
  # compares two pooled estimates against the band and Inconsistency reads a
  # zone tally the algorithm has already computed; on neither does a reviewer
  # do anything with the numbers.
  #
  # Imprecision used to pass `detail = TRUE`, on the argument that Core GRADE
  # 2's two-level rule tests the interval against the important-benefit AND
  # important-harm thresholds by eye, so both bounds and the residual-asymmetry
  # caveat had to be on screen. That is true of the RULE and was still wrong
  # for this BOX: `output$impre_evaluation` right below already renders the
  # interval against the thresholds and states the verdict, so the box was
  # showing a reviewer the arithmetic behind an answer they were about to be
  # given. Three tabs, three identical boxes, is also one less thing to read.
  # `detail` stays a parameter because the argument for the long form is about
  # a specific tab and could win again.
  #
  # The trailing "change it in the Configuration tab" sentence is now the tab's
  # own name, as a link. One id prefix per domain: all seven tab panels live in
  # the DOM at once, so three copies of one actionLink id would collide.
  .render_threshold_readonly <- function(domain = NULL, detail = TRUE) {
    ts <- threshold_summary()
    htmltools::div(
      style = paste0(
        "padding: 0.5rem 0.75rem; background: #f9f9f9; ",
        "border: 1px solid #e5e5e5; border-radius: 6px; margin: 0.5rem 0;"),
      htmltools::p(style = "margin: 0; font-size: 0.9rem;",
        htmltools::strong(ts$head)),
      if (isTRUE(detail) && length(ts$lines)) {
        htmltools::div(
          style = paste0("margin: 0.25rem 0 0; font-size: 0.85rem; ",
                         "color: hsl(var(--muted-foreground));"),
          lapply(ts$lines, htmltools::div))
      },
      if (isTRUE(detail) && length(ts$approx %||% character())) {
        htmltools::div(
          style = paste0("margin: 0.35rem 0 0; font-size: 0.85rem; ",
                         "font-style: italic; ",
                         "color: hsl(var(--muted-foreground));"),
          ts$approx)
      },
      htmltools::p(
        class = "pma-card-subtitle",
        style = "margin: 0.25rem 0 0;",
        pma_domain_jump_links("threshold",
                              paste0("threshold_block_jump_", domain, "_"),
                              before = "Set in ", after = "."))
    )
  }
  output$threshold_block_rob   <-
    shiny::renderUI(.render_threshold_readonly("rob",   detail = FALSE))
  output$threshold_block_inco  <-
    shiny::renderUI(.render_threshold_readonly("inco",  detail = FALSE))
  output$threshold_block_impre <-
    shiny::renderUI(.render_threshold_readonly("impre", detail = FALSE))
  shiny::outputOptions(output, "threshold_block_rob",   suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "threshold_block_inco",  suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "threshold_block_impre", suspendWhenHidden = FALSE)

  # The observers behind those links, beside the message they belong to (the
  # same pattern as cert_jump_* below).
  for (.block_domain in c("rob", "inco", "impre")) {
    local({
      jump_id <- paste0("threshold_block_jump_", .block_domain, "_threshold")
      shiny::observeEvent(input[[jump_id]], {
        shiny::updateTabsetPanel(session, "grade_tabs",
                                 selected = PMA_DOMAIN_LABELS[["threshold"]])
      }, ignoreInit = TRUE)
    })
  }

  # grade_meta() threshold arguments derived from the active mode.
  # Gated on the outcome type, matching output$threshold_panel: a binary
  # outcome analysed as something other than OR / RR still has an absolute
  # threshold to convert.
  #
  # For a binary outcome with an absolute threshold the app converts to the
  # ratio scale ITSELF and passes threshold_scale = "ratio", rather than
  # handing pmatools the ARD. threshold_scale = "ard" always converts on the
  # increase side (T = ratio implied by p0 + ard) and every domain then judges
  # against the symmetric band +/- log(T), whose decrease side 1 / T is not
  # the ratio implied by p0 - ard. Converting in the direction the pooled
  # effect actually lies makes the comparison that decides each judgment exact
  # on the absolute scale, which is the scale Core GRADE 7 puts the threshold
  # on. `direction`, `dir` and `note` are carried along so grade_obj() can
  # detect a refit-induced flip and rebuild the provenance note that
  # threshold_scale = "ratio" no longer gets from pmatools.
  #
  # `te_point` overrides the direction source; it defaults to the Step 2
  # all-studies analysis.
  #
  # Falls back to the previous threshold_scale = "ard" call whenever the app
  # cannot do the conversion (control-group risk missing or out of range), so
  # pmatools' own validation and error messages still apply there.
  .threshold_grade_args <- function(obj, te_point = NULL) {
    sm <- .sm_of(obj) %||% "OR"
    if (step3_is_binary_outcome(obj, shiny::isolate(input$outcome_type)) &&
        identical(threshold_mode_state(), "absolute")) {
      ta <- threshold_abs_state()
      tb <- threshold_baseline_state()
      if (is.finite(ta) && ta > 0) {
        base <- if (is.finite(tb) && tb > 0 && tb < 1000 &&
                    (tb + ta) < 1000) tb / 1000 else NULL
        # A one-sided margin is converted on the WORSE side, not on the side
        # the pooled effect lies on: those two differ, and only one of them is
        # a side the rating ever compares an interval with. See
        # .threshold_exact_direction(), which is also what the on-screen
        # conversion reads, so the note below describes the conversion that was
        # rated. `te_point` still overrides the direction for the other three
        # questions, which is what lets grade_obj() detect a refit-induced
        # flip; a worse side does not flip when the estimate does.
        direction <- if (identical(question_state(), "non_inferiority")) {
          .threshold_exact_direction()
        } else {
          step3_threshold_direction(
            if (is.null(te_point)) step3_pooled_te(obj) else te_point)
        }
        dir <- step3_directed_threshold(step3_ard_equivalence(sm, ta, tb),
                                        direction)
        if (!is.null(dir) && is.finite(dir$ratio) && dir$ratio > 1) {
          return(list(threshold          = dir$ratio,
                      threshold_scale    = "ratio",
                      threshold_baseline = NULL,
                      direction          = direction,
                      dir                = dir,
                      note               = step3_threshold_note(dir)))
        }
        return(list(threshold          = ta / 1000,
                    threshold_scale    = "ard",
                    threshold_baseline = base,
                    direction          = NULL, dir = NULL, note = NULL))
      }
      return(list(threshold = NULL, threshold_scale = "auto",
                  threshold_baseline = NULL,
                  direction = NULL, dir = NULL, note = NULL))
    }
    th <- threshold_state()
    list(
      threshold = if (is.numeric(th) && !is.na(th) && th > 0) th else NULL,
      threshold_scale    = "auto",
      threshold_baseline = NULL,
      direction = NULL, dir = NULL, note = NULL
    )
  }

  # ----- OIS default values -----
  # The OIS baseline is no longer a second, independently computed crude
  # ratio: it IS the Configuration control-group risk, shown read-only, so
  # the two cannot disagree. grade_obj() passes the same number as ois_p0.
  output$ois_p0_ui <- shiny::renderUI({
    tb <- threshold_baseline_state()
    htmltools::div(
      style = paste0(
        "padding: 0.5rem 0.75rem; background: #f9f9f9; ",
        "border: 1px solid #e5e5e5; border-radius: 6px; margin: 0.5rem 0;"),
      htmltools::p(style = "margin: 0; font-size: 0.9rem;",
        htmltools::strong(
          if (is.finite(tb)) {
            sprintf("Control-group event rate for the OIS: %.4f (%s)",
                    tb / 1000, step3_per_label(tb, display_per_state()))
          } else {
            "Control-group event rate for the OIS: not set"
          })),
      htmltools::p(class = "pma-card-subtitle", style = "margin: 0.25rem 0 0;",
        "Taken from the Configuration tab, where it is set once. Change it ",
        "there.")
    )
  })
  shiny::outputOptions(output, "ois_p0_ui", suspendWhenHidden = FALSE)

  # Control-group risk as a proportion, for grade_meta(ois_p0 = ).
  ois_p0_value <- shiny::reactive({
    tb <- threshold_baseline_state()
    if (is.finite(tb) && tb > 0 && tb < 1000) tb / 1000 else NULL
  })

  # The modest relative risk reduction the binary OIS is powered to detect.
  # Core GRADE 2 names 20 percent and 25 percent; the radio offers both and
  # 0.20 is pmatools' default. "threshold" (pmatools 0.11.0) passes through as
  # the string; see step3_ois_rrr_value() in R/step3_imprecision.R.
  ois_rrr_value <- shiny::reactive(step3_ois_rrr_value(input$ois_rrr))

  # The threshold-powered OIS, read back. The alternative rate is the
  # package's own (the `ois_target_rate` fact of the rating), never a second
  # derivation here: the ARD / ratio / odds cases are the package's to tell
  # apart.
  .ois_rrr_threshold_equiv <- function() {
    note <- function(...) {
      htmltools::p(class = "pma-card-subtitle", style = "margin: 0.25rem 0;",
                   paste0(...))
    }
    if (is.null(.threshold_grade_args(state$ma)$threshold)) {
      return(note("This question sets no threshold, so the OIS is powered ",
                  "against the 20 percent modest relative risk reduction ",
                  "instead."))
    }
    g     <- grade_obj()
    # The threshold asked for a rate outside (0, 1) and the rating was re-run
    # at the default RRR. Amber, like output$large_effect_rationale_msg: the
    # reviewer's choice is not in force and has to be answered.
    fallback <- if (is.null(g)) NULL else
      attr(g, STEP3_OIS_FALLBACK_ATTR, exact = TRUE)
    if (!is.null(fallback)) {
      return(htmltools::div(
        class = "pma-ois-threshold-fallback",
        style = paste0("padding: 0.5rem 0.75rem; margin: 0.25rem 0 0.5rem; ",
                       "background: ", PMA_ALERT_BG, "; color: ",
                       PMA_ALERT_FG, "; border-radius: 4px; ",
                       "font-size: 0.85rem;"),
        step3_ois_threshold_fallback_message(fallback, display_per_state())))
    }
    facts <- if (is.null(g)) NULL else g$domain_facts[["Imprecision"]]
    rate  <- if (is.data.frame(facts)) {
      facts$numeric[facts$key %in% "ois_target_rate"]
    } else numeric(0)
    tb  <- threshold_baseline_state()
    per <- display_per_state()
    htmltools::div(
      style = "padding: 0.15rem 0 0.35rem; margin: 0.25rem 0 0.5rem; font-size: 0.85rem;",
      htmltools::p(style = "margin: 0;", htmltools::strong(paste0(
        "Powered against the Threshold set on the Configuration tab, in the ",
        "direction of benefit, instead of a fixed relative risk reduction."))),
      if (length(rate) == 1L && is.finite(rate) && is.finite(tb)) {
        htmltools::p(style = "margin: 0.25rem 0 0;", sprintf(
          "Control-group risk %s -> alternative rate %s, as rated.",
          step3_per_label(tb, per), step3_per_label(1000 * rate, per)))
      } else {
        htmltools::p(style = "margin: 0.25rem 0 0;", paste0(
          "The alternative rate appears here once the domain is rated. ",
          "Core GRADE 2's own default input remains the modest RRR."))
      }
    )
  }

  # The RRR read on the absolute scale, so the OIS target can be compared
  # with the Configuration threshold in the same units. The control-group
  # risk is the one the Configuration tab established; it is not recomputed
  # here.
  output$ois_rrr_equiv <- shiny::renderUI({
    rrr <- ois_rrr_value()
    if (identical(rrr, PMA_OIS_RRR_FROM_THRESHOLD)) {
      return(.ois_rrr_threshold_equiv())
    }
    tb  <- threshold_baseline_state()
    if (!is.finite(tb) || tb <= 0 || tb >= 1000) {
      return(htmltools::p(
        class = "pma-card-subtitle", style = "font-style: italic;",
        paste0("Set a control-group risk on the Configuration tab to see the ",
               "absolute-scale equivalent of this relative risk reduction.")))
    }
    # Which way the modest RRR moves the rate is the package's decision, not a
    # second one taken here: .ois_target_increase() is vendored with the rest
    # of R/, so the echo and assess_imprecision() cannot disagree.
    dirn <- .ois_target_increase(state$small_values, step3_pooled_te(state$ma))
    up   <- isTRUE(dirn$increase)
    per  <- display_per_state()
    # Round the control-group risk before applying the RRR so the three
    # displayed numbers add up; the calculation itself uses the unrounded
    # rate (ois_p0 = threshold baseline / 1,000).
    p0d <- round(tb)
    p1d <- round(p0d * (if (up) 1 + rrr else 1 - rrr))
    p1d <- min(max(p1d, 0), 1000)
    dif <- abs(p0d - p1d)
    # Body copy, for the same reason as output$threshold_equiv above: this is
    # the RRR of the box beside it read on the absolute scale, and the reviewer
    # answers nothing with it. Only a block that must be answered wears the
    # accent (shiny/SPEC.md 3.4.13).
    htmltools::div(
      style = paste0(
        "padding: 0.15rem 0 0.35rem; margin: 0.25rem 0 0.5rem; ",
        "font-size: 0.85rem;"),
      htmltools::p(style = "margin: 0;",
        htmltools::strong(sprintf(
          "Relative risk %s %.0f%% = %s -> %s (%s %s)",
          if (up) "increase" else "reduction", 100 * rrr,
          step3_per_label(p0d, per), step3_per_label(p1d, per),
          step3_per_label(dif, per), if (up) "more" else "fewer"))),
      # The parameters, because they are what the OIS is; and the warning that
      # this is not the decision threshold, because the two are both rates on
      # the same scale and a reviewer WILL read one for the other.
      htmltools::p(style = "margin: 0.25rem 0 0;",
        sprintf(paste0("Powered at alpha 0.05 and beta 0.20 from the ",
                       "control-group risk of %s. Not the decision ",
                       "threshold."),
                step3_per_label(tb, per))),
      htmltools::p(style = "margin: 0.25rem 0 0;", dirn$reason, ".")
      # The Core GRADE 2 verbatim quotation that sat here in a <details> is
      # deleted. Its own comment said it: provenance of the two RRR values,
      # not something the reviewer answers. A <details> is for content.
    )
  })
  shiny::outputOptions(output, "ois_rrr_equiv", suspendWhenHidden = FALSE)

  # Inline, under the textarea it is about: the notification alone vanishes
  # after six seconds, and the rating meanwhile reads as though the judgment
  # had been accepted.
  output$large_effect_rationale_msg <- shiny::renderUI({
    res <- step3_large_effect_args(input$large_effect,
                                   input$large_effect_rationale)
    if (!isTRUE(res$blocked)) return(NULL)
    htmltools::div(
      class = "pma-large-effect-blocked",
      style = paste0("padding: 0.5rem 0.75rem; margin: 0.25rem 0 0.5rem; ",
                     "background: ", PMA_ALERT_BG, "; color: ", PMA_ALERT_FG,
                     "; border-radius: 4px; font-size: 0.85rem;"),
      step3_large_effect_blocked_message(input$large_effect))
  })
  shiny::outputOptions(output, "large_effect_rationale_msg",
                       suspendWhenHidden = FALSE)

  # What the CI-ratio radios resolved to, read off the rating, so "Rule-set
  # default" is never a setting the reviewer has to look up.
  output$ci_ratio_settings_line <- shiny::renderUI({
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    line <- step3_ci_ratio_settings_sentence(g$imprecision_settings)
    if (is.null(line)) return(NULL)
    htmltools::p(class = "pma-card-subtitle", style = "margin: 0.25rem 0;",
                 line)
  })
  shiny::outputOptions(output, "ci_ratio_settings_line",
                       suspendWhenHidden = FALSE)

  output$ois_sd_ui <- shiny::renderUI({
    # The rated analysis: after a low-RoB refit the pooled SD of the low
    # risk of bias studies. Safe to follow the refit: the OIS feeds only
    # Imprecision, and the refit is decided by Risk of Bias, which never
    # reads it. (The control-group risk cannot follow it the same way - see
    # pma_analysis_set_banner().)
    obj <- presented_ma() %||% state$ma
    # The OIS formula is 2(z_a+z_b)^2 sigma^2 / delta^2, so sigma and the
    # threshold have to be on the same scale. An SMD threshold is already in
    # within-study SD units, which makes sigma 1; prefilling the raw pooled SD
    # there squared a number that does not belong in the formula at all. MD and
    # RoM stay on the pooled SD, where the threshold is on the raw scale.
    is_smd <- identical(.sm_of(obj) %||% "", "SMD")
    val <- if (is.null(obj)) {
      NA
    } else if (is_smd) {
      1
    } else {
      sd_pooled <- tryCatch(compute_pooled_sd(obj),
                            error = function(e) NULL)
      if (!is.null(sd_pooled) && is.finite(sd_pooled) && sd_pooled > 0) {
        round(sd_pooled, 4)
      } else NA
    }
    label <- if (is_smd) {
      paste0("SD for OIS (1: the SMD is already expressed in SD units, so ",
             "the threshold above is standardized)")
    } else {
      "Pooled SD for OIS (auto from data)"
    }
    shiny::numericInput("ois_sd", label, value = val, min = 0, step = 0.1)
  })
  # Inside a conditionalPanel keyed on input$outcome_type, so it is hidden
  # whenever the analysis is binary -- and a suspended output never runs, which
  # left input$ois_sd NULL on the continuous path this widget exists to serve.
  shiny::outputOptions(output, "ois_sd_ui", suspendWhenHidden = FALSE)

  # Which side of the binary low/high split "some concerns" (and, through the
  # "*" default of the rob vector, an unrated study) falls on. Reviewer
  # choice; "high" until the radio group reports in, so the first render
  # matches the documented default rather than the vendored one.
  #
  # The mirror in state is what makes the choice survive a rebuild of the Step
  # 3 body. It is also the fallback here: between a rebuild and the rebuilt
  # radio reporting its value there is a window in which input$ is NULL, and
  # falling back to the bare "high" in that window would rate one pass of the
  # domains against the opposite convention.
  .rob_some_concerns_setting <- function() {
    v <- input$rob_some_concerns
    if (is.null(v) || length(v) != 1L || !v %in% c("low", "high")) {
      v <- state$rob_some_concerns
    }
    if (is.null(v) || length(v) != 1L || !v %in% c("low", "high")) "low" else v
  }

  shiny::observeEvent(input$rob_some_concerns, {
    v <- input$rob_some_concerns
    if (length(v) == 1L && v %in% c("low", "high")) state$rob_some_concerns <- v
  }, ignoreInit = FALSE)

  # The rule set (R/step3_threshold.R). Same input-then-mirror fallback as the
  # "some concerns" fold above, for the same rebuild window.
  .rule_set_setting <- function() {
    v <- input$rule_set
    if (is.null(v) || !v %in% STEP3_RULE_SET_CHOICES) v <- state$rule_set
    step3_rule_set_value(v)
  }

  # A CHANGE of rule set moves the "some concerns" radio to the fold that set
  # implies (0.5.x: high; the Guide: low). Only a change: a rebuilt Step 3 body
  # reports the mirrored value back, which must not undo a reviewer who chose
  # the legacy set and then moved the radio back to "low" by hand.
  shiny::observeEvent(input$rule_set, {
    v <- step3_rule_set_value(input$rule_set)
    if (identical(v, step3_rule_set_value(state$rule_set))) return()
    state$rule_set <- v
    fold <- step3_rule_set_some_concerns(v)
    state$rob_some_concerns <- fold
    shiny::updateRadioButtons(session, "rob_some_concerns", selected = fold)
  }, ignoreInit = TRUE)

  .study_covariate <- function(labels, col, default = NA_character_) {
    labels <- as.character(labels)
    source <- NULL
    rt <- state$rob_table
    if (!is.null(rt) && col %in% names(rt)) {
      source <- rt[, c("studlab", col), drop = FALSE]
    } else {
      study_data <- state$data
      if (!is.null(study_data) && col %in% names(study_data)) {
        first_per_study <- !duplicated(study_data$studlab)
        source <- study_data[first_per_study, c("studlab", col), drop = FALSE]
      }
    }
    if (is.null(source)) return(NULL)
    lookup <- as.character(source[[col]])
    names(lookup) <- as.character(source$studlab)
    out <- unname(lookup[labels])
    if (!is.null(default)) out[is.na(out) | !nzchar(trimws(out))] <- default
    out
  }

  # Non-empty scalar select value or NULL.
  .sel_val <- function(id) {
    v <- input[[id]]
    if (is.null(v) || length(v) == 0 || !nzchar(v)) NULL else v
  }
  # Trimmed non-empty rationale text or NULL.
  .rat_val <- function(id) {
    v <- input[[id]]
    if (is.null(v) || length(v) == 0) return(NULL)
    v <- trimws(as.character(v)[1])
    if (nzchar(v)) v else NULL
  }
  # Resolve an override select + its mandatory rationale. Returns
  # list(value=, rationale=); value is NULL (override ignored, with a
  # notification) while the rationale is missing, so grade_meta() can
  # never see a rationale-less override (v0.4.0 would abort).
  .override_or_ignore <- function(sel_id, rat_id, domain_label) {
    sel <- .sel_val(sel_id)
    if (is.null(sel)) return(list(value = NULL, rationale = NULL))
    rat <- .rat_val(rat_id)
    if (is.null(rat)) {
      shiny::showNotification(
        sprintf(paste0("%s: override ignored - a written rationale is ",
                       "required for manual overrides."), domain_label),
        id = paste0(sel_id, "_rationale_missing"),
        type = "warning", duration = 6)
      return(list(value = NULL, rationale = NULL))
    }
    list(value = sel, rationale = rat)
  }

  # ----- Indirectness subdomains (Core GRADE Guide Fig 8-2) ---------------
  # The four PICO answers, shaped as the data frame grade_meta() documents
  # for indirectness_subdomains: one row per subdomain, `subdomain` and
  # `judgment` required, `target` / `evidence` optional and display-only,
  # `rationale` the Outcome row's reason for a very close surrogate.
  # NULL while nothing has been answered, so an unanswered domain falls back
  # to the scalar path rather than asserting four "do not rate down" answers.
  # A pre-Fig-8-2 value is upgraded on the way in, so the table can never be
  # sent a legacy answer the radio no longer offers.
  #
  # The Outcome answer goes through step3_indir_outcome_effective() first, so
  # a "very close" surrogate with no reason is sent as "surrogate_close".
  # Everything downstream - the fold, the override gate, the subdomain table,
  # the flowchart - reads this reactive, so they all see the answer actually
  # sent rather than the one on the radio.
  indir_outcome_resolved <- shiny::reactive({
    step3_indir_outcome_effective(
      step3_indir_upgrade_answer("indir_outcome", input$indir_outcome),
      input$indir_outcome_rationale)
  })
  indir_subdomains <- shiny::reactive({
    ans <- vapply(STEP3_INDIR_SUBDOMAINS, function(id) {
      v <- step3_indir_upgrade_answer(id, input[[id]])
      if (is.null(v) || length(v) != 1L || is.na(v) || !nzchar(v)) {
        NA_character_
      } else as.character(v)
    }, character(1))
    outcome   <- indir_outcome_resolved()
    rationale <- rep(NA_character_, length(ans))
    if (!is.na(ans[["Outcome"]])) {
      ans[["Outcome"]]       <- outcome$judgment
      rationale[names(ans) == "Outcome"] <- outcome$rationale
    }
    keep <- !is.na(ans) & ans %in% STEP3_INDIR_ANSWERS
    if (!any(keep)) return(NULL)
    data.frame(
      subdomain = names(STEP3_INDIR_SUBDOMAINS)[keep],
      judgment  = unname(ans[keep]),
      rationale = rationale[keep],
      stringsAsFactors = FALSE
    )
  })

  # Beside the reason box, visible only while "very close" is selected
  # (the conditionalPanel in step3_ui()): says what is being sent instead.
  output$indir_outcome_fallback_note <- shiny::renderUI({
    if (!isTRUE(indir_outcome_resolved()$fell_back)) return(NULL)
    htmltools::p(class = "pma-card-subtitle", style = "color: #8a6d1f;",
                 htmltools::strong(
                   EDU_COPY$domains$indirectness$very_close_fallback))
  })

  # Worst case across the answered subdomains. Mirrors the symmetric fold
  # pmatools applies (.indirectness_worst_case), so the app can tell a
  # restatement of the automatic judgment (no rationale needed) from a real
  # override (rationale required) without a second grade_meta() call. The fold
  # itself is step3_indir_worst_case() (R/step3_threshold.R) - pure, and
  # tested against the level vocabulary its predecessor here had fallen out
  # of step with.
  indir_worst_case <- shiny::reactive({
    sd <- indir_subdomains()
    if (is.null(sd)) return(NULL)
    step3_indir_worst_case(unname(STEP3_INDIR_ANSWER_TO_LEVEL[sd$judgment]))
  })

  # The rationale gate the overall radio's conditionalPanel reads, and the
  # sentence beside it that says which of the two judgments is in force.
  # Assigning a reactive to an output is what makes it readable from a
  # conditionalPanel condition; suspendWhenHidden = FALSE because the panel it
  # gates starts hidden and a suspended output never evaluates.
  indir_override_active <- shiny::reactive({
    step3_indir_rationale_required(input$indirectness, indir_worst_case())
  })
  output$indir_override_active <- indir_override_active
  shiny::outputOptions(output, "indir_override_active",
                       suspendWhenHidden = FALSE)

  output$indir_override_note <- shiny::renderUI({
    worst <- indir_worst_case() %||% STEP3_INDIR_DEFAULT_LEVEL
    sel   <- .sel_val("indirectness")
    if (is.null(sel)) return(NULL)
    if (!indir_override_active()) {
      return(htmltools::p(
        class = "pma-card-subtitle",
        sprintf(paste0("This restates the worst case of the four answers ",
                       "above (%s). Nothing is overridden."),
                pma_judgment_label(worst))))
    }
    # The rating only takes effect once the reason is written: grade_obj()
    # drops a rationale-less override rather than sending grade_meta() one it
    # would abort on. Saying so here is the difference between a reviewer
    # believing their rating is in force and knowing that it is not yet.
    in_force <- if (is.null(.rat_val("indir_rationale"))) {
      sprintf(paste0("Until a reason is written below, %s (the fold) is what ",
                     "the domain is rated on."),
              pma_judgment_label(worst))
    } else {
      sprintf("%s is what the domain is rated on.",
              pma_judgment_label(sel))
    }
    htmltools::p(
      class = "pma-card-subtitle",
      sprintf(paste0("This departs from the worst case of the four answers ",
                     "above (%s). "),
              pma_judgment_label(worst)),
      in_force)
  })

  # ----- The grade_meta() argument blocks ---------------------------------
  # One plain closure per domain, deliberately NOT shiny::reactive(). They are
  # called from inside grade_obj()'s reactive body, so every input$ they read
  # registers as a dependency of grade_obj() exactly as it did when all of this
  # was one block. Wrapping them in reactive() would give each its own node in
  # the invalidation graph, which is a different graph.
  #
  # Each returns the arguments it owns, named and in the order grade_meta()
  # takes them, so grade_obj() can splice the blocks with c() and hand
  # do.call() the same list it always did. The order the blocks are CALLED in
  # is grade_obj()'s business and is not c()'s order: .override_or_ignore() and
  # the indirectness branch below show a notification when a rationale is
  # missing, so the domains have to be resolved in the order the reviewer
  # meets them on the tab.

  # --- Risk of bias: per-study vector, or scalar override + rationale ---
  .rob_grade_args <- function(obj) {
    rob_arg <- .study_covariate(.study_labels_for_grade(obj), "rob", default = "*")
    rob_rationale <- NULL
    rob_ov <- .override_or_ignore("rob_override", "rob_override_rationale",
                                  "Risk of Bias")
    if (!is.null(rob_ov$value)) {
      rob_arg       <- rob_ov$value
      rob_rationale <- rob_ov$rationale
    }
    # Manual answers to the two Fig 7-2 decision nodes. Not sent while the
    # scalar override is in force (it bypasses the flowchart, and grade_meta()
    # would abort on the combination), nor without the rationale.
    flow <- pma_rob_flowchart_args(
      input$rob_dominated_answer, input$rob_substantial_answer,
      input$rob_flowchart_rationale, bypassed = !is.null(rob_ov$value))
    if (identical(flow$status, "rationale_missing")) {
      shiny::showNotification(
        paste0("Risk of Bias: manual flowchart answer ignored - a written ",
               "rationale is required."),
        id = "rob_flowchart_rationale_missing", type = "warning",
        duration = 6)
    } else if (identical(flow$status, "bypassed")) {
      shiny::showNotification(
        paste0("Risk of Bias: the manual flowchart answers are not used ",
               "while the overall judgment is overridden."),
        id = "rob_flowchart_bypassed", type = "message", duration = 6)
    }
    # .rob_some_concerns_setting() used to be called down in the argument list,
    # after the other four domains had been resolved. It is a pure read of
    # input$/state$ with no notification, so reading it here changes nothing
    # but the line it sits on.
    c(list(
      rob                      = rob_arg,
      rob_rationale            = rob_rationale,
      # Where the low/high boundary falls. The app defaults to "high" (only
      # studies explicitly rated low are low), not the vendored default
      # "low"; unrated studies normalise to 'some concerns' (the "*" default
      # of rob_arg above) and so follow the same side. Core GRADE 4 endorses
      # the binary split but leaves the boundary open, so it is a reviewer
      # choice, exposed on the tab.
      rob_some_concerns        = .rob_some_concerns_setting()
      # rob_direction_check is deliberately NOT passed either: grade_meta()
      # defaults it from rule_set (TRUE under the 0.5.x set), and passing it
      # would override that. rule_set itself is spliced in by grade_obj().
      # rob_inflation_threshold is deliberately NOT passed. The app used to
      # expose it as a slider; it is a pmatools convention rather than a Core
      # GRADE 4 rule, and a reviewer had no basis on which to move it. The
      # package default PMA_ROB_INFLATION_THRESHOLD (R/domain_rob.R) now
      # applies unconditionally, and export_bundle() writes that same value
      # into the bundled analysis.R. Not naming the number here is the point:
      # it moved from 0.10 to 0.20 in 0.5.1 and the app followed for free.
      # rob_subgroup_alpha (0.12.0) is not passed for the same reason.
    ),
    # Only the names actually set, so pma_grade_arg_specs() emits nothing
    # for a node left on Auto.
    flow$args)
  }

  # --- Inconsistency: scalar override + rationale, or manual flowchart ---
  .incon_grade_args <- function() {
    incon_ov <- .override_or_ignore("incon_override",
                                    "incon_override_rationale",
                                    "Inconsistency")
    # Step 3 is the one node no algorithm can reach (subgroup credibility),
    # so it is still asked, and since pmatools 0.5.1 the AUTO path reads it.
    subgroup_expl <- if (!is.null(input$subgroup_explained) &&
                         length(input$subgroup_explained) > 0 &&
                         nzchar(input$subgroup_explained)) input$subgroup_explained else NULL

    list(
      inconsistency            = incon_ov$value,
      inconsistency_rationale  = incon_ov$rationale,
      # inconsistency_ci_diff and inconsistency_threshold_side are never sent.
      # Both are DERIVED by .auto_inconsistency() - Step 1 from the I-squared
      # surrogate, Step 2 from the zone tally over the study estimates - and
      # supplying either switched the domain onto the manual path, which then
      # aborted unless the other was supplied too. The two widgets are gone
      # from the tab and the zone tally is surfaced as facts instead.
      inconsistency_ci_diff            = NULL,
      inconsistency_threshold_side     = NULL,
      inconsistency_subgroup_explained = subgroup_expl
    )
  }

  # --- Indirectness: the four Core GRADE 5 subdomain answers, plus an
  # optional scalar override of their worst-case fold.
  #
  # `indirectness` MUST be NULL - not "not_serious" - whenever no override is
  # intended: grade_meta() reads any non-NULL scalar alongside a subdomain
  # table as a manual override and demands indirectness_rationale for it.
  # With no subdomain answers the scalar path is unchanged and "not_serious"
  # is the safe default; the confirmation gate (not an error) is what tells
  # the user the domain is still unassessed.
  .indir_grade_args <- function() {
    indir_sub       <- indir_subdomains()
    indir_worst     <- indir_worst_case()
    # Same wording and id pattern as the other rationale gates: the answer
    # was not dropped, it was sent as the stricter one.
    if (isTRUE(indir_outcome_resolved()$fell_back)) {
      shiny::showNotification(
        paste0("Indirectness: 'very close' surrogate rated as close (rate ",
               "down once) - a written reason is required for not rating ",
               "down."),
        id = "indir_outcome_rationale_missing", type = "warning",
        duration = 6)
    }
    indir_arg       <- if (is.null(indir_sub)) {
      STEP3_INDIR_DEFAULT_LEVEL
    } else {
      NULL
    }
    indir_rationale <- NULL
    indir_sel <- input$indirectness
    if (!is.null(indir_sel) && length(indir_sel) == 1 && nzchar(indir_sel)) {
      # The radio ships preselected now, so "something is selected" no longer
      # means "the reviewer wants to override". Only a rating that departs
      # from the fold does - the same test the on-screen note and the
      # rationale panel use, so all three can never disagree.
      if (!step3_indir_rationale_required(indir_sel, indir_worst)) {
        # A restatement of the automatic judgment: accepted without a
        # rationale, and it changes nothing.
        indir_arg <- indir_sel
      } else {
        r <- .rat_val("indir_rationale")
        if (is.null(r)) {
          shiny::showNotification(
            paste0("Indirectness: overall rating ignored - a written ",
                   "rationale is required whenever it differs from the ",
                   "automatic judgment."),
            id = "indir_rationale_missing", type = "warning", duration = 6)
        } else {
          indir_arg       <- indir_sel
          indir_rationale <- r
        }
      }
    }

    list(
      indirectness             = indir_arg,
      indirectness_rationale   = indir_rationale,
      # Core GRADE 5 asks the indirectness question per PICO element; the
      # four answers on the tab are that table. pmatools folds them
      # worst-case, which does NOT reproduce the Table 2 gradient - the tab
      # says so next to the questions.
      indirectness_subdomains  = indir_sub
    )
  }

  # --- Imprecision: scalar override + rationale (vendored v0.4.0 API) ---
  .impre_grade_args <- function() {
    impre_ov <- .override_or_ignore("impre_override",
                                    "impre_override_rationale",
                                    "Imprecision")
    list(
      imprecision              = impre_ov$value,
      imprecision_rationale    = impre_ov$rationale
    )
  }

  # --- Optimal information size, and the outcome scale that picks its
  # formula. Both are read off the fitted object rather than off the Step 2
  # radio, so they belong together.
  .ois_grade_args <- function(obj) {
    is_binary <- step3_is_binary_outcome(obj, state$outcome_type)
    c(list(
      # Derived from the fitted object, not from input$outcome_type. The Step 2
      # radio is rebuilt on every step change and, before state$outcome_type
      # existed, reported "binary" again on every 3 -> 2 -> 3 round trip; a
      # metacont fit was then sent outcome_type = "relative", for which
      # .calc_ois() wants ois_p0 / ois_p1 that a continuous analysis cannot
      # supply, and the OIS silently vanished. step3_is_binary_outcome() reads
      # the class and the arm-level counts first and only falls back to the
      # radio, and it is what .threshold_grade_args() and config_status
      # already use.
      outcome_type = if (is_binary) "relative" else "absolute",
      # Same control-group risk the Configuration tab shows, not a second
      # crude computation of its own.
      ois_p0       = ois_p0_value(),
      # Core GRADE 2 parameterises the binary OIS by a modest relative risk
      # reduction ("typically 20% or 25%"), not by the threshold. Reviewer
      # choice between the two values the paper names, or "threshold"
      # (pmatools 0.11.0), which falls back to the default RRR on a question
      # that sets no threshold, because grade_meta() would abort there.
      ois_rrr      = step3_ois_rrr_for_grade(
        ois_rrr_value(),
        has_threshold = !is.null(.threshold_grade_args(obj)$threshold)),
      ois_sd       = .na_null(input$ois_sd),
      ois_events   = .na_null(input$ois_events_override),
      ois_n        = .na_null(input$ois_n_override)
    ),
    # The CI-ratio rule's settings (pmatools 0.11.0), binary only and only
    # when set explicitly: an omitted pair lets rule_set pick its own
    # defaults. See step3_ci_ratio_args().
    step3_ci_ratio_args(input$ci_ratio_shortcut, input$ci_ratio_scale,
                        is_binary = is_binary))
  }

  # --- Imprecision: the reviewer's answer at Fig 4's "large effect?" node
  # (pmatools 0.11.0). A judgment without its reason is not sent - grade_meta()
  # would abort - and the tab says so, inline and in a notification, the same
  # way a rationale-less override is ignored.
  .large_effect_grade_args <- function() {
    res <- step3_large_effect_args(input$large_effect,
                                   input$large_effect_rationale)
    if (isTRUE(res$blocked)) {
      shiny::showNotification(
        paste0("Imprecision: ",
               step3_large_effect_blocked_message(input$large_effect)),
        id = "large_effect_rationale_missing", type = "warning",
        duration = 6)
    }
    res$args
  }

  # --- Publication bias ---
  # Returns $args, which grade_meta() takes, and $override, which it does not:
  # there is no scalar publication-bias override parameter, so that one is
  # applied to the returned rating by .apply_pubias_override() below.
  .pubias_grade_args <- function() {
    # The Q3 select needs to distinguish "not reached yet" from "the reviewer
    # looked and accepts the test", so it carries an explicit VALUE rather
    # than the empty string. That value does not reach grade_meta(): it means
    # "let the algorithm decide", which is what NULL means to assess_pubias().
    picked_or_null <- function(answer) if (nzchar(answer %||% "")) answer else NULL
    pubias_si <- picked_or_null(input$pubias_small_industry)
    pubias_un <- picked_or_null(input$pubias_unpublished)
    pubias_rc <- picked_or_null(input$pubias_registry_complete)
    # Visual override of Egger's test: v0.4.0 requires pubias_rationale
    # whenever pubias_funnel_asymmetry is supplied. "egger" is the explicit
    # "accept the automated test" answer and is NOT an override, so it must
    # not be routed through .override_or_ignore() - that would demand a
    # rationale for declining to override.
    pubias_fa       <- NULL
    pubias_rationale <- NULL
    if (!identical(input$pubias_funnel_asymmetry %||% "",
                   STEP3_PUBIAS_USE_EGGER)) {
      fa_ov <- .override_or_ignore("pubias_funnel_asymmetry",
                                   "pubias_fa_rationale",
                                   "Publication bias (visual override of Egger)")
      if (!is.null(fa_ov$value)) {
        pubias_fa        <- fa_ov$value
        pubias_rationale <- fa_ov$rationale
      }
    }
    # Final scalar override (app-level; grade_meta has no scalar
    # publication-bias override parameter).
    pubias_ov_res <- .override_or_ignore("pubias_override",
                                         "pubias_override_rationale",
                                         "Publication bias")

    list(
      args = list(
        pubias_small_industry    = pubias_si,
        pubias_funnel_asymmetry  = pubias_fa,
        pubias_rationale         = pubias_rationale,
        pubias_unpublished       = pubias_un,
        # Only "yes" is forwarded, because only "yes" decides anything: it is
        # the pmatools short-circuit assess_pubias() reads. "no" means "carry on
        # down Fig 5", which is what NULL already means to the package, and it
        # is sent as NULL rather than "no" so the domain note does not report an
        # answered registry question the flowchart then ignored.
        pubias_registry_complete = if (identical(pubias_rc, "yes")) "yes" else NULL
      ),
      override = pubias_ov_res
    )
  }

  # ----- Rare events (shiny/SPEC.md 3.4.14) -------------------------
  # Three facts about the analysis, not three new rules. They switch the
  # OIS to an event basis, withdraw the Inconsistency I2 surrogate, and
  # send Fig 5 down its k < 10 branch; no domain rates down because of
  # them, and no domain's decision rule changes. Passed only when the
  # reviewer actually accepted the workflow - a dataset that trips
  # rare_flow and is then rated on the regular fit is an ordinary rating.
  .rare_grade_args <- function() {
    list(
      rare_flow    = .rare_active(),
      rare_one_arm_total_zero = .rare_one_arm_zero(),
      # Recorded, never read by anything that rates: it is what lets the
      # exported record name the method the estimate came from.
      rare_method  = if (.rare_active()) state$rare_primary_method else NULL
    )
  }

  # ----- What happens to the rating once grade_meta() has returned --------
  # Plain closures for the same reason the argument blocks are, and in call
  # order: each takes the rating the one before it produced and returns it,
  # so the sequence in grade_obj() reads as the sequence it always was. Each
  # one passes a NULL rating straight through, which is what the single
  # `if (!is.null(g))` around the tail used to do.

  # The grade_meta() call itself, plus the one correction Core GRADE 4 can
  # force on it. Returns the rating AND the threshold arguments it was rated
  # against, because the re-run can replace them and everything downstream -
  # the threshold note, the exported call - has to describe the run that
  # actually happened.
  .run_grade_with_refit <- function(obj, args, th_args) {
    .run_grade <- function(th) {
      args$threshold          <- th$threshold
      args$threshold_scale    <- th$threshold_scale
      args$threshold_baseline <- th$threshold_baseline
      .attempt <- function(a) {
        tryCatch(
          list(g = suppressWarnings(do.call(grade_meta, a)), cnd = NULL),
          error = function(e) list(g = NULL, cnd = e))
      }
      res <- .attempt(args)

      # "Match the threshold" whose derived OIS rate left (0, 1): rate the
      # outcome at the default modest RRR rather than lose all five domains,
      # and record why, for the inline warning under the ois_rrr radio and
      # for the Imprecision notes. step3_ois_threshold_retry_args() in
      # R/step3_imprecision.R decides; every other abort stays an error.
      retry <- step3_ois_threshold_retry_args(args, res$cnd)
      if (!is.null(retry)) {
        info <- step3_ois_threshold_fallback_info(res$cnd)
        res  <- .attempt(retry)
        if (!is.null(res$g)) {
          res$g$domain_assessments <- step3_append_domain_note(
            res$g$domain_assessments, "Imprecision",
            step3_ois_threshold_fallback_note(info))
          attr(res$g, STEP3_OIS_FALLBACK_ATTR) <- info
        }
      }
      if (is.null(res$g)) {
        shiny::showNotification(
          paste("grade_meta error:", conditionMessage(res$cnd)),
          type = "error")
      }
      res$g
    }
    g <- .run_grade(th_args)

    # Core GRADE 4 can send grade_meta() off to refit on the low risk-of-bias
    # subset, and the rating target plus the other four domains are then read
    # off THAT analysis. The directed conversion above used the all-studies
    # pooled effect, because it is the only one available before the call. If
    # the refit put the pooled effect on the other side of the null, the
    # threshold was converted in the wrong direction, so re-run once against
    # the refitted analysis. One correction, not a fixed point: the threshold
    # feeds back into the Risk of Bias analysis-set decision, so iterating
    # could oscillate.
    if (!is.null(g) && !is.null(th_args$direction) && isTRUE(g$rob_refit)) {
      th2 <- .threshold_grade_args(obj, te_point = step3_pooled_te(g$meta))
      if (!identical(th2$direction, th_args$direction) &&
          !is.null(th2$threshold)) {
        g2 <- .run_grade(th2)
        if (!is.null(g2)) {
          th_args <- th2
          g       <- g2
          g$domain_assessments <- step3_append_domain_note(
            g$domain_assessments, "Risk of bias",
            paste0("The absolute threshold was re-converted on the ",
                   th2$dir$exact_side, " side after the refit on the low ",
                   "risk of bias studies moved the pooled effect to the ",
                   "other side of the null."))
        }
      }
    }
    list(g = g, th_args = th_args)
  }

  # threshold_scale = "ratio" means pmatools no longer returns
  # $threshold_ard or the $threshold_note it used to append to the three
  # threshold-aware domains and to the Evidence Profile footnote. Rebuild
  # both here, in absolute terms, so nothing loses that provenance.
  .apply_threshold_note <- function(g, obj, th_args) {
    if (is.null(g) || is.null(th_args$note)) return(g)

    g$threshold_note     <- th_args$note
    g$threshold_ard      <- th_args$dir$ard
    g$threshold_baseline <- th_args$dir$p0
    for (dom in c("Risk of bias", "Inconsistency", "Imprecision")) {
      g$domain_assessments <- step3_append_domain_note(
        g$domain_assessments, dom, th_args$note)
    }
    # .derive_rating_target() writes a scale note off threshold_kind, which
    # is now "ratio", so it says the target was derived on the relative
    # scale and recommends threshold_scale = "ard". Both are wrong here -
    # the threshold IS absolute, converted app-side - so swap the sentence
    # for one that describes what happened. A no-op if the vendored wording
    # ever changes.
    sm_g   <- .sm_of(obj) %||% "OR"
    stale  <- paste0(
      " Target derived on the relative-effect scale (", sm_g,
      "); Core GRADE 2 recommends an absolute-effect threshold ",
      "(threshold_scale = 'ard') where a baseline risk is available.")
    fresh <- sprintf(paste0(
      " Target derived from the absolute-effect threshold (%g per 1,000 at ",
      "a baseline risk %g per 1,000), converted to the %s scale on the %s ",
      "side."), 1000 * th_args$dir$ard, 1000 * th_args$dir$p0, sm_g,
      th_args$dir$exact_side)
    if (!is.null(g$rating_target_note)) {
      g$rating_target_note <- sub(stale, fresh, g$rating_target_note,
                                  fixed = TRUE)
    }
    idx <- which(g$domain_assessments$domain == "Imprecision")
    if (length(idx)) {
      g$domain_assessments$notes[idx] <-
        sub(stale, fresh, g$domain_assessments$notes[idx], fixed = TRUE)
    }
    g
  }

  # ----- Rare events: the suite as a sensitivity analysis FOR THE RATING --
  # Step 2 already shows the suite as a sensitivity analysis for the
  # ESTIMATE. Core GRADE 2 asks a different question of it - does the
  # interval cross the chosen threshold - and every fit that could answer it
  # already exists, so asking costs no new statistics.
  #
  # Appended app-side rather than passed into grade_meta(), for the reason
  # the threshold note above is: the fitted suite is a live object that
  # cannot travel through a reproducibility script, while the sentence it
  # produces is a domain note like any other and reaches results.txt with the
  # rest of them. `rare_suite_crossing()` is in R/rare_step3.R, pure and
  # unit-tested; nothing here decides anything.
  #
  # Skipped when Imprecision is not assessable at all: there is no primary
  # answer for the other methods to agree or disagree with.
  #
  # Which side the primary was asked about is threaded from the RATED OBJECT
  # rather than from question_state(), and derived here once. The promise
  # shiny/SPEC.md 3.4.14 makes is that "the sensitivity answer and the rated
  # answer cannot come from two different rules" - and under
  # threshold_sides = "worse_only" a two-sided rare-event scan is exactly two
  # different rules, one of which contradicts the rating printed above it. The
  # reviewer can also have moved the radio since the rating was computed, so
  # the live question is the wrong source as well as the redundant one.
  #
  # NULL is the two-sided question, which is what every question but
  # non-inferiority asks and what .rare_crosses_threshold() does by default.
  .rated_worse_side <- function(g) {
    if (is.null(g)) return(NULL)
    if (!identical(as.character(g$threshold_sides), "worse_only")) return(NULL)
    .threshold_worse_sign(g$small_values)
  }

  .append_rare_crossing_note <- function(g) {
    if (is.null(g) || !.rare_active() || .rare_one_arm_zero() ||
        !inherits(state$rare, "pma_rare_meta")) {
      return(g)
    }

    thr_impre <- .rated_threshold_for_imprecision(g)
    ws    <- .rated_worse_side(g)
    cross <- rare_suite_crossing(state$rare, thr_impre, worse_side = ws)
    note  <- rare_suite_crossing_note(cross, thr_impre, worse_side = ws)
    if (!is.na(note)) {
      g$domain_assessments <- step3_append_domain_note(
        g$domain_assessments, "Imprecision", note)
    }
    # Carried on the object so the Imprecision tab can render the same
    # comparison it just described, without recomputing it.
    g$rare$crossing <- cross
    g
  }

  # "Reporting bias is plausible" used to be rewritten here into a forced
  # rate-down 1, overriding whatever the Fig 5 nodes had just decided.
  # Deleted in 0.5.1: Core GRADE 4 Fig 5 has no such rule, and the app was
  # the only thing that had one - a reviewer who thought reporting bias
  # plausible AND then answered the funnel question found the funnel
  # answer had counted for nothing. Suspecting reporting bias is now a
  # reason to go on and look, which is what the remaining nodes are for.
  # A reviewer who wants the rating regardless still has the scalar
  # override below, which asks for a written rationale.
  #
  # Final scalar publication-bias override (app-level; recorded in the
  # notes in the same "Manual override (<judgment>): <rationale>"
  # format the vendored make_domain_row() uses).
  .apply_pubias_override <- function(g, pubias_ov_res) {
    if (is.null(g)) return(g)
    pubias_ov <- pubias_ov_res$value
    if (is.null(pubias_ov)) return(g)
    idx <- which(g$domain_assessments$domain == "Publication bias")
    if (!length(idx)) return(g)

    g$domain_assessments$judgment[idx] <- pubias_ov
    g$domain_assessments$auto[idx]     <- FALSE
    g$domain_assessments$downgrade[idx] <- pmatools_GRADE_DOWNGRADE(pubias_ov)
    g$domain_assessments$notes[idx] <- paste0(
      sprintf("Manual override (%s): %s", pubias_ov,
              pubias_ov_res$rationale),
      " | ", g$domain_assessments$notes[idx])
    g
  }

  # Additional user-specified downgrade from "Other considerations"
  # - and the certainty score the five domains plus that downgrade add up to.
  .apply_other_downgrade <- function(g) {
    if (is.null(g)) return(g)

    other_dg <- suppressWarnings(as.integer(input$other_downgrade %||% "0"))
    if (is.na(other_dg)) other_dg <- 0L
    other_dg <- min(0L, other_dg)  # cannot rate UP via this control

    total_dg <- sum(g$domain_assessments$downgrade) + other_dg
    score    <- max(1L, 4L + total_dg)
    g$certainty_score    <- score
    g$certainty          <- c("Very Low","Low","Moderate","High")[score]
    g$other_text         <- input$other_text
    g$other_downgrade    <- other_dg
    g
  }

  # The exact grade_meta() call that produced this rating, shaped as the
  # {value, origin, col} specs export_bundle() renders analysis.R from
  # (see pma_grade_arg_specs() in ui_helpers.R). Carried on the object
  # rather than in a separate reactive value so it cannot drift away from
  # the rating it describes; Step 4 reads it back off state$grade.
  #
  # th_args, not args$threshold: the low-risk-of-bias refit above can
  # re-convert the threshold, and the script must reproduce the conversion
  # that was actually rated against.
  .attach_grade_call_args <- function(g, args, th_args) {
    if (is.null(g)) return(g)

    args$threshold          <- th_args$threshold
    args$threshold_scale    <- th_args$threshold_scale
    args$threshold_baseline <- th_args$threshold_baseline
    attr(g, PMA_GRADE_ARGS_ATTR) <- pma_grade_arg_specs(args)
    g
  }

  grade_obj <- shiny::reactive({
    obj <- state$ma
    if (is.null(obj)) return(NULL)

    # The `require_threshold = FALSE` bridge added for pmatools 0.5.1 is
    # gone. It was a temporary opt-out that let grade_meta() rate an outcome
    # with no threshold at all, which is exactly the silent behaviour Core
    # GRADE warns against - three of the five domains would have been judged
    # against nothing. Deleting it alone would crash the tab, because
    # grade_meta() aborts on a NULL threshold under the default
    # threshold_type = "mid", and a reviewer can still clear the field. So
    # the app never makes that call: with no threshold, grade_obj() returns
    # NULL and threshold_missing() drives an explicit on-screen state
    # (output$config_status, the read-only domain blocks and
    # output$final_certainty). No error toast, and no rating computed
    # without a threshold.
    #
    # Gated on threshold_required() as of the four clinical questions: on a
    # SUPERIORITY question the rating is against the null and no threshold is
    # needed, so returning NULL here would leave the one question that
    # legitimately has no number to enter with no rating at all - and with
    # nothing on screen to explain it, because the three surfaces that explain
    # a missing rating are the same three that must say nothing on that
    # question. grade_meta() is safe to call with threshold = NULL under
    # threshold_type = "null", which is what pma_question_grade_args() passes.
    if (threshold_required() &&
        is.null(.threshold_grade_args(obj)$threshold)) {
      return(NULL)
    }

    # Resolved in the order the reviewer meets the domains on the tab, which
    # is the order they get warned about a missing rationale in. It is not
    # grade_meta()'s parameter order; that one is the c() below.
    rob    <- .rob_grade_args(obj)
    # Outcome direction is a required Step 2 answer, mirrored into state.
    sv     <- state$small_values
    incon  <- .incon_grade_args()
    indir  <- .indir_grade_args()
    impre  <- .impre_grade_args()
    large  <- .large_effect_grade_args()
    pubias <- .pubias_grade_args()

    th_args <- .threshold_grade_args(obj)

    args <- c(
      list(meta_obj                 = obj,
           study_design             = "RCT"),
      rob,
      list(small_values             = sv),
      indir,
      incon,
      impre,
      list(threshold          = th_args$threshold,
           threshold_scale    = th_args$threshold_scale,
           threshold_baseline = th_args$threshold_baseline),
      # The clinical question, as the five grade_meta() arguments it picks. One
      # c() rather than a four-way branch here, because the mapping table has
      # already answered it (pma_question_grade_args(), R/step3_threshold.R) -
      # and because these five have to reach PMA_GRADE_ARGS_EXPORTED and the
      # bundled analysis.R as a set. threshold_type is among them: until 0.5.1
      # the app never passed it at all and took grade_meta()'s "mid" default,
      # which is what makes important_superiority byte-identical to the
      # pre-0.5.1 rating.
      pma_question_grade_args(question_state()),
      .ois_grade_args(obj),
      pubias$args,
      .rare_grade_args(),
      list(outcome_name = state$outcome_name %||% "Outcome",
           # Last, as in grade_meta()'s signature. Review-wide; see
           # .rule_set_setting().
           rule_set     = .rule_set_setting()),
      # After rule_set, as in grade_meta()'s signature (pmatools 0.11.0).
      # Empty for the automatic magnitude rule.
      large
    )

    rated   <- .run_grade_with_refit(obj, args, th_args)
    g       <- rated$g
    # From here on th_args is the one the rating was actually made against:
    # the refit inside .run_grade_with_refit() can have re-converted it.
    th_args <- rated$th_args
    # A rating re-run at the default RRR (see .run_grade_with_refit()) was
    # made with 0.20, so that is what the exported analysis.R must replay;
    # "threshold" there would abort exactly as it did here.
    if (!is.null(attr(g, STEP3_OIS_FALLBACK_ATTR, exact = TRUE))) {
      args$ois_rrr <- STEP3_OIS_RRR_DEFAULT
    }

    g <- .apply_threshold_note(g, obj, th_args)
    g <- .append_rare_crossing_note(g)
    g <- .apply_pubias_override(g, pubias$override)
    g <- .apply_other_downgrade(g)
    .attach_grade_call_args(g, args, th_args)
  })

  shiny::observe({
    g <- grade_obj()
    if (!is.null(g)) state$grade <- g
  })

  # ----- W4-A: per-domain confirmation state (output gate) ----------------
  # A domain counts as confirmed when its "I have reviewed this domain" box is
  # ticked FOR THIS OUTCOME, and only then; see domain_confirmed() below and
  # pma_domain_confirmations() in R/ui_helpers.R. The .valid_override() /
  # .answered() / .confirmed_na() helpers that used to stand here are gone with
  # the disjunction they served.
  #
  # Every read still goes through .fresh(): an answer given for a PREVIOUS
  # outcome must not confirm this one, however the reviewer got here (see the
  # .answer_gen note above and begin_new_outcome() in app.R).

  # ----- Configuration gate -----------------------------------------------
  # Everything that must be settled before the reviewer starts on the five
  # domains, as a list of human-readable blockers. Empty means ready.
  #
  # Every sub-tab's Next is now gated on that tab having been confirmed, and
  # Configuration's gate is the widest of them: the threshold it sets drives
  # Risk of Bias, Inconsistency and Imprecision, so a tick alone will not do -
  # the values themselves have to be there, and these blockers say which are
  # not. The tab STRIP is never gated: the reviewer can always look ahead.
  threshold_missing <- shiny::reactive({
    obj <- state$ma
    if (is.null(obj)) return(TRUE)
    is.null(.threshold_grade_args(obj)$threshold)
  })

  # What the gate says about a missing threshold, per question: whether one is
  # required at all, and the three sentences that follow from that.
  # pma_question_gate_copy() is pure and lives in R/step3_threshold.R, so the
  # four surfaces below are wiring and nothing more - and the strings can be
  # audited for the word "MID" without starting a session.
  #
  # FOUR SITES READ THIS, and every one of them has to: a blocker with no
  # matching early return in grade_obj() locks the Next of a question that
  # needs nothing entered, and an early return with no matching blocker rates
  # nothing while the Next stands open and the status box says the tab is
  # complete.
  question_gate <- shiny::reactive(pma_question_gate_copy(question_state()))
  threshold_required <- shiny::reactive(isTRUE(question_gate()$required))

  config_blockers <- shiny::reactive({
    obj <- state$ma
    if (is.null(obj)) return("run the meta-analysis in Step 2")
    out <- character()
    if (threshold_required() && threshold_missing()) {
      out <- c(out, question_gate()$blocker)
    }
    if (step3_is_binary_outcome(obj, input$outcome_type)) {
      if (!baseline_rationale_ok()) {
        out <- c(out, paste0("give a rationale for replacing the pooled ",
                             "control-group risk"))
      }
    } else if (responder_mode()) {
      if (!responder_p0_valid()) {
        out <- c(out, paste0("enter a control-group responder proportion ",
                             "between 0 and 1"))
      } else if (!responder_p0_confirmed()) {
        out <- c(out, paste0("confirm the 20 percent control-group responder ",
                             "proportion, or replace it and say why"))
      }
    }
    if (!isTRUE(input$threshold_confirm)) {
      out <- c(out, "tick the confirmation box below")
    }
    out
  })

  output$grade_nav_config <- shiny::renderUI({
    .grade_nav("grade_back_thresh", "Back: Meta-analysis",
               "grade_next_thresh", "Next: Risk of Bias",
               next_disabled = length(config_blockers()) > 0)
  })
  shiny::outputOptions(output, "grade_nav_config", suspendWhenHidden = FALSE)

  # Explicit on-screen state for the Configuration tab, including the
  # "no threshold" case that used to be papered over by require_threshold.
  output$config_status <- shiny::renderUI({
    blockers <- config_blockers()
    if (!length(blockers)) {
      return(htmltools::div(
        style = paste0(
          "padding: 0.5rem 0.75rem; margin: 0.5rem 0; ",
          "background: #ecfdf5; border-left: 4px solid #047857; ",
          "border-radius: 4px; font-size: 0.9rem;"),
        htmltools::strong("Configuration complete. "),
        "The five certainty domains are rated against these values."))
    }
    htmltools::div(
      style = paste0(
        "padding: 0.75rem 1rem; margin: 0.5rem 0; ",
        "background: ", PMA_ALERT_BG, "; border-left: 4px solid ",
        PMA_ALERT_FG, "; border-radius: 4px; font-size: 0.9rem;"),
      htmltools::strong("Configuration incomplete. "),
      # Mirrors grade_obj()'s early return exactly: the sentence claims no
      # rating is computed, so it must not appear on the one question where a
      # rating IS computed with an empty box. question_gate()$status is NULL
      # for superiority for that reason.
      if (threshold_required() && threshold_missing()) {
        question_gate()$status %||% ""
      } else "",
      sprintf("Still to do: %s.", paste(blockers, collapse = "; "))
    )
  })
  shiny::outputOptions(output, "config_status", suspendWhenHidden = FALSE)

  # ----- Configuration tab: the estimate is already past the margin --------
  # Rendered inside output$threshold_panel on both branches, above the
  # threshold box. Its own output rather than part of that renderUI because it
  # has to follow the THRESHOLD as the reviewer types it, and the panel reads
  # the threshold reactiveVals under isolate() so that it does not rebuild on
  # every keystroke.
  #
  # Derived from the rated object, so the comparison the banner reports is the
  # comparison the rating made: .rated_threshold_for_imprecision() is the
  # package's single statement of which threshold Imprecision was handed
  # (0 when the rating was against the null), and .rated_worse_side() the same
  # for the sidedness. No new statistics - the pooled estimate and the
  # converted threshold both already exist.
  output$question_margin_banner <- shiny::renderUI({
    copy <- pma_question_beyond_margin_copy(question_state())
    if (is.null(copy)) return(NULL)
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    thr <- .rated_threshold_for_imprecision(g)
    if (!is.finite(thr) || thr <= 0) return(NULL)
    te <- step3_pooled_te(g$meta %||% state$ma)
    if (!is.finite(te)) return(NULL)

    worse <- .rated_worse_side(g)
    beyond <- if (is.null(worse)) {
      # Equivalence: either direction takes the estimate outside the margin.
      abs(te) > thr
    } else if (worse > 0) {
      te > thr
    } else {
      te < -thr
    }
    if (!beyond) return(NULL)

    htmltools::div(
      style = paste0(
        "padding: 0.75rem 1rem; margin-bottom: 1rem; ",
        "background: ", PMA_ALERT_BG, "; border-left: 4px solid ",
        PMA_ALERT_FG, "; border-radius: 4px; font-size: 0.9rem;"),
      htmltools::strong(paste0(copy$headline, " ")),
      copy$detail
    )
  })
  shiny::outputOptions(output, "question_margin_banner",
                       suspendWhenHidden = FALSE)

  # What confirms a domain: its own checkbox, ticked for the outcome now open,
  # and nothing else. The rule itself is pma_domain_confirmations() in
  # R/ui_helpers.R - a pure function of these two vectors, so it can be tested
  # without a session, and so this reactive is only the wiring.
  #
  # It used to also count substantive input (a filled RoB table, an answered
  # PICO radio, a valid override). That disjunction is deleted: it told
  # reviewers a domain was unconfirmed while the checkbox they could see was
  # ticked, and it would have opened the export gate by itself once the
  # Indirectness radios ship preselected. See the note at the helper.
  domain_confirmed <- shiny::reactive({
    ids <- unname(PMA_DOMAIN_CONFIRM_INPUTS)
    ticked <- vapply(ids, function(id) isTRUE(input[[id]]), logical(1))
    fresh  <- vapply(ids, .fresh, logical(1))
    names(ticked) <- names(fresh) <- ids
    # Configuration additionally gates on the values it collects being set,
    # which is what config_blockers() lists; the tick alone is not enough
    # there, because three domains are judged against those values.
    pma_domain_confirmations(
      ticked, fresh, config_ready = length(config_blockers()) == 0L)
  })

  # Mirror into state so Step 4 (export gate) can read it.
  shiny::observe({
    state$domain_confirmed <- domain_confirmed()
  })

  confirmed_count <- shiny::reactive({
    length(PMA_DOMAIN_LABELS) -
      length(pma_unconfirmed_domains(domain_confirmed()))
  })

  output$grade_progress_badge <- shiny::renderUI({
    htmltools::span(
      class = "pma-progress-badge",
      sprintf("%d/%d confirmed", confirmed_count(),
              length(PMA_DOMAIN_LABELS)))
  })
  shiny::outputOptions(output, "grade_progress_badge",
                       suspendWhenHidden = FALSE)

  # ----- Progress markers on the tab strip ---------------------------------
  # "Visited" is the one piece of state no input carries: it is the reviewer
  # having opened the tab, which only the tabset reports.
  grade_tab_visited <- shiny::reactiveValues()
  shiny::observeEvent(input$grade_tabs, {
    grade_tab_visited[[input$grade_tabs]] <- TRUE
  }, ignoreNULL = TRUE)
  # A new outcome clears the confirmations (app.R's begin_new_outcome()), so
  # leaving the dots behind would mark tabs as seen for an outcome nobody has
  # opened them for. The tab standing open is still open, so it stays visited.
  shiny::observeEvent(state$outcome_gen, {
    for (tab in names(grade_tab_visited)) grade_tab_visited[[tab]] <- FALSE
    here <- shiny::isolate(input$grade_tabs)
    if (!is.null(here)) grade_tab_visited[[here]] <- TRUE
  }, ignoreInit = TRUE)

  for (.domain_key in names(PMA_DOMAIN_LABELS)) {
    local({
      key <- .domain_key
      tab <- PMA_DOMAIN_LABELS[[key]]
      out_id <- paste0("grade_tab_mark_", key)
      output[[out_id]] <- shiny::renderUI({
        pma_tab_mark(confirmed = isTRUE(domain_confirmed()[[key]]),
                     visited   = isTRUE(grade_tab_visited[[tab]]))
      })
      # The marker lives in the tab STRIP, which is on screen whichever tab is
      # selected - but a suspended output keeps its last painted HTML, and a
      # marker that lies about the state it names is worse than none.
      shiny::outputOptions(output, out_id, suspendWhenHidden = FALSE)
    })
  }

  # ----- Nav on the five domain tabs ---------------------------------------
  # Each Next waits on that domain's confirmation box. Moving BACKWARDS is
  # never gated, and neither is the tab strip: the gate says "you have not
  # finished here yet", not "you may not leave".
  #
  # suspendWhenHidden = FALSE on every one of them. Six of the seven navs are
  # hidden at any moment, and a suspended output keeps the HTML it last
  # painted - which is exactly a stale gate: the reviewer ticks the box on a
  # tab that is not the selected one (via the restore path, or a new outcome
  # clearing it) and finds a button whose state was decided one outcome ago.
  for (.domain_key in names(STEP3_DOMAIN_NAVS)) {
    local({
      key <- .domain_key
      spec <- STEP3_DOMAIN_NAVS[[key]]
      out_id <- paste0("grade_nav_", key)
      output[[out_id]] <- shiny::renderUI({
        blocked <- !isTRUE(domain_confirmed()[[key]])
        .grade_nav(spec$back_id, spec$back_label,
                   spec$next_id, spec$next_label,
                   next_disabled = blocked,
                   next_title = if (blocked) STEP3_CONFIRM_GATE_TITLE)
      })
      shiny::outputOptions(output, out_id, suspendWhenHidden = FALSE)
    })
  }

  # Nav on the Final certainty tab. Its Next is the one that leaves Step 3,
  # so it carries the same signal as the Step 4 download gate: enabled only
  # once every domain is confirmed.
  output$grade_nav_final <- shiny::renderUI({
    .grade_nav("grade_back_final", "Back: Publication bias",
               "grade_next_final", "Next: Export",
               next_disabled = length(
                 pma_unconfirmed_domains(domain_confirmed())) > 0)
  })
  shiny::outputOptions(output, "grade_nav_final", suspendWhenHidden = FALSE)

  # Clicking a domain named in the banner below opens that domain's tab. The
  # ids are rebuilt with the banner, so the observers are declared once here,
  # over the fixed set of domain keys, and guard against the 0 a freshly
  # rendered actionLink reports.
  #
  # One prefix. There used to be two, because the auto-save line at the end of
  # this tab named the same domains as the incomplete banner at the top and
  # both were in the DOM at once, so one set of ids would have collided. That
  # line is gone (see step3_ui()) and the banner is alone again.
  for (.domain_key in names(PMA_DOMAIN_LABELS)) {
    local({
      key <- .domain_key
      link_id <- paste0("cert_jump_", key)
      shiny::observeEvent(input[[link_id]], {
        if (!isTRUE((input[[link_id]] %||% 0L) > 0L)) return()
        shiny::updateTabsetPanel(session, "grade_tabs",
                                 selected = PMA_DOMAIN_LABELS[[key]])
        session$sendCustomMessage("scroll_top", list())
      }, ignoreInit = TRUE)
    })
  }

  # Banner on the Final certainty tab while domains remain unconfirmed.
  output$cert_incomplete_banner <- shiny::renderUI({
    # A withdrawn analysis outranks an unfinished one: with no analysis there
    # is nothing provisional to warn about, only a Step 2 field to go and fill
    # in. Same sentence as the panel below it (step3_blocked_message()).
    blocked <- step3_blocked_message(state$ma_blocked)
    if (is.null(state$ma) && !is.null(blocked)) {
      return(.alert_box("Assessment blocked. ", blocked))
    }
    keys <- pma_unconfirmed_domain_keys(domain_confirmed())
    if (!length(keys)) return(NULL)
    htmltools::div(
      style = paste0(
        "padding: 0.75rem 1rem; margin-bottom: 1rem; ",
        "background: #fef3c7; border-left: 4px solid #b45309; ",
        "border-radius: 4px; font-size: 0.9rem;"),
      htmltools::strong("Assessment incomplete. "),
      # Named, and each name is the way there: the reviewer should not have to
      # find the tab a message just told them about.
      pma_domain_jump_links(
        keys, "cert_jump_",
        before = paste0("The certainty shown below is provisional until every ",
                        "domain has been reviewed. Unconfirmed: "),
        after = paste0(". Open each and tick 'I have reviewed this domain'. ",
                       "Export (Step 4) stays locked until then."))
    )
  })
  shiny::outputOptions(output, "cert_incomplete_banner",
                       suspendWhenHidden = FALSE)

  domain_judgment <- function(domain) {
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    row <- g$domain_assessments[g$domain_assessments$domain == domain, ]
    if (nrow(row) == 0) return(NULL)
    row$judgment[1]
  }

  domain_notes <- function(domain) {
    g <- grade_obj()
    if (is.null(g)) return("")
    row <- g$domain_assessments[g$domain_assessments$domain == domain, ]
    if (nrow(row) == 0) return("")
    row$notes[1]
  }

  # ----- Verdict cards and the certainty summary panel ---------------------
  # Display only (R/step3_verdict.R, R/step3_reason.R,
  # R/step3_summary_panel.R): nothing below changes what grade_obj() sends.
  # The widgets are read raw, and the pure helpers apply the same "a choice
  # without its rationale is not in force" rule grade_obj() applies, without
  # its notifications.
  #
  # Publication bias is PENDING until its wizard reaches the result node.
  # grade_obj() rates it from the start, on the answers the package assumes
  # for unanswered questions, and a card or a summary row repeating that
  # rating would present an assumption as a finding. The old layout gated the
  # same verdict on output$pubias_show_result, for the same reason.
  .verdict_pending <- function(key) {
    identical(key, "pubias") &&
      !identical(tryCatch(pubias_node(), error = function(e) NULL), "result")
  }
  # The judgment the card shows: NULL while unrated or pending.
  .verdict_judgment <- function(key) {
    if (.verdict_pending(key)) return(NULL)
    domain_judgment(STEP3_SUMMARY_DOMAINS[[key]])
  }
  .badge_ids <- c(rob = "rob", inconsistency = "incon",
                  indirectness = "indir", imprecision = "impre",
                  pubias = "pubias")
  for (.domain_key in names(.badge_ids)) {
    local({
      key <- .domain_key
      output[[paste0(.badge_ids[[key]], "_badge")]] <- shiny::renderUI(
        step3_verdict_badge(.verdict_judgment(key)))
      output[[paste0(.badge_ids[[key]], "_chip")]] <- shiny::renderUI(
        step3_verdict_badge(.verdict_judgment(key), chip = TRUE))
    })
  }

  verdict_mode_inputs <- shiny::reactive({
    stats::setNames(lapply(STEP3_MODE_INPUT_IDS, function(id) input[[id]]),
                    STEP3_MODE_INPUT_IDS)
  })
  domain_modes <- shiny::reactive({
    inputs <- verdict_mode_inputs()
    worst  <- indir_worst_case()
    stats::setNames(lapply(names(STEP3_SUMMARY_DOMAINS), function(key) {
      facts <- tryCatch(domain_fact_table(STEP3_SUMMARY_DOMAINS[[key]]),
                        error = function(e) NULL)
      step3_domain_mode(step3_domain_manual_reasons(key, inputs, worst,
                                                    facts = facts))
    }), names(STEP3_SUMMARY_DOMAINS))
  })
  # The reviewer's own rationale while a scalar override rates the domain;
  # NULL otherwise, and the reason is read off the route instead.
  .verdict_override_rationale <- function(key) {
    if (identical(key, "indirectness")) {
      return(if (isTRUE(indir_override_active())) .rat_val("indir_rationale"))
    }
    prefix <- c(rob = "rob", inconsistency = "incon", imprecision = "impre",
                pubias = "pubias")[[key]]
    if (is.null(.sel_val(paste0(prefix, "_override")))) return(NULL)
    .rat_val(paste0(prefix, "_override_rationale"))
  }
  for (.domain_key in names(STEP3_SUMMARY_DOMAINS)) {
    local({
      key    <- .domain_key
      domain <- STEP3_SUMMARY_DOMAINS[[key]]
      output[[paste0("verdict_mode_", key)]] <- shiny::renderUI(
        step3_mode_badge(domain_modes()[[key]]))
      output[[paste0("verdict_review_", key)]] <- shiny::renderUI(
        step3_review_pill(domain_confirmed()[[key]]))
      output[[paste0("verdict_reason_", key)]] <- shiny::renderUI({
        reason <- tryCatch(
          step3_domain_reason(
            domain, .verdict_judgment(key),
            facts = domain_fact_table(domain),
            notes = domain_notes(domain),
            override_rationale = .verdict_override_rationale(key),
            indir_subdomains = if (key == "indirectness") indir_subdomains(),
            pending = .verdict_pending(key)),
          error = function(e) "This domain could not be summarised.")
        step3_verdict_reason_ui(reason, domain_modes()[[key]])
      })
    })
  }

  summary_model <- shiny::reactive({
    g <- tryCatch(grade_obj(), error = function(e) NULL)
    pending <- Filter(.verdict_pending, names(STEP3_SUMMARY_DOMAINS))
    step3_summary_model(g, domain_confirmed(), domain_modes(),
                        pending = pending)
  })
  output$cert_summary_value <- shiny::renderUI(
    step3_summary_value_ui(summary_model()))
  output$cert_summary_meta <- shiny::renderUI(
    step3_summary_meta_ui(summary_model()))
  output$cert_summary_count <- shiny::renderUI(
    step3_summary_count_ui(summary_model()))
  # No current_tab here: re-rendering the list on every tab switch would drop
  # the keyboard focus a row click leaves on its button. www/step3-ui.js moves
  # aria-current instead.
  output$cert_summary_rows <- shiny::renderUI(
    step3_summary_rows_ui(summary_model()))

  # A row click (www/step3-ui.js) opens that tab, like the banner links.
  shiny::observeEvent(input$grade_summary_jump, {
    key <- input$grade_summary_jump
    if (!is.character(key) || length(key) != 1L ||
        !key %in% names(PMA_DOMAIN_LABELS)) {
      return()
    }
    shiny::updateTabsetPanel(session, "grade_tabs",
                             selected = PMA_DOMAIN_LABELS[[key]])
  })

  # ----- Risk-of-bias analysis set (Core GRADE Guide Fig 7-2) -------------------
  # Display only: these three outputs read the rated object and change no
  # judgment, no number and no rating. They exist because grade_meta() can
  # refit the analysis on the low risk-of-bias subset and only says so via
  # an R-level message() that never reaches the browser.
  output$analysis_set_indicator <- shiny::renderUI(
    pma_analysis_set_indicator(grade_obj()))
  shiny::outputOptions(output, "analysis_set_indicator",
                       suspendWhenHidden = FALSE)

  output$analysis_set_banner_rob <- shiny::renderUI(
    pma_analysis_set_banner(grade_obj()))
  output$analysis_set_banner_cert <- shiny::renderUI(
    pma_analysis_set_banner(grade_obj()))

  # ----- The analysis every display after Risk of Bias is drawn from -------
  # The low-RoB refit once Fig 7-2 restricted the evidence, state$ma
  # otherwise (pma_presented_meta()). Held in a reactiveVal and replaced only
  # when the analysis itself changes, so an unrelated re-rating (a rationale
  # keystroke) does not redraw every forest and funnel. Read by the
  # Inconsistency and Indirectness forests, the publication-bias wizard and
  # its plots (step3_pubias_server()), and the Final certainty tab. Step 2,
  # the RoB-stratified forest and the Configuration tab keep reading
  # state$ma: they come before the risk of bias judgment, and the stratified
  # forest is that judgment's evidence and needs every study.
  #
  # grade_obj() is read under tryCatch: before a rating exists it ends in
  # req(), and that must fall back to state$ma rather than stop the observer.
  presented_ma <- shiny::reactiveVal(NULL)
  # The Step 2 analysis the presented one was last derived from. A plain
  # variable, not reactive state: it only remembers, for the comparison.
  presented_from <- NULL
  shiny::observe({
    ma  <- state$ma
    g   <- tryCatch(grade_obj(), error = function(e) NULL)
    nxt <- pma_presented_meta(g, ma)
    ma_changed <- !identical(ma, presented_from)
    presented_from <<- ma
    if (pma_presented_meta_changed(shiny::isolate(presented_ma()), nxt,
                                   ma_changed)) {
      presented_ma(nxt)
    }
  })

  # The computed answer to each Fig 7-2 decision node, beside its radio.
  # Outputs only: the radios themselves are never updated from here.
  .rob_node_computed <- function(field) {
    g  <- tryCatch(grade_obj(), error = function(e) NULL)
    fc <- g$rob_flowchart
    bypassed <- nzchar(input$rob_override %||% "")
    computed <- if (!is.null(fc$computed_dominated)) fc[[field]]
    htmltools::p(class = "pma-card-subtitle", style = "margin: -0.25rem 0 0.5rem;",
                 pma_rob_node_computed_text(computed, bypassed = bypassed))
  }
  output$rob_dominated_computed <- shiny::renderUI(
    .rob_node_computed("computed_dominated"))
  output$rob_substantial_computed <- shiny::renderUI(
    .rob_node_computed("computed_substantial"))

  # The all-studies analysis on the Final certainty tab, collapsed and
  # labelled as the sensitivity analysis it is. The container is static in
  # step3_ui(); these fill it and say whether to show it.
  output$rob_sensitivity_shown <- shiny::reactive({
    g <- tryCatch(grade_obj(), error = function(e) NULL)
    !is.null(pma_rob_sensitivity_summary(g))
  })
  shiny::outputOptions(output, "rob_sensitivity_shown",
                       suspendWhenHidden = FALSE)
  output$rob_sensitivity_summary <- shiny::renderText({
    g <- tryCatch(grade_obj(), error = function(e) NULL)
    pma_rob_sensitivity_summary(g) %||% ""
  })
  output$rob_sensitivity_text <- shiny::renderText({
    g <- tryCatch(grade_obj(), error = function(e) NULL)
    pma_rob_sensitivity_text(g) %||% ""
  })
  output$rob_sensitivity_forest <- shiny::renderImage({
    g <- tryCatch(grade_obj(), error = function(e) NULL)
    full <- if (isTRUE(g$rob_refit)) g$meta_full
    if (is.null(full)) {
      return(list(src = "", contentType = "image/png", alt = "", width = "100%"))
    }
    pma_render_trimmed(
      width  = 1400,
      height = 200 + 80 * (full$k %||% 0L) + 400,
      k      = full$k,
      alt    = .forest_alt_text(full, title = paste0(
        "All studies - ", pma_rob_sensitivity_label())),
      plot_fn = function() {
        plot_forest(full, auto_layout = TRUE, title = paste0(
          "All studies - ", pma_rob_sensitivity_label()))
      }
    )
  }, deleteFile = TRUE)

  # output$rob_how_body was deleted here, with pma_how_collapse() and the five
  # EDU_COPY `how` bodies. It was live only because it interpolated
  # input$rob_inf_threshold, and that slider is gone too - producer and
  # consumer in one change. The flowchart under the verdict draws the five
  # rules and lights up the one that fired.

  # ----- One evaluation shape for all five domain tabs --------------------
  # The verdict in Core GRADE's words, the numbers the assessor recorded as a
  # short list, and the flowchart with the branch taken lit up.
  #
  # The verbatim note used to hang below all three in a <details>. It is gone
  # from the screen, and it is NOT lost: domain_notes() still reaches
  # evidence_profile() and the exported .docx unchanged, which is where a
  # verbatim record is read. What the screen owed the reviewer was why this
  # judgment, and the picture answers that better than the prose did.
  #
  # `keys` picks which facts come forward and in what order; NULL takes them
  # as the assessor emitted them.
  domain_downgrade <- function(domain) {
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    row <- g$domain_assessments[g$domain_assessments$domain == domain, ]
    if (nrow(row) == 0) return(NULL)
    row$downgrade[1]
  }

  domain_fact_table <- function(domain) {
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    tryCatch(domain_facts(g, domain), error = function(e) NULL)
  }

  # A backend failure must not print R's error text where the judgment badge
  # belongs. Seen live: a domain tab rendered the string "Error: could not
  # find function '.grade_level_wording'" as its verdict, which reads as a
  # rating rather than as a broken build. tryCatch() around the whole body,
  # not around each helper: any of them can be the one that fails, and the
  # reviewer's next move is the same whichever it was.
  #
  # The facts only. The flowchart that used to follow them is its own output
  # since the domain page template (<key>_flowchart below), so it can sit in
  # a static, remembered <details> that a re-rating does not close.
  .domain_evaluation <- function(domain, keys = NULL, pinned = NULL) {
    heading <- htmltools::h6(class = "pma-dp-subhead",
                             "What the algorithm found")
    if (is.null(grade_obj())) {
      return(htmltools::tagList(
        heading,
        htmltools::p(class = "pma-card-subtitle", style = "font-style: italic;",
                     "Run the analysis and set a threshold to see this domain's judgment.")
      ))
    }
    tryCatch({
      facts <- domain_fact_table(domain)
      htmltools::tagList(
        heading,
        # `pinned` facts go first so the six-row list cannot cut them off.
        pma_facts_list(step3_facts_pinned_first(facts, pinned), keys = keys)
      )
    }, error = function(e) {
      htmltools::tagList(
        heading,
        .alert_box("This domain could not be evaluated. ",
                   "Re-run Step 2, or report this.")
      )
    })
  }

  # The chart, with the branch this analysis took lit up. Plain figure before
  # a rating: it is still the question being asked. The caption that named
  # the implementing function is in the Technical notes now
  # (output$tech_notes_<key>, R/step3_domain_page_server.R) - except the
  # legacy rule set's note that this chart did not decide the judgment,
  # which must sit under the chart it qualifies. Rule set read off the
  # rating, as the notes do, so the two cannot disagree.
  .domain_flowchart <- function(domain) {
    spec <- PMA_FLOWCHART_FIGS[[domain]]
    g <- grade_obj()
    rule_set <- g[["rule_set", exact = TRUE]] %||% state$rule_set %||%
      STEP3_RULE_SET_DEFAULT
    facts <- domain_fact_table(domain)
    on_ids <- pma_flow_path_ids(facts)
    # Who answered each node is read off the rating, not the inputs alone
    # (R/step3_node_attribution.R).
    by <- step3_node_attribution(spec$fig, inputs = .node_inputs(),
                                 facts = facts,
                                 confirmed = isTRUE(input$indir_confirm_na))
    tryCatch(pma_flowchart(spec$fig,
                           on_ids = on_ids,
                           caption = pma_flowchart_legacy_note(domain,
                                                               rule_set),
                           facts = facts, by = by,
                           pending = step3_incon_pending_node(
                             spec$fig, on_ids, input$subgroup_explained),
                           prompt = if (identical(spec$fig, "indirect")) {
                             step3_indir_check_prompt(by)
                           }),
             error = function(e) NULL)
  }
  # The inputs step3_node_attribution() reads, as a plain list.
  .node_inputs <- function() {
    ids <- c(vapply(STEP3_MANUAL_NODES, function(s) s$input, ""),
             vapply(STEP3_MANUAL_NODES, function(s) s$rationale, ""),
             "rob_override", STEP3_INDIR_NODE_INPUTS)
    stats::setNames(lapply(unique(ids), function(id) input[[id]]), unique(ids))
  }

  # suspendWhenHidden = FALSE on all of these. A suspended output keeps
  # whatever the browser last painted, so standing on the Final certainty tab
  # while the analysis is withdrawn used to leave the domain tabs showing a
  # full evaluation of an analysis that no longer exists -- next to a Final
  # certainty panel saying there was none. The flowcharts sit open above
  # the answers in section 3, and www/flowchart.js paints the highlight on
  # shiny:value.
  output$rob_evaluation    <- shiny::renderUI(
    .domain_evaluation("Risk of bias"))
  # "i2_assessable" and "rare_flow" are the only two facts the domain records
  # on a rare-event analysis, where the I2 surrogate is withdrawn rather than
  # reported (R/domain_inconsistency.R). They are named here because
  # pma_facts_list() shows the keys it is given and nothing else.
  output$incon_evaluation  <- shiny::renderUI(
    .domain_evaluation("Inconsistency",
                       keys = c("i2_assessable", "rare_flow",
                                "zone_decision", "zone_counts", "i2", "tau2",
                                "q_pvalue")))
  # The reviewer's large-effect judgment (pmatools 0.11.0) is the eighth
  # Imprecision fact, past the list's six rows; pinned so it is on screen
  # beside the verdict it changed.
  output$impre_evaluation  <- shiny::renderUI(
    .domain_evaluation("Imprecision", pinned = "large_effect"))
  output$pubias_evaluation <- shiny::renderUI(
    .domain_evaluation("Publication bias"))
  output$rob_flowchart   <- shiny::renderUI(.domain_flowchart("Risk of bias"))
  output$incon_flowchart <- shiny::renderUI(.domain_flowchart("Inconsistency"))
  output$impre_flowchart <- shiny::renderUI(.domain_flowchart("Imprecision"))
  for (.id in c("rob_evaluation", "incon_evaluation", "impre_evaluation",
                "pubias_evaluation", "rob_flowchart", "incon_flowchart",
                "impre_flowchart")) {
    shiny::outputOptions(output, .id, suspendWhenHidden = FALSE)
  }

  # ----- Imprecision: the rare-event method sensitivity -------------------
  # One row per fitted method, each answering the question Core GRADE 2 asks
  # the primary. Body copy under the verdict it qualifies, not a bordered
  # block: only something that must be ANSWERED wears the accent
  # (shiny/SPEC.md 3.4.13), and there is nothing to answer here.
  #
  # The comparison is computed in grade_obj() and carried on the rated object,
  # so the sentence on screen and the sentence in the exported domain note are
  # the same sentence.
  output$impre_rare_sensitivity <- shiny::renderUI({
    g <- grade_obj()
    if (is.null(g) || !is.list(g$rare)) return(NULL)
    cross <- g$rare$crossing
    if (is.null(cross) || !cross$k_methods) return(NULL)
    thr <- .rated_threshold_for_imprecision(g)
    tab <- cross$table
    answers <- cross$answers
    .row <- function(i) {
      a <- answers[[i]]
      htmltools::div(
        style = "margin-top: 0.15rem;",
        htmltools::span(
          style = if (identical(tab$method_id[i], g$rare$method)) {
            "font-weight: 600;"
          } else "",
          sprintf("%s%s: %s %.2f (95%% CI %.2f to %.2f) - %s",
                  tab$label[i],
                  if (identical(tab$method_id[i], g$rare$method)) " (primary)"
                  else "",
                  cross$effect_scale, tab$estimate[i], tab$ci_low[i],
                  tab$ci_high[i],
                  if (is.na(a)) "no answer"
                  else if (a) "crosses" else "does not cross")))
    }
    htmltools::div(
      style = paste0("padding: 0.15rem 0 0.35rem; margin: 0.25rem 0 0.75rem; ",
                     "font-size: 0.85rem;"),
      htmltools::h5("Does the rating survive the method?",
                    style = "margin: 0 0 0.25rem; font-size: 0.95rem;"),
      htmltools::div(
        style = "font-style: italic; color: hsl(var(--muted-foreground));",
        # Same sidedness the rating was made with, off the same object the
        # table above was computed from - see .rated_worse_side().
        rare_suite_crossing_note(cross, thr,
                                 worse_side = .rated_worse_side(g))),
      lapply(seq_len(nrow(tab)), .row)
    )
  })
  shiny::outputOptions(output, "impre_rare_sensitivity",
                       suspendWhenHidden = FALSE)

  # Whether Core GRADE 3's Step 3 question is live: the automated zone tally
  # reached the opposite-sides branch, which is the only place a credible
  # subgroup explanation changes the judgment. Drives the conditionalPanel
  # around input$subgroup_explained.
  output$incon_subgroup_relevant <- shiny::reactive({
    f <- domain_fact_table("Inconsistency")
    if (is.null(f) || !"key" %in% names(f)) return(FALSE)
    dec <- f$value[f$key == "zone_decision"]
    if (!length(dec)) return(FALSE)
    # The opposite-sides branch is the one whose decision note reports
    # substantial mass in BOTH directions (.auto_inconsistency()).
    grepl("Both directions have substantial mass", dec[1], fixed = TRUE)
  })
  shiny::outputOptions(output, "incon_subgroup_relevant",
                       suspendWhenHidden = FALSE)

  # ----- Indirectness: Fig 8-2 with the routes taken lit up --------------
  # Rendered whether or not the analysis has been rated: unrated, it is the
  # plain figure, which is still the question being asked.
  output$indir_flowchart <- shiny::renderUI(.domain_flowchart("Indirectness"))
  shiny::outputOptions(output, "indir_flowchart", suspendWhenHidden = FALSE)

  # ----- Indirectness subdomain table (pmatools indirectness_table) -------
  # Surfaced deliberately: it is the only rendering of exactly what the app
  # sent to grade_meta(), it shows which element drove the worst-case fold,
  # and its footer repeats the Core GRADE 5 Table 2 gradient caveat next to
  # the judgment rather than only inside the collapsed explanation.
  output$indir_subdomain_table <- shiny::renderUI({
    if (is.null(indir_subdomains())) {
      return(htmltools::p(
        class = "pma-card-subtitle", style = "font-style: italic;",
        "No subdomain answers, so the domain rests on the overall rating."))
    }
    g <- grade_obj()
    if (is.null(g) || is.null(g$indirectness_subdomains)) {
      return(htmltools::p(
        class = "pma-card-subtitle", style = "font-style: italic;",
        "(Subdomain table not yet available - set a threshold first.)"))
    }
    ft <- tryCatch(indirectness_table(g), error = function(e) NULL)
    if (is.null(ft)) {
      return(htmltools::p(
        class = "pma-card-subtitle", style = "font-style: italic;",
        "(Subdomain table could not be rendered.)"))
    }
    htmltools::div(
      style = "margin-top: 0.75rem;",
      tryCatch(flextable::htmltools_value(ft),
               error = function(e) htmltools::p(paste("Render error:",
                                                      conditionMessage(e))))
    )
  })
  # Inside the collapsed Technical notes, which Shiny counts as hidden; a
  # suspended table would open showing the previous answers' fold.
  shiny::outputOptions(output, "indir_subdomain_table",
                       suspendWhenHidden = FALSE)

  # Helper to collect display-panel inputs for a given prefix.
  .display_args <- function(prefix) {
    pick_text <- function(id) {
      v <- input[[id]]
      if (is.null(v) || !nzchar(v)) NULL else v
    }
    lo <- input[[paste0(prefix, "_xlim_lo")]]
    hi <- input[[paste0(prefix, "_xlim_hi")]]
    xlim <- if (!is.null(lo) && !is.null(hi) && !is.na(lo) && !is.na(hi) && lo < hi) {
      c(lo, hi)
    } else NULL
    addrow_ids <- pma_forest_addrow_ids(prefix)
    list(
      title        = pick_text(paste0(prefix, "_title")),
      label_e      = pick_text(paste0(prefix, "_label_e")),
      label_c      = pick_text(paste0(prefix, "_label_c")),
      favors_left  = pick_text(paste0(prefix, "_favors_left")),
      favors_right = pick_text(paste0(prefix, "_favors_right")),
      xlim         = xlim,
      # An absent checkbox means the tab has not been rendered yet; fall back
      # to the UI default (TRUE) rather than to isTRUE(NULL). One checkbox
      # feeds both keys - plot_forest()'s two arguments are kept as they are.
      show_n       = isTRUE(input[[paste0(prefix, "_show_arm_columns")]] %||% TRUE),
      show_events  = isTRUE(input[[paste0(prefix, "_show_arm_columns")]] %||% TRUE),
      addrow_above = pma_addrow_above(input[[addrow_ids[["above"]]]]),
      addrow_below = pma_addrow_below(input[[addrow_ids[["below"]]]]),
      # Blank or negative falls back to plot_forest()'s own default of 1
      # rather than travelling on as NA: an NA reaches meta::forest(), which
      # rejects it, and plot_forest()'s error retry answers that by dropping
      # the data columns instead of reporting the value.
      digits_mean  = pma_forest_digits(input[[paste0(prefix, "_digits_mean")]]),
      digits_sd    = pma_forest_digits(input[[paste0(prefix, "_digits_sd")]])
    )
  }

  # Mirror per-plot display options into state for downstream (export) use
  shiny::observe({
    state$display$forest_rob    <- .display_args("rob")
    state$display$forest_incon  <- .display_args("incon")
    state$display$forest_indir  <- .display_args("indir")
    state$display$forest_pubias <- .display_args("pubias")
    state$display$funnel_pub    <- pma_funnel_display_args(input, "funnel_pub")
    state$display$funnel_trim   <- pma_funnel_display_args(input, "funnel_trim",
                                                           include_egger = FALSE)
  })

  # ----- RoB stratified forest plot (render generous, trim, display) -----
  output$rob_forest <- shiny::renderImage({
    obj <- state$ma
    if (is.null(obj)) {
      return(list(src = "", contentType = "image/png",
                  alt = "Run analysis first.", width = "100%"))
    }
    rob_vec <- if (!is.null(state$data) && "rob" %in% names(state$data)) {
      .study_covariate(as.character(obj$studlab), "rob", default = "*")
    } else .study_covariate(as.character(obj$studlab), "rob", default = "*")
    da <- .display_args("rob")
    some_as <- .rob_some_concerns_setting()
    pma_render_trimmed(
      width  = 1400,
      height = 400 + 80 * (obj$k %||% 0L) + 600,
      k      = obj$k,
      alt    = .forest_alt_text(.rob_forest_described() %||% obj,
                                title = da$title),
      plot_fn = function() {
        # Two strata, folded by the package with the SAME internal the
        # assessor uses (.rob_high_levels). The plot used to split studies
        # four ways - low / some / high / unknown - beside a judgment made on
        # two, so with the default boundary it disagreed with the evaluation
        # printed next to it. Not pre-folded here: rob_strata() owns that
        # vocabulary and would warn on labels invented at this call site.
        do.call(plot_forest_rob,
                c(list(meta_obj = obj, rob = rob_vec,
                       some_concerns_as = some_as), da))
      }
    )
  }, deleteFile = TRUE)

  # The stratified object the RoB forest draws, for its alt text and its
  # "Show data as table" block; built by the same package helper
  # plot_forest_rob() uses, so the words describe the strata on the plot.
  # NULL when the strata cannot be formed (the plot then shows a placeholder
  # or the unstratified forest). Warnings about unrecognised labels are the
  # plot's to raise, not this description's.
  .rob_forest_described <- shiny::reactive({
    obj <- state$ma
    if (is.null(obj)) return(NULL)
    rob_vec <- .study_covariate(as.character(obj$studlab), "rob", default = "*")
    if (!length(rob_vec) %in% c(obj$k, length(obj$studlab))) return(NULL)
    tryCatch(suppressWarnings(
      .rob_subgroup_meta(obj, rob_vec, .rob_some_concerns_setting())),
      error = function(e) NULL)
  })
  output$rob_forest_table <- shiny::renderUI({
    described <- .rob_forest_described() %||% state$ma
    if (is.null(described)) return(NULL)
    htmltools::tagList(
      pma_forest_xlim_note(described, .display_args("rob")$xlim),
      pma_forest_a11y_table(described))
  })

  .has_indir_forest_input <- function() {
    vals <- character()
    rt <- state$rob_table
    if (!is.null(rt) && "indirectness" %in% names(rt)) {
      vals <- c(vals, as.character(rt$indirectness))
    }
    study_data <- state$data
    if (!is.null(study_data) && "indirectness" %in% names(study_data)) {
      vals <- c(vals, as.character(study_data$indirectness))
    }
    vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
    length(vals) > 0
  }

  output$indir_forest_image_block <- shiny::renderUI({
    if (!.has_indir_forest_input()) return(NULL)
    htmltools::tagList(
      htmltools::h5("Forest plot stratified by Indirectness",
                    style = "margin-top: 1rem;"),
      htmltools::div(class = "pma-forest-image",
        shinycssloaders::withSpinner(
          shiny::imageOutput("indir_forest", height = "auto"),
          type = 4, color = "#0f172a", size = 0.6,
          proxy.height = "320px"))
    )
  })

  # ----- Indirectness stratified forest plot (mirror of RoB) -----
  output$indir_forest <- shiny::renderImage({
    # The rated analysis: the low-RoB refit once Fig 7-2 restricted it.
    obj <- presented_ma()
    if (is.null(obj) || !.has_indir_forest_input()) return(NULL)
    indir_vec <- if (!is.null(state$data) && "indirectness" %in% names(state$data)) {
      .study_covariate(as.character(obj$studlab), "indirectness", default = "low")
    } else .study_covariate(as.character(obj$studlab), "indirectness", default = "low")
    da <- .display_args("indir")
    pma_render_trimmed(
      width  = 1400,
      height = 400 + 80 * (obj$k %||% 0L) + 600,
      k      = obj$k,
      alt    = paste(.forest_alt_text(obj, title = da$title),
                     "Studies are grouped by indirectness."),
      plot_fn = function() {
        do.call(plot_forest_indirectness,
                c(list(meta_obj = obj, indirectness = indir_vec), da))
      }
    )
  }, deleteFile = TRUE)

  output$incon_forest_xlim_note <- shiny::renderUI({
    obj <- presented_ma()
    if (is.null(obj)) return(NULL)
    pma_forest_xlim_note(obj, .display_args("incon")$xlim)
  })

  # ----- Inconsistency forest plot (render generous, trim, display) -----
  output$incon_forest <- shiny::renderImage({
    # The rated analysis: the low-RoB refit once Fig 7-2 restricted it.
    obj <- presented_ma()
    if (is.null(obj)) {
      return(list(src = "", contentType = "image/png",
                  alt = "Run analysis first.", width = "100%"))
    }
    da <- .display_args("incon")
    pma_render_trimmed(
      width  = 1400,
      height = 200 + 80 * (obj$k %||% 0L) + 400,
      k      = obj$k,
      alt    = .forest_alt_text(obj, title = da$title),
      plot_fn = function() {
        do.call(plot_forest,
                c(list(meta_obj = obj, auto_layout = TRUE), da))
      }
    )
  }, deleteFile = TRUE)

  # ----- Publication bias: Figure 5 as a wizard --------------------------
  # The whole of it - the derived node, the breadcrumb, the question cards,
  # the reference plots and their status dots - moved to R/step3_pubias.R.
  # Called from here, at the position the block used to occupy, so the order
  # outputs are registered in is unchanged. It is a plain function, not a
  # module: every input and output id stays bare (see that file's header).
  #
  # pubias_reopen comes back because state$step3_reset() above clears it: the
  # breadcrumb click is the wizard's one piece of stored state, and a click
  # left over from the previous outcome must not decide which question the
  # next one opens on.
  pubias_wiring <- step3_pubias_server(
    input, output, session, state,
    threshold_abs_state      = threshold_abs_state,
    threshold_baseline_state = threshold_baseline_state,
    .rare_active             = .rare_active,
    .display_args            = .display_args,
    .threshold_grade_args    = .threshold_grade_args,
    presented_ma             = presented_ma)
  pubias_reopen <- pubias_wiring$reopen
  # Which wizard node is on screen; the verdict card and the summary panel
  # show Publication bias as pending until it is "result".
  pubias_node   <- pubias_wiring$node

  # Section 2 ("The evidence at a glance") and the Technical notes of every
  # domain page (R/step3_domain_page_server.R). Reads only.
  step3_domain_page_server(input, output,
                           grade_obj         = grade_obj,
                           domain_fact_table = domain_fact_table,
                           indir_subdomains  = indir_subdomains,
                           pubias_wiring     = pubias_wiring,
                           presented_ma      = presented_ma,
                           state             = state)

  # The deciding numbers inside the read-only flowchart-step cards of
  # section 3 (R/step3_node_cards.R). Reads only.
  step3_node_cards_server(output, grade_obj = grade_obj,
                          domain_fact_table = domain_fact_table)

  # output$indirectness_banner and the state$indir_reviewed flag behind it were
  # deleted here. The banner said "no indirectness judgment recorded yet", and
  # with the four PICO radios preselected there is always one - it would have
  # been dismissed by its own widgets on mount, every time. What it was really
  # reporting is now the tab's own progress marker and the Final certainty
  # banner, both driven by the confirmation checkbox.

  # The amber "you cannot get a rating until you do X" box, in one place: the
  # Final certainty panel, the SoF preview and the incomplete banner all use
  # it, and an actionable blocked state must not look different depending on
  # which of the three the reviewer is looking at.
  .alert_box <- function(head, ...) {
    htmltools::div(
      style = paste0(
        "padding: 0.75rem 1rem; background: ", PMA_ALERT_BG,
        "; border-left: 4px solid ", PMA_ALERT_FG,
        "; border-radius: 4px; font-size: 0.9rem;"),
      htmltools::strong(head), ...)
  }

  # Why is there no rating? Three answers, and until 0.5.1 two of them printed
  # the third one's text. `NULL` means "nothing has been attempted yet", which
  # is the only case the idle placeholder is honest about.
  #
  #   1. Step 2 could not run           -> amber, names the missing fields
  #   2. no decision threshold          -> amber, unchanged
  #   3. nothing attempted yet          -> the plain idle line
  no_rating_reason <- shiny::reactive({
    blocked <- step3_blocked_message(state$ma_blocked)
    if (is.null(state$ma) && !is.null(blocked)) {
      return(list(kind = "blocked", text = blocked))
    }
    # The fourth of the four gate sites, and it mirrors the same condition:
    # grade_obj() returns a rating for a superiority question with an empty
    # box, so a panel announcing "no rating, the threshold is empty" beside it
    # would be describing a state the app is not in. question_gate()$no_rating
    # is NULL on that question, and this branch is skipped with it.
    if (!is.null(state$ma) && threshold_required() && threshold_missing()) {
      return(list(kind = "threshold", text = question_gate()$no_rating))
    }
    list(kind = "idle", text = "Run analysis and configure domains.")
  })

  output$final_certainty <- shiny::renderUI({
    g <- grade_obj()
    if (is.null(g)) {
      why <- no_rating_reason()
      if (identical(why$kind, "idle")) return(htmltools::p(why$text))
      return(.alert_box("No certainty rating. ", why$text))
    }
    other_dg <- suppressWarnings(as.integer(input$other_downgrade %||% "0"))
    if (is.na(other_dg)) other_dg <- 0L
    ft <- tryCatch(
      evidence_profile(g,
                       other_text      = input$other_text,
                       other_downgrade = other_dg),
      error = function(e) NULL
    )
    if (is.null(ft)) {
      return(htmltools::p("(Evidence Profile not yet available)"))
    }
    htmltools::tags$div(
      style = "margin-top: 1rem;",
      tryCatch(flextable::htmltools_value(ft),
               error = function(e) htmltools::p(paste("Render error:",
                                                      conditionMessage(e))))
    )
  })
  # Matches cert_incomplete_banner, which sits directly above it on the same
  # tab: the panel has to be computed before the tab is revealed, or the
  # reviewer sees the previous state for a beat.
  shiny::outputOptions(output, "final_certainty", suspendWhenHidden = FALSE)

  # Whether the SoF can safely be rendered through the responder conversion.
  # sof_table() HARD-ABORTS when convert_smd_to_or = TRUE and baseline_risk
  # is absent or outside (0, 1), and when meta_obj$sm is not SMD / MD
  # (R/_pmatools/sof_table.R). All three preconditions are checked here so
  # Step 3 never renders into that abort.
  sof_convert_args <- shiny::reactive({
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    sm <- g$meta$sm %||% ""
    if (!responder_mode()) return(NULL)
    if (!sm %in% c("SMD", "MD")) return(NULL)
    p0 <- responder_p0()
    if (!responder_p0_valid()) return(NULL)
    list(
      convert_smd_to_or = TRUE,
      # sof_table() reads this only when convert_smd_to_or is TRUE, and it is
      # only ever TRUE here, so the "both" state cannot leak out of this guard
      # and reach a table that never ran the conversion.
      keep_effect_scale = keep_effect_scale_mode(),
      baseline_risk     = p0,
      threshold_label   = input$threshold_label,
      chinn_invert      = chinn_invert_derived()
    )
  })

  # Presentation fields collected in Step 2 (see step2_ui()), resolved here
  # into the exact values sof_table() wants.
  sof_follow_up <- shiny::reactive(pma_sof_follow_up(state$outcome_follow_up))
  sof_unit <- shiny::reactive({
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    pma_sof_unit(g, state$outcome_unit)
  })

  # Core GRADE 6's rare-event trap: the Difference and "With <intervention>"
  # columns are both derived by applying the pooled relative effect to a
  # baseline risk, which misleads when events are rare. Computed from the
  # analysis itself, against the risk the table is actually drawn on (the
  # responder proportion when the Chinn conversion is active).
  sof_rare_alert <- shiny::reactive({
    g <- grade_obj()
    if (is.null(g)) return(NULL)
    pma_rare_event_alert(g, baseline_risk = sof_convert_args()$baseline_risk,
                         labels = pma_arm_labels(state))
  })

  output$sof_preview <- shiny::renderUI({
    g <- grade_obj()
    if (is.null(g)) {
      # Was a bare "...", which told the reviewer nothing at all. Same three
      # answers as the certainty panel above, from the same reactive.
      why <- no_rating_reason()
      if (identical(why$kind, "idle")) return(htmltools::p(why$text))
      return(.alert_box("No Summary of Findings table. ", why$text))
    }
    # The reviewer's own arm words, from the same resolver Step 4 uses. Without
    # them this preview rendered "With intervention" and a Box 1 subject of
    # "Treatment" while the combined table one step later rendered the arm
    # values picked in Step 2 -- one table, two vocabularies.
    arms <- pma_arm_labels(state)
    args <- c(
      list(x          = g,
           # Core GRADE 6 layout for every SoF the app renders or exports;
           # see PMA_SOF_STYLE in ui_helpers.R for why it is not an option.
           style      = PMA_SOF_STYLE,
           palette    = PMA_SOF_PALETTE,
           label_intervention = arms$intervention,
           label_control      = arms$control,
           # The reactiveVal, not input$per: the radio lives on the
           # Configuration tab and is rebuilt with the step body, so the
           # state is the only thing that survives a 3 -> 2 -> 3 round trip.
           per        = display_per_state(),
           prediction = isTRUE(input$prediction),
           follow_up  = sof_follow_up(),
           unit       = sof_unit()),
      sof_convert_args() %||% list()
    )
    ft <- tryCatch(do.call(sof_table, args),
                   error = function(e) NULL)
    if (is.null(ft)) return(htmltools::p("(SoF not yet available)"))
    alert <- sof_rare_alert()
    # The rare-event caution goes into the flextable footer as well as onto
    # the page, so it travels into the exported .docx. A NULL note (no rare
    # event here) is filtered by pma_sof_add_notes(), which returns ft as is.
    #
    # The question note comes FIRST, before the rare-event caution, because it
    # frames every other footnote under the table: a Low rating means one thing
    # in a superiority claim and something close to its opposite in an
    # equivalence one, and a reader who has not been told which claim was rated
    # has no way to read the rest. Derived from the rated object rather than
    # from question_state(), so the number in it is the number the rating used.
    ft <- pma_sof_add_notes(
      ft, list(pma_question_note(g, per = display_per_state()), alert$note))
    htmltools::tagList(
      pma_rare_event_banner(alert),
      pma_sof_scroller(
        tryCatch(flextable::htmltools_value(ft),
                 error = function(e)
                   htmltools::p(paste("SoF render error:",
                                      conditionMessage(e)))))
    )
  })
  shiny::outputOptions(output, "sof_preview", suspendWhenHidden = FALSE)

  # The responder-conversion settings are owned by Step 3 (Configuration
  # tab), not by app.R's display observer. Step 4's export_bundle() gets the
  # same guarded values the Step 3 preview uses, so it cannot walk into
  # sof_table()'s abort - which is reachable otherwise, because an
  # input$sof_presentation left on "responder" from an earlier SMD run
  # survives a switch to RoM (hiding a radio does not reset it).
  shiny::observe({
    ca <- sof_convert_args()
    state$display$convert       <- !is.null(ca)
    state$display$baseline_risk <- ca$baseline_risk
    state$display$chinn_invert  <- isTRUE(ca$chinn_invert)
    # Mirrored from the guarded reactive, not from the input: an outcome whose
    # conversion was refused must not carry a "both" that Step 4 would then
    # hand to a table showing one presentation.
    state$display$keep_effect_scale <- isTRUE(ca$keep_effect_scale)
    # threshold_label is NOT written here. app.R's display observer already
    # mirrors input$threshold_label into the same field, and two observers
    # writing one key with different answers (NULL off the responder route,
    # the raw input on it) invalidate each other forever - the session never
    # goes idle again and no output updates. It needs no guard of its own:
    # nothing reads it unless state$display$convert is TRUE, and that IS the
    # guarded value.
    # Resolved presentation fields, so Step 4 builds the exported SoF from
    # exactly the values this preview used.
    state$display$follow_up     <- sof_follow_up()
    state$display$unit          <- sof_unit()
  })

  # Read-only echo of the outcome name: it is owned by Step 2, so Step 3 shows
  # it (the SoF row label depends on it) without offering a second, divergent
  # field to edit.
  output$outcome_name_echo <- shiny::renderUI({
    # state$outcome_name is only ever written on a SUCCESSFUL run and is
    # deliberately never cleared (see the observer in step2_ma.R), so once the
    # reviewer empties the Step 2 field this echo goes on printing the old name
    # next to a Final certainty panel that says there is no analysis. Read the
    # live blocked state instead: when the analysis is held up on an
    # outcome-identity field, say that rather than a value that is no longer in
    # the form.
    identity_missing <- step3_blocked_identity(state$ma_blocked)
    name_missing <- STEP2_IDENTITY_FIELD_LABELS[["outcome_name"]] %in%
                    identity_missing
    nm <- if (name_missing) "(cleared in Step 2)" else
            state$outcome_name %||% "(not set)"
    # Raw value, not sof_follow_up(): that one already carries the
    # "Follow-up: " prefix the table cell needs, and the label supplies it
    # here.
    fu <- state$outcome_follow_up
    if (!is.null(fu) && !nzchar(trimws(fu))) fu <- NULL
    un <- sof_unit()
    htmltools::tagList(
      if (length(identity_missing)) htmltools::p(
        class = "pma-card-subtitle",
        htmltools::tags$strong("No analysis. "),
        paste0("Step 2 is missing: ", paste(identity_missing, collapse = ", "),
               ". Nothing below is being rated until it is filled in.")
      ) else NULL,
      htmltools::p(class = "pma-card-subtitle",
        "Outcome name: ", htmltools::tags$strong(nm),
        " - set in Step 2 (Model configuration)."),
      htmltools::p(class = "pma-card-subtitle",
        "Follow-up: ",
        htmltools::tags$strong(fu %||% "(not set)"),
        " - shown under the outcome name in the Summary of Findings table ",
        "and saved with this outcome. Set in Step 2."),
      if (!is.null(un)) htmltools::p(class = "pma-card-subtitle",
        "Unit of the Difference column: ", htmltools::tags$strong(un),
        ".") else NULL
    )
  })

  # Read-only echo of the outcome direction. small_values is set in Step 2 and
  # was invisible in Step 3 even though it flips the direction gate in Risk of
  # Bias (and, on the continuous path, the sign of the responder odds ratio).
  # Boxed like Control-group risk, Decision threshold, Presentation of event
  # rates: it is one of the things the five domains depend on, and it used to
  # float between the boxes as though it were a caption for one of them.
  # Editing stays in Step 2.
  output$direction_echo <- shiny::renderUI({
    sv <- state$small_values
    label <- if (identical(sv, "desirable")) {
      "Favorable - a smaller value of this outcome is better"
    } else if (identical(sv, "undesirable")) {
      "Unfavorable - a smaller value of this outcome is worse"
    } else {
      "(not set)"
    }
    .config_section(
      "Outcome direction",
      htmltools::p(class = "pma-card-subtitle", style = "margin: 0;",
        htmltools::tags$strong(label),
        " - set in Step 2. It tells Imprecision and the Summary of Findings ",
        "which side of the threshold is the worse one.")
    )
  })
  shiny::outputOptions(output, "direction_echo", suspendWhenHidden = FALSE)

  # How the derived direction lands in the responder conversion.
  output$chinn_direction_echo <- shiny::renderUI({
    inv <- chinn_invert_derived()
    htmltools::p(class = "pma-card-subtitle",
      "Direction of the responder odds ratio: ",
      htmltools::tags$strong(
        if (inv) "sign flipped" else "as analysed"),
      if (inv) {
        paste0(" - a smaller value of this outcome is better, so the sign of ",
               "the standardized mean difference is flipped to put the ",
               "intervention above 1. Derived from the Step 2 direction ",
               "answer; not asked again here.")
      } else {
        paste0(" - a larger value of this outcome is better, so the ",
               "standardized mean difference is used as analysed. Derived ",
               "from the Step 2 direction answer; not asked again here.")
      })
  })
  shiny::outputOptions(output, "chinn_direction_echo",
                       suspendWhenHidden = FALSE)

  # Pointer left where the responder-conversion controls used to be.
  output$display_options_config_note <- shiny::renderUI({
    obj <- state$ma
    if (is.null(obj)) return(NULL)
    if (step3_is_binary_outcome(obj, input$outcome_type)) return(NULL)
    htmltools::p(class = "pma-card-subtitle",
      "How this outcome is presented - as a proportion of responders or as ",
      "the summary measure itself - is set on the Configuration tab, ",
      "together with the control-group responder proportion and the ",
      "definition of the threshold of clinical interest.")
  })

  # Smart defaults for the four Step 3 forest display panels. Only state$ is
  # read: while the user is on Step 3, the Step 2 body (and therefore
  # input$experimental_label / input$control_label) does not exist.
  #
  # The title these prefill is what the export carries too: the app hands the
  # panel's values to export_bundle(), whose own "(stratified by RoB)" default
  # only fires when a title reaches it blank.
  .forest_label_defaults <- shiny::reactive({
    iv  <- state$arm_e %||% ""
    ct  <- state$arm_c %||% ""
    fav <- pma_favors_labels(state$small_values, iv, ct)
    list(title = state$outcome_name %||% "", label_e = iv, label_c = ct,
         favors_left = fav$left, favors_right = fav$right)
  })
  # The suffix starts on its OWN LINE, not after a space: the outcome name plus
  # the stratification ran wide enough that the wrapped title reached down into
  # the column headers (Events / N / OR (95% CI) / Weight). plot_forest()
  # honours "\n" as an explicit break (SPEC.md 4.3), and the Title field is a
  # textarea for the same reason - an <input type="text"> would strip it.
  #
  # Publication bias gets NO suffix. Its plot is a two-group figure whose
  # subgroup heading already reads "available" / "missing results", so the
  # suffix said the same thing a second time while costing a title line.
  #
  # Indirectness breaks the same way. Only Risk of Bias was reported as
  # overlapping, but the two plots are built by the same call with suffixes of
  # the same order of length, so the one that was not reported yet is the one
  # whose outcome name happened to be short enough. Both break; a stratified
  # title reading alike on both tabs is also one less thing to explain.
  .forest_title_suffix <- c(
    rob    = "\n(stratified by Risk of Bias)",
    incon  = "",
    indir  = "\n(stratified by Indirectness)",
    pubias = ""
  )
  for (.pfx in names(.forest_title_suffix)) {
    # local() binds the prefix per iteration; without it all four panels would
    # be wired to the last prefix.
    local({
      p <- .pfx
      pma_autofill_forest_panel(input, session, prefix = p,
                                values_fn = .forest_label_defaults,
                                title_suffix = .forest_title_suffix[[p]])
    })
  }

  # ----- Banking the current outcome into state$outcomes ------------------
  # Key for the saved outcome: the Outcome name entered in Step 2. The label
  # is what grade_table() prints in the Outcome column, so keeping the two
  # identical avoids a second, divergent name field.
  #
  # NULL, not a fallback label, when the name is blank. The fallback used to be
  # the literal "Outcome", and with the save automatic that string would be
  # banked as a row every time begin_new_outcome(identity = TRUE) blanked the
  # name. A nameless outcome is not saveable; Step 2 asks for the name anyway.
  .save_key <- shiny::reactive({
    nm <- trimws(state$outcome_name %||% "")
    if (nzchar(nm)) nm else NULL
  })

  .save_blocked_reasons <- shiny::reactive({
    reasons <- character()
    if (is.null(state$ma)) {
      reasons <- c(reasons, "run the meta-analysis in Step 2")
    }
    if (is.null(grade_obj())) {
      reasons <- c(reasons, "produce a certainty rating")
    }
    unconf <- pma_unconfirmed_domains(domain_confirmed())
    if (length(unconf)) {
      reasons <- c(reasons, paste0("review and confirm: ",
                                   paste(unconf, collapse = ", ")))
    }
    reasons
  })

  # output$autosave_status used to render a line here reporting what the
  # auto-save had done, at the end of the Final certainty tab. Its section is
  # gone (see step3_ui()); the same answer is on Step 4, where the saved rows
  # are listed and counted beside the table they build.

  # Signature of the dataset currently loaded in Step 1. Used to stamp each
  # banked outcome so Step 4 can flag rows that came from a different dataset
  # (see pma_dataset_signature()).
  .current_signature <- shiny::reactive(pma_dataset_signature(state$data))

  .store_outcome <- function(key, g) {
    # Follow-up and unit are per-outcome, so they are banked ON the saved
    # object rather than read from the live Step 2 fields at render time -
    # otherwise the combined Step 4 table would print the current outcome's
    # follow-up against every earlier row. grade_table(style = "bmj") picks
    # these up per row via .display_arg_from_outcomes() (grade_table.R), which
    # is why Step 4 passes no follow_up / unit argument of its own.
    g$follow_up <- sof_follow_up()
    g$unit      <- pma_sof_unit(g, state$outcome_unit)
    # grade_table() labels rows by list name, so the object's own outcome_name
    # is aligned with the key for any downstream single-outcome use of it.
    g$outcome_name <- key
    # Same reasoning one level up: the ZIP is built from every banked outcome
    # at once, so the display arguments its plots are drawn with, how this row
    # is presented (as the effect, or as a proportion of responders), and the
    # data it was pooled from, all have to travel on the outcome too. Read at
    # download time they would describe whichever outcome is on screen.
    g <- pma_bank_export_material(g, display = state$display,
                                  pubias_missing = state$pubias_missing,
                                  rare = if (isTRUE(state$rare_mode_active))
                                           state$rare,
                                  data = state$data,
                                  # state, not input: the Step 2 widgets are
                                  # destroyed while Step 3 is on screen.
                                  experimental_label = state$arm_e,
                                  control_label      = state$arm_c)
    attr(g, PMA_SAVED_AT_ATTR) <- Sys.time()
    # Provenance stamp: which dataset this rating was made on.
    attr(g, PMA_DATASET_SIGNATURE_ATTR) <- pma_dataset_signature(state$data)
    outs <- pma_upsert_outcome(state$outcomes, key, g, state$outcome_uid)
    state$outcomes <- outs
    # One notification id, so re-banking the same outcome replaces the toast
    # instead of stacking a new one on every recompute.
    shiny::showNotification(
      sprintf("Saved \"%s\" (%s certainty). %d outcome(s) in the Step 4 table.",
              key, g$certainty %||% "-", length(outs)),
      id = "pma_outcome_saved", type = "message", duration = 4)
  }

  # ----- Auto-save --------------------------------------------------------
  # Confirming all six domains IS the reviewer's statement that the rating is
  # finished (SPEC 3.4.13); a Save button behind that statement could only be
  # forgotten, and regularly was - six ticks, then an empty Step 4 table.
  #
  # req() on the step first, and before anything else is read. All four step
  # servers are wired unconditionally in app.R, and grade_obj() /
  # domain_confirmed() read Step 3 input$ widgets that are destroyed whenever
  # another step's body renders. Off-step this must not even take the
  # dependency, let alone act on the teardown values.
  .autosave_pending <- shiny::reactive({
    shiny::req(identical(as.integer(state$step), 3L))
    list(gen     = state$outcome_gen,
         key     = .save_key(),
         grade   = grade_obj(),
         blocked = .save_blocked_reasons())
  })

  # Every keystroke in a rationale field and every nudge of the threshold
  # recomputes grade_obj(). Without the debounce each of those is a write.
  .autosave_debounced <- shiny::debounce(.autosave_pending,
                                         STEP3_AUTOSAVE_DEBOUNCE_MS)

  shiny::observe({
    pending <- .autosave_debounced()
    # The generation the save was queued FOR. begin_new_outcome() bumps the
    # counter and blanks the outcome name in one tick, so a save that crossed
    # the bump would bank the outgoing rating under whatever is on screen now.
    shiny::req(identical(pending$gen, shiny::isolate(state$outcome_gen)))
    shiny::req(length(pending$blocked) == 0L)
    shiny::req(!is.null(pending$key), !is.null(pending$grade))
    # isolate(), or this never stops: .store_outcome() reads state$outcomes to
    # upsert into it and then writes it back, which would invalidate this
    # observer and re-fire it forever. Everything the save depends on is
    # already in `pending`; the rest is read as of now, on purpose.
    shiny::isolate(.store_outcome(pending$key, pending$grade))
  })

  # ----- Row order and primary outcomes -----------------------------------
  # state$outcomes stays a plain named list (see the note on
  # pma_outcomes_list()), so the reordering rules are borrowed rather than
  # reimplemented: a pmatools_set is built for the call, reorder_outcomes() /
  # set_primary() validate and apply it, and only the result is kept. Moving
  # the app's storage to the class would change the ZIP's directory layout,
  # which is a separate step.
  #
  # All three observers live here although the list they serve is now on
  # Step 4 and nowhere else. Moving them would mean moving .outcome_set() and
  # the state$sof_primary handling with them, both step3-local - a refactor
  # the reviewer would not see. The input ids are set from the rendered HTML
  # (pma_saved_outcomes_ui()), so which step renders the list does not matter.

  shiny::observeEvent(input$outcome_delete, {
    key  <- as.character(input$outcome_delete)[1]
    outs <- pma_outcomes_list(state$outcomes)
    if (!key %in% names(outs)) return()
    outs[[key]] <- NULL
    state$outcomes <- outs
    state$sof_primary <- intersect(state$sof_primary %||% character(0),
                                   names(outs))
    shiny::showNotification(sprintf("Removed \"%s\" from the saved outcomes.", key),
                            type = "message", duration = 4)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$outcome_move, {
    info <- input$outcome_move
    key  <- as.character(info$name %||% "")[1]
    dir  <- as.character(info$dir  %||% "")[1]
    outs <- pma_outcomes_list(state$outcomes)
    nms  <- names(outs)
    i <- match(key, nms)
    if (is.na(i)) return()
    j <- if (identical(dir, "up")) i - 1L else i + 1L
    if (j < 1L || j > length(nms)) return()
    new_order <- nms
    new_order[c(i, j)] <- nms[c(j, i)]
    set <- tryCatch(
      reorder_outcomes(.outcome_set(outs, state$sof_primary), new_order),
      error = function(e) {
        shiny::showNotification(paste("Could not reorder:", conditionMessage(e)),
                                type = "error", duration = 6)
        NULL
      })
    if (is.null(set)) return()
    state$outcomes <- set$outcomes[set$order]
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$outcome_primary, {
    key  <- as.character(input$outcome_primary$name %||% "")[1]
    outs <- pma_outcomes_list(state$outcomes)
    if (!key %in% names(outs)) return()
    cur <- intersect(state$sof_primary %||% character(0), names(outs))
    new <- if (key %in% cur) setdiff(cur, key) else c(cur, key)
    set <- tryCatch(
      set_primary(.outcome_set(outs), if (length(new)) new else NULL),
      error = function(e) {
        shiny::showNotification(
          paste("Could not set the primary outcomes:", conditionMessage(e)),
          type = "error", duration = 6)
        NULL
      })
    if (is.null(set)) return()
    state$sof_primary <- set$primary
  }, ignoreInit = TRUE)

  # ----- Per-study RoB / Indirectness editors (synced with Step 1) -----
  .step3_bulk_set <- function(col, value) {
    rob_table <- state$rob_table
    if (is.null(rob_table)) return()
    rob_table[[col]] <- value
    state$rob_table <- rob_table
  }

  shiny::observeEvent(input$step3_rob_set_low,    { .step3_bulk_set("rob", "low")  })
  shiny::observeEvent(input$step3_rob_set_some,   { .step3_bulk_set("rob", "some") })
  shiny::observeEvent(input$step3_rob_set_high,   { .step3_bulk_set("rob", "high") })
  shiny::observeEvent(input$step3_rob_clear,      { .step3_bulk_set("rob", NA_character_) })
  shiny::observeEvent(input$step3_indir_set_low,  { .step3_bulk_set("indirectness", "low")  })
  shiny::observeEvent(input$step3_indir_set_some, { .step3_bulk_set("indirectness", "some") })
  shiny::observeEvent(input$step3_indir_set_high, { .step3_bulk_set("indirectness", "high") })
  shiny::observeEvent(input$step3_indir_clear,
                      { .step3_bulk_set("indirectness", NA_character_) })

  output$step3_rob_editor <- DT::renderDT({
    rob_table <- state$rob_table
    if (is.null(rob_table)) {
      return(DT::datatable(data.frame(message = "Load data in Step 1 first."),
                           options = list(dom = "t"), rownames = FALSE))
    }
    some_as <- .rob_some_concerns_setting()
    tbl <- rob_table[, "studlab", drop = FALSE]
    tbl[["RoB 2 judgment"]] <- pma_study_level_column(
      rob_table$rob, "step3_rob_choice", PMA_ROB2_CHOICES)
    tbl[["Risk group"]] <- .rob_risk_group(rob_table$rob, some_as)
    dt <- DT::datatable(
      tbl,
      # Nothing here is DT-editable any more: the judgment is a <select> the
      # reviewer picks from (see pma_study_level_select()), and "Risk group"
      # is derived from it. Everything but the select column stays escaped --
      # a study label is user data and arrives from an uploaded file.
      escape   = c("studlab", "Risk group"),
      options  = list(pageLength = 25, dom = "tip", scrollX = TRUE),
      rownames = FALSE
    )
    DT::formatStyle(
      dt, "Risk group",
      color = DT::styleEqual(
        c("Low", "Low (some concerns)", "Low (unrated)"),
        rep("#166534", 3), default = "#b45309"),
      fontWeight = "600")
  })
  # The editor sits in a collapsed <details>. Suspended, it does not pick up a
  # change to the low/high boundary made while it is closed, so the derived
  # "Risk group" column would be stale the next time it is opened.
  shiny::outputOptions(output, "step3_rob_editor", suspendWhenHidden = FALSE)

  output$step3_indir_editor <- DT::renderDT({
    rob_table <- state$rob_table
    if (is.null(rob_table)) {
      return(DT::datatable(data.frame(message = "Load data in Step 1 first."),
                           options = list(dom = "t"), rownames = FALSE))
    }
    tbl <- rob_table[, "studlab", drop = FALSE]
    tbl[["Indirectness"]] <- pma_study_level_column(
      rob_table$indirectness, "step3_indir_choice", PMA_INDIRECTNESS_CHOICES)
    DT::datatable(
      tbl,
      escape   = "studlab",
      options  = list(pageLength = 25, dom = "tip", scrollX = TRUE),
      rownames = FALSE
    )
  })

  # The dropdown offers nothing else, so this guards against a hand-crafted
  # message rather than against a typo -- which is the point of replacing the
  # free-text cell: a reviewer can no longer land a study in the "unknown"
  # stratum by mistyping, silently, where the app showed no warning.
  .step3_level_choice <- function(info, choices) {
    if (is.null(info)) return(NULL)
    row <- suppressWarnings(as.integer(info$row))
    if (length(row) != 1L || is.na(row)) return(NULL)
    val <- as.character(info$value %||% "")[1]
    if (!nzchar(val)) return(list(row = row, value = NA_character_))
    if (!val %in% choices) return(NULL)
    list(row = row, value = val)
  }

  .step3_apply_choice <- function(info, col, choices) {
    rob_table <- state$rob_table
    if (is.null(rob_table)) return()
    hit <- .step3_level_choice(info, choices)
    if (is.null(hit) || hit$row < 1L || hit$row > nrow(rob_table)) return()
    rob_table[[col]][hit$row] <- hit$value
    state$rob_table <- rob_table
  }

  shiny::observeEvent(input$step3_rob_choice, {
    .step3_apply_choice(input$step3_rob_choice, "rob", PMA_ROB2_CHOICES)
  })

  shiny::observeEvent(input$step3_indir_choice, {
    .step3_apply_choice(input$step3_indir_choice, "indirectness",
                        PMA_INDIRECTNESS_CHOICES)
  })

  # Sync state$rob_table back into state$data so grade_meta picks up edits
  # made on Step 3 immediately (without re-running Step 1 commit).
  shiny::observe({
    rt <- state$rob_table
    study_data  <- state$data
    if (is.null(rt) || is.null(study_data)) return()
    shiny::isolate({
      idx <- match(as.character(study_data$studlab), as.character(rt$studlab))
      changed <- FALSE
      if (any(!is.na(rt$rob))) {
        new_rob <- rt$rob[idx]
        # tibble's `$` warns on an absent column, so ask names() instead.
        cur_rob <- if ("rob" %in% names(study_data)) {
          study_data$rob
        } else {
          rep(NA_character_, nrow(study_data))
        }
        if (!identical(as.character(cur_rob), new_rob)) {
          study_data$rob <- new_rob
          changed <- TRUE
        }
      }
      if (any(!is.na(rt$indirectness))) {
        new_indir <- rt$indirectness[idx]
        cur_indir <- if ("indirectness" %in% names(study_data)) {
          study_data$indirectness
        } else {
          rep(NA_character_, nrow(study_data))
        }
        if (!identical(as.character(cur_indir), new_indir)) {
          study_data$indirectness <- new_indir
          changed <- TRUE
        }
      }
      if (changed) state$data <- study_data
    })
  })

  state$step3_commit <- function() TRUE
}
