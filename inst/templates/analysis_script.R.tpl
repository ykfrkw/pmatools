# pmatools auto-generated reproducibility script
# Generated: {{timestamp}}
# pmatools version: {{pmatools_version}}
#
# To reproduce: place this file alongside data_long.csv and run
#   Rscript analysis.R
# or open in RStudio and source line by line.

library(pmatools)

# ----- 1. Load data -----
data <- ingest_data("data_long.csv", format = "long")

# ----- 2. Meta-analysis -----
ma <- run_ma(
  data,
  outcome_type = "{{outcome_type}}",
  sm           = "{{sm}}",
  method       = {{method_arg}},
  method.tau   = "{{method_tau}}",
  random       = {{random}},
  common       = {{common}},
  hakn         = {{hakn}},
  prediction   = {{prediction}},
  incr         = {{incr}}{{arm_labels_arg}}{{subgroup_arg}}
)

# ----- 3. GRADE certainty assessment -----
g <- grade_meta(
  ma,
{{rule_set_line}}  study_design            = "{{study_design}}",
  rob                     = {{rob_arg}},
  rob_rationale           = {{rob_rationale_arg}},
  rob_some_concerns       = "{{rob_some_concerns}}",
  rob_overrides           = {{rob_overrides_arg}},
  rob_override_rationale  = {{rob_override_rationale_arg}},
  rob_dominant_threshold  = {{rob_dom_threshold}},
  rob_refit               = {{rob_refit_arg}},
  rob_inflation_threshold = {{rob_inf_threshold}},
  rob_direction_check     = {{rob_direction_check_arg}},
  rob_subgroup_alpha      = {{rob_subgroup_alpha}},
  rob_dominated           = {{rob_dominated_arg}},
  rob_substantial_difference = {{rob_substantial_difference_arg}},
  rob_flowchart_rationale = {{rob_flowchart_rationale_arg}},
  small_values            = {{small_values_arg}},
  indirectness            = {{indirectness_arg}},
  indirectness_dominant_threshold = {{indirectness_dom_threshold}},
  indirectness_rationale  = {{indirectness_rationale_arg}},
  indirectness_subdomains = {{indirectness_subdomains_arg}},
  inconsistency           = {{inconsistency_arg}},
  inconsistency_rationale = {{inconsistency_rationale_arg}},
  inconsistency_ci_diff            = {{inconsistency_ci_diff_arg}},
  inconsistency_threshold_side     = {{inconsistency_side_arg}},
  inconsistency_subgroup_explained = {{inconsistency_subgroup_arg}},
  imprecision             = {{imprecision_arg}},
  imprecision_rationale   = {{imprecision_rationale_arg}},
  threshold_type          = "{{threshold_type}}",
  threshold               = {{threshold_arg}},
  threshold_scale         = "{{threshold_scale}}",
  threshold_baseline      = {{threshold_baseline_arg}},
  require_threshold       = {{require_threshold_arg}},
  rating_target           = {{rating_target_arg}},
  rating_target_rationale = {{rating_target_rationale_arg}},
  threshold_sides         = "{{threshold_sides}}",
  plain_language_frame    = {{plain_language_frame_arg}},
  outcome_type            = "{{ois_outcome_type}}",
  ois_events              = {{ois_events_arg}},
  ois_n                   = {{ois_n_arg}},
  ois_alpha               = {{ois_alpha_arg}},
  ois_beta                = {{ois_beta_arg}},
  ois_p0                  = {{ois_p0_arg}},
  ois_p1                  = {{ois_p1_arg}},
  ois_rrr                 = {{ois_rrr_arg}},
  ois_delta               = {{ois_delta_arg}},
  ois_sd                  = {{ois_sd_arg}},
  baseline_risk           = {{baseline_risk_arg}},
  pubias_important_effect = {{pubias_important_arg}},
  pubias_small_industry   = {{pubias_small_industry_arg}},
  pubias_funnel_asymmetry = {{pubias_funnel_arg}},
  pubias_unpublished      = {{pubias_unpub_arg}},
  pubias_registry_complete = {{pubias_registry_arg}},
  pubias_rationale        = {{pubias_rationale_arg}},
  rare_flow               = {{rare_flow_arg}},
  rare_one_arm_total_zero = {{rare_one_arm_zero_arg}},
  rare_method             = {{rare_method_arg}},
  large_effect            = {{large_effect_arg}},
  large_effect_rationale  = {{large_effect_rationale_arg}},
  ci_ratio_shortcut       = {{ci_ratio_shortcut_arg}},
  ci_ratio_scale          = {{ci_ratio_scale_arg}},
  outcome_name            = "{{outcome_name}}"
)

print(g)
summary(g)

# ----- 4. Plots -----
# g$meta is the analysis that was rated: the low risk of bias refit when Core
# GRADE Guide Fig 7-2 restricted the evidence, otherwise `ma` itself.
plot_forest(g$meta, title = "{{outcome_name}}")
plot_funnel(g$meta)
if (isTRUE(g$rob_refit)) {
  # The all-studies analysis, as the sensitivity analysis it is.
  plot_forest(g$meta_full, title = paste0(
    "{{outcome_name}} (all studies) - ",
    "Sensitivity analysis including high risk of bias studies"))
}
{{rare_block}}

# ----- 5. SoF table -----
sof <- sof_table(g, style = "{{sof_style}}", per = {{per}},
                 prediction = {{sof_prediction}}{{display_args}}{{convert_args}})
{{sof_notes_block}}print(sof)

# ----- 6. Appendix report (docx) -----
grade_report(
  outcomes    = list("{{outcome_name}}" = g),
  primary     = "{{outcome_name}}",
  style       = "{{sof_style}}",
  format      = "docx",
  output_dir  = ".",
  output_file = "grade_appendix"
)
