# grade_meta.R - the front door: one meta-analysis in, one rating out
#
# grade_meta() rates the certainty of a body of evidence from a {meta} object,
# following the BMJ 2025 Core GRADE series. It is the function almost every
# caller reaches for first, and the only one that sees the whole rating at once:
# it validates the entry gates, resolves the threshold and the rating target,
# calls each of the five domain assessors in turn, sums their downgrades into a
# certainty, and returns the pmatools object the rest of the package renders,
# exports and prints.
#
# Almost nothing is decided here. Every domain judgment belongs to its own file
# (R/domain_rob.R, domain_inconsistency.R, domain_imprecision.R,
# domain_indirectness.R, domain_pubias.R) and the choice of what the rating is
# about belongs to R/rating_target.R. What this file owns is the ORDER those
# happen in, the arguments they are handed, and the single object they are
# gathered into -- so a helper belongs here only when it concerns the run as a
# whole rather than one domain of it.

#' Assess certainty of evidence (Core GRADE series) from a meta-analysis object
#'
#' @description
#' Run the BMJ 2025 Core GRADE assessment on a meta-analysis object and
#' return per-domain judgments and final certainty.
#'
#' @param meta_obj A meta-analysis object from the \{meta\} package
#'   (\code{metabin}, \code{metacont}, \code{metagen}, etc.).
#' @param study_design Starting certainty. \code{"RCT"} (default, starts at High)
#'   or \code{"obs"} (observational, starts at Low).
#' @param rob Risk of bias judgment. One of:
#'   \itemize{
#'     \item A scalar GRADE level (see \code{grade_meta}'s "Domain judgment
#'       levels" section) — used as-is (flowchart not applied).
#'     \item A character vector of length k (one per study) — Core GRADE
#'       Guide Fig 7-2 flowchart applied (formerly Core GRADE 4 Fig 2):
#'       dominated evidence is rated down one level; otherwise the high and
#'       low risk of bias estimates are compared to choose the analysis set.
#'       See \code{rob_direction_check} for the 0.5.x behaviour.
#'     \item A column name in \code{meta_obj$data} containing per-study RoB judgments
#'       — same flowchart logic applied.
#'     \item \code{NULL} (default): treated as \code{"not_serious"}.
#'   }
#'   \strong{Breaking change (v0.4.0)}: passing a scalar GRADE level bypasses
#'   the automated flowchart and therefore requires \code{rob_rationale}.
#' @param rob_rationale Free-text justification, required whenever \code{rob}
#'   is supplied as a scalar GRADE level (manual override of the automated
#'   Risk of Bias flowchart). Recorded in the domain notes as
#'   \code{"Manual override (<judgment>): <rationale>"} and propagated to
#'   \code{\link{evidence_profile}}, \code{\link{grade_report}} and
#'   \code{\link{export_bundle}} outputs (Core GRADE transparency principle).
#'   Not used for per-study vectors or column-name input (automated
#'   assessment). Default \code{NULL}.
#' @param rob_some_concerns (v0.5) How studies rated \code{"some concerns"}
#'   are folded into the binary low/high classification that Core GRADE 4
#'   Fig 2 (now Core GRADE Guide Fig 7-2) operates on. \code{"low"} (default as
#'   of 0.6.0) or \code{"high"} (the default in 0.5.1 and 0.5.2). Changing it changes which studies count toward
#'   the high-RoB weight share and therefore the dominance gate. Only used when
#'   \code{rob} is a vector or column name.
#'
#'   \strong{Core GRADE 4 does not define this fold.} The phrase "some
#'   concerns" never appears in the article; it comes from three-level tools
#'   such as RoB 2. Core GRADE 4 asks only for a binary verdict per study —
#'   verbatim, "For simplicity, however, Core GRADE users can assess the
#'   overall risk of bias in individual studies as low or high" — and the
#'   examples it gives set the low/high boundary by \emph{counting high-risk
#'   items}, not by mapping an intermediate category: one review took a trial
#'   as high risk "if at least one item was rated as high risk of bias",
#'   another "required two or more of the seven items ... rated as high risk of
#'   bias", a third counted a study high "only if three or more of the eight
#'   items were assessed as high risk of bias". Core GRADE 4 then declines to
#'   settle the question: "The choice of threshold--high risk of bias in only
#'   one or more than one item or category--may be an issue that will be
#'   impossible to resolve". Whichever value you pass here is your own
#'   operational choice, and it is worth recording it alongside the item-count
#'   rule your review actually used.
#'
#'   \strong{The default is \code{"low"} as of 0.6.0}, by owner decision.
#'   Since the source settles nothing, the default is pmatools' choice: a
#'   \code{"some concerns"} study counts on the low risk of bias side unless
#'   you say otherwise. Pass \code{"high"} if your review reads
#'   \code{"some concerns"} as the stricter of the worked boundaries above
#'   (\emph{at least one item} at high risk of bias). A rating made with
#'   0.5.1 or 0.5.2 without this argument reproduces only if you now pass
#'   \code{rob_some_concerns = "high"} explicitly, or pass
#'   \code{rule_set = "core_grade_bmj_2025"}, under which an unsupplied
#'   \code{rob_some_concerns} defaults to \code{"high"}. The Shiny app defaults
#'   to \code{"low"} as well.
#' @param rob_overrides (v0.5) Optional named character vector of study-level
#'   Risk-of-Bias overrides keyed on \code{meta_obj$studlab}, e.g.
#'   \code{c("Smith 2020" = "high")}. Values accept the same vocabulary as
#'   \code{rob}. Keys that match no study label abort (a typo must never be
#'   silently ignored). Every override is recorded in the domain notes as
#'   \code{"Study-level override: <studlab> <from> -> <to> (<rationale>)"}.
#' @param rob_override_rationale (v0.5) Named character vector of
#'   justifications, one per \code{rob_overrides} key. A missing rationale
#'   aborts (Core GRADE transparency principle). Default \code{NULL}.
#' @param rob_dominant_threshold (v0.5, reinstated) Weight share at or above
#'   which the body of evidence counts as \emph{dominated} by high-RoB studies
#'   in Core GRADE Guide Fig 7-2 (first decision node; formerly Core GRADE 4
#'   Fig 2). The figure's footnote offers two candidate values —
#'   "\code{>65\%} weight or \code{>=55\%} weight = possibly dominating" — and
#'   pmatools defaults to the conservative one, \code{0.55}, with a \code{>=}
#'   comparison so that exactly 55 percent counts as dominated. Pass
#'   \code{0.65} for the stricter reading. Dominated evidence is rated down one
#'   level (\code{"serious"}) and analysed in full.
#'   The share is computed from the inverse-variance study weights; when those
#'   are unavailable the count share is used instead and the domain note says
#'   so. When neither is computable, dominance is assumed (conservative).
#'   Only used when \code{rob} is a vector or column name.
#' @param rob_refit (v0.5) Logical, default \code{TRUE}. When the flowchart
#'   reaches the "use only low risk of bias studies" leaf (not dominated, but
#'   substantial differences between the high- and low-RoB estimates), refit
#'   the meta-analysis on the low-RoB subset so that every downstream domain,
#'   the rating target, the baseline risk and the SoF table use the restricted
#'   estimate. Set to \code{FALSE} to keep the full analysis and receive the
#'   recommendation only (\code{$rob_analysis_set} is still
#'   \code{"low_only"}). A refit is skipped, with a warning, when fewer than
#'   two low-RoB studies remain or when \code{update()} fails.
#' @param rob_inflation_threshold (v0.2) Threshold for the relative change of
#'   the pooled estimate when high-RoB studies are excluded, computed on the
#'   absolute analysis scale: \eqn{(|TE_{all}| - |TE_{low}|) / |TE_{low}|},
#'   where \eqn{TE_{low}} is the inverse-variance weighted mean of the
#'   low/some-concerns RoB studies. Default
#'   \code{PMA_ROB_INFLATION_THRESHOLD} (\code{0.20}, 20 percent), compared
#'   strictly (\code{>}).
#'
#'   \strong{Default use (v0.6)}: it operationalises the undominated
#'   branch's "Are there substantial differences in estimate of effect between
#'   high and low risk of bias studies?" node, symmetrically. The answer is
#'   yes when the two estimates fall in different zones relative to
#'   \eqn{\pm}threshold, or in the same non-trivial zone with a relative
#'   change beyond this value \emph{in either direction} -- \strong{and}
#'   (v0.12.0) the test for subgroup differences between the high- and
#'   low-RoB studies reaches \code{p < rob_subgroup_alpha}. Yes restricts the
#'   analysis to the low risk of bias studies; neither answer rates down. The
#'   Guide's criteria are qualitative, so these numbers are pmatools'.
#'
#'   \strong{Legacy use} (\code{rob_direction_check = TRUE}): only a
#'   bias-favouring change (per \code{small_values}) counts, on both branches,
#'   and on the dominated branch it is rule 3 of the five-rule check.
#'
#'   \strong{\eqn{TE_{low}} is always a fixed-effect estimate}
#'   (\eqn{\sum w \cdot TE / \sum w} with \eqn{w = 1/se^2}), even when the
#'   parent meta-analysis is a random-effects model. Part of any observed shift
#'   can therefore come from the estimator difference rather than from risk of
#'   bias; \code{rob_refit = TRUE} refits the model on the low-RoB subset and
#'   keeps the rated estimate on the parent model's footing.
#'   Only used when \code{rob} is a vector or column name.
#' @param rob_direction_check (v0.6) Logical, default \code{FALSE}.
#'   \code{TRUE} restores the pmatools 0.5.x direction-of-bias check: on the
#'   dominated branch the five zone rules decide the judgment (rules 1-2 do
#'   not rate down, rules 3-4 rate down one level, rule 5 — a sign flip across
#'   the null beyond the threshold — two), and on the undominated branch the
#'   same directional verdict decides the analysis set. \strong{Beyond Core
#'   GRADE} (Core GRADE Guide Appendix 11), \strong{legacy}, retained for
#'   reproducibility of 0.5.x analyses: Core GRADE Guide Fig 7-2 dropped the
#'   "check direction of bias" node that Core GRADE 4 Fig 2 had, and every
#'   judgment made with this flag says so in its notes. Defaults to
#'   \code{TRUE} instead when \code{rule_set = "core_grade_bmj_2025"} and the
#'   argument is not supplied. Requires
#'   \code{small_values}, which \code{grade_meta()} requires anyway.
#' @param rob_subgroup_alpha (v0.12.0) Significance level of the test for
#'   subgroup differences between high and low risk of bias studies. Default
#'   \code{PMA_ROB_SUBGROUP_ALPHA} (\code{0.05}), compared strictly
#'   (\code{<}). Under the default reading of Core GRADE Guide Fig 7-2 the
#'   "Are there substantial differences in estimate of effect between high
#'   and low risk of bias studies?" node answers Yes only when the estimates
#'   differ enough to matter (see \code{rob_inflation_threshold}) \emph{and}
#'   this test has \code{p < rob_subgroup_alpha}: the Guide asks for "formal
#'   tests of subgroup differences", and a shift that chance explains is no
#'   reason to discard studies. The test is the one
#'   \code{\link{plot_forest_rob}} prints ("Test for subgroup differences"):
#'   the between-subgroup Q of \pkg{meta} on the same model (random effects
#'   when the meta object is random, common effect otherwise), with an
#'   inverse-variance common-effect Q-between from the study estimates as the
#'   fallback when the refit is impossible. A test that cannot be computed
#'   keeps all studies. The level is a pmatools convention (the subgroup
#'   credibility instruments' conventional 0.05), not a Core GRADE number.
#'   Not read under \code{rob_direction_check = TRUE}, whose 0.5.x verdicts
#'   are frozen. Reported as the \code{subgroup_test} fact.
#' @param rob_dominated,rob_substantial_difference (v0.12.0) \code{NULL}
#'   (default: use the computed answer), \code{TRUE} or \code{FALSE}: the
#'   reviewer's own answer to Core GRADE Guide Fig 7-2's two decision nodes,
#'   "Is the evidence dominated by high risk of bias studies?" and "Are there
#'   substantial differences in estimate of effect between high and low risk
#'   of bias studies?". A manual answer replaces the computed one at that
#'   node and the route continues from it: \code{rob_dominated = TRUE} rates
#'   down one level on all studies (under \code{rob_direction_check = TRUE},
#'   the legacy five-rule check then decides the depth);
#'   \code{rob_dominated = FALSE} goes on to the substantial-differences
#'   node, whose answer picks the analysis set. A substantial-differences
#'   answer on a route that ends at the dominance node is reported as not
#'   applied. The \code{flow_path} fact follows the manual route, and the
#'   notes, the \code{manual_dominance} / \code{manual_substantial_difference}
#'   facts and \code{$rob_flowchart} keep the computed answer beside the
#'   reviewer's. Different from the scalar \code{rob} override, which
#'   bypasses the flowchart altogether (and cannot be combined with these).
#'   Only used when \code{rob} is a vector or column name, and not applied
#'   when no study is at high risk of bias.
#' @param rob_flowchart_rationale (v0.12.0) Free-text justification,
#'   \strong{required} (non-empty) whenever \code{rob_dominated} or
#'   \code{rob_substantial_difference} is supplied.
#' @param small_values \strong{Required} (v0.5.1, breaking). Are small outcome
#'   values desirable? \code{"desirable"} if small values are good (eg,
#'   mortality, symptom severity) or \code{"undesirable"} if small values are
#'   bad (eg, response rate, remission OR > 1). Anything else, including the
#'   \code{NULL} that used to be the default, aborts before any domain is
#'   assessed, with condition class \code{"pmatools_direction_gate"}.
#'   (Consistent with \code{netmetaviz} \code{small_values} parameter.)
#'
#'   Imprecision uses it to decide which side of the control-group risk the
#'   Optimal Information Size is powered against (Core GRADE 2's "modest
#'   relative risk reduction" is written for an undesirable event and does not
#'   generalise on its own). Risk of bias uses it only under
#'   \code{rob_direction_check = TRUE}, to decide which shift of the pooled
#'   estimate would flatter the intervention; the default (Guide Fig 7-2)
#'   reading of risk of bias has no direction.
#'
#'   \strong{There is no escape hatch}, unlike \code{require_threshold}. Rating
#'   without a MID is a legitimate methodological choice; rating without a
#'   direction is not, because every outcome has one. Up to v0.5.0 the argument
#'   was optional and both domains guessed.
#' @param indirectness Indirectness judgment. Same format as \code{rob} (scalar/vector/column).
#'   Default \code{NULL}, which is treated as \code{"not_serious"} (no
#'   downgrade). Pass \code{NULL} — rather than \code{"not_serious"} —
#'   whenever no manual judgment is intended, so that programmatic callers
#'   (\code{do.call()}, Shiny UIs) that always supply every argument are not
#'   mistaken for manual overrides of an \code{indirectness_subdomains} table.
#'   \strong{Breaking change (v0.4.0)}: a scalar value other than
#'   \code{"not_serious"} is a manual override and requires
#'   \code{indirectness_rationale}. \code{"not_serious"} (no downgrade) never requires
#'   a rationale, so default calls are unaffected.
#' @param indirectness_dominant_threshold (v0.5) Weight share at or above
#'   which per-study indirectness dominates the body of evidence. Only used
#'   when \code{indirectness} is a per-study vector or a column name (the
#'   \code{indirectness_subdomains} table keeps its worst-case fold). Studies
#'   rated \code{"very_serious"} are pooled first: if their share reaches the
#'   threshold the domain is \code{"very_serious"}; otherwise, if the combined
#'   share of \code{"serious"} and \code{"very_serious"} studies reaches it,
#'   the domain is \code{"serious"}; otherwise \code{"not_serious"}. Default
#'   \code{0.55}.
#'   \strong{The threshold has no basis in Core GRADE 5}, which operationalizes
#'   indirectness of the body of evidence only qualitatively ("all or almost
#'   all evidence comes from ..."); \code{0.55} is a pmatools convention
#'   aligned with \code{rob_dominant_threshold}, and every aggregated domain
#'   note says so. Shares come from the inverse-variance study weights; when
#'   those are unavailable the count share is used and the note says so.
#'   \strong{Behaviour change (v0.5)}: per-study vectors were previously
#'   folded worst-case, so a single indirect study out of many rated the whole
#'   body of evidence down.
#' @param indirectness_rationale Free-text justification, required whenever
#'   \code{indirectness} is supplied as a scalar GRADE level other than
#'   \code{"not_serious"}. See \code{rob_rationale} for how it is recorded.
#'   Default \code{NULL}.
#' @param indirectness_subdomains (v0.5) Optional per-PICO subdomain judgment
#'   table, answered on the living Core GRADE Guide's Fig 8-2 decision
#'   algorithm (chapter 8; see \code{\link{grade_flowcharts}}).
#'   \strong{Attribution}: asking the indirectness question per PICO element
#'   is Core GRADE 5's, and the questions and answers encoded below are Fig
#'   8-2's. The table itself, the worst-case fold across rows (Fig 8-2 draws
#'   four parallel branches and does not say how they combine) and the legacy
#'   scale are \strong{pmatools conventions}. Core GRADE 5 Table 2 also grades
#'   how likely each element is to warrant rating down (Population = "Low
#'   likelihood", Intervention = "Intermediate", Comparison = "Substantial",
#'   Outcome = "High likelihood"); the symmetric fold does not reproduce that
#'   gradient.
#'   A data.frame / tibble (or an equivalent list) with:
#'   \describe{
#'     \item{subdomain}{Required. Subdomain label. \code{"Population"},
#'       \code{"Intervention"}, \code{"Comparison"} (or \code{"Comparator"})
#'       and \code{"Outcome"} name the Fig 8-2 branches (case-insensitive).
#'       Any order, subset, or extra label is accepted; an extra label takes
#'       the Population / Intervention / Comparison codes and is not drawn on
#'       the figure. Duplicate labels abort.}
#'     \item{target}{Optional. The target question for that subdomain (display
#'       only).}
#'     \item{evidence}{Optional. The evidence found (display only).}
#'     \item{rationale}{Optional on every row, \strong{required} on a row
#'       answered \code{"surrogate_very_close"} (v0.9.0): the reviewer's
#'       written reason for the answer. Blank or whitespace-only counts as
#'       missing. When given it is quoted in the domain notes after the row's
#'       route and shown in \code{\link{indirectness_table}}.}
#'     \item{judgment}{Required. One code per row encodes the whole Fig 8-2
#'       route. Population / Intervention / Comparison (and any other
#'       non-outcome label): \code{"no_difference"} (no differences versus the
#'       target; \code{"not_serious"}), \code{"similar"} (differences, but the
#'       biological or social factors are sufficiently similar;
#'       \code{"not_serious"}), \code{"dissimilar"} (\code{"serious"}),
#'       \code{"very_dissimilar"} (\code{"very_serious"}). Outcome:
#'       \code{"similar_definition"} (not a surrogate; definition and time
#'       frames similar; \code{"not_serious"}), \code{"different_definition"}
#'       (not a surrogate; they differ; \code{"serious"}),
#'       \code{"surrogate_very_close"} (\code{"not_serious"}; requires a
#'       \code{rationale}, or the call aborts - a \strong{pmatools
#'       convention} stricter than Fig 8-2, because Core GRADE gives no
#'       worked example of a "very close" surrogate, only the figure's
#'       footnote that some surrogates always represent a patient-important
#'       outcome),
#'       \code{"surrogate_close"} (\code{"serious"}),
#'       \code{"surrogate_far"} (\code{"very_serious"}). An Outcome code on
#'       another row, or a Population / Intervention / Comparison code on the
#'       Outcome row, aborts. Case and separator variants
#'       (\code{"Very dissimilar"}, \code{"surrogate-far"}) are accepted.
#'       \strong{Legacy scale}: pmatools' pre-Fig-8-2 answers to "Is the
#'       evidence sufficiently direct?" - \code{"yes"}, \code{"probably_yes"}
#'       (both \code{"not_serious"}), \code{"probably_no"}
#'       (\code{"serious"}) and \code{"no"} (\code{"very_serious"}) - are
#'       still accepted on any row with unchanged levels. On the Population /
#'       Intervention / Comparison rows they are drawn on the Fig 8-2 routes
#'       no difference / similar / dissimilar / very dissimilar; on the
#'       Outcome row they determine no route, and the notes say so.}
#'   }
#'   The domain judgment defaults to the worst case across subdomains, and the
#'   union of the rows' routes is recorded as the \code{flow_path} fact (see
#'   \code{\link{domain_facts}}). Supplying \code{indirectness} as a
#'   non-\code{NULL} scalar alongside overrides that default and then requires
#'   \code{indirectness_rationale} (a restatement of the default value needs
#'   none); leave \code{indirectness} at its \code{NULL} default to accept the
#'   worst case. Cannot be combined with per-study vector or column-name
#'   \code{indirectness} input. The normalised table is returned as
#'   \code{indirectness_subdomains} on the result object and rendered by
#'   \code{\link{indirectness_table}}. Default \code{NULL}.
#' @param inconsistency Overall inconsistency scalar judgment: a GRADE level
#'   (see the \strong{Domain judgment levels} section).
#'   If provided, flowchart parameters are ignored.
#'   \strong{Breaking change (v0.4.0)}: this scalar override requires
#'   \code{inconsistency_rationale}. The manual flowchart inputs
#'   (\code{inconsistency_ci_diff} etc.) do not.
#' @param inconsistency_rationale Free-text justification, required whenever
#'   \code{inconsistency} is supplied (manual override of the flowchart /
#'   automated assessment). See \code{rob_rationale} for how it is recorded.
#'   Default \code{NULL}.
#' @param inconsistency_ci_diff \code{"yes"} / \code{"no"}: Are there important
#'   differences in point estimates AND limited CI overlap? (BMJ Core GRADE 3 Fig 2
#'   Step 1). Required for flowchart; if NULL, falls back to I^2-based assessment.
#' @param inconsistency_threshold_side Required when \code{inconsistency_ci_diff = "yes"}.
#'   \code{"majority_one_side"} or \code{"opposite_sides"}: are most estimates on one
#'   side of the clinical threshold, or spread across both sides?
#' @param inconsistency_subgroup_explained Required when
#'   \code{inconsistency_threshold_side = "opposite_sides"}.
#'   \code{"yes"} / \code{"no"}: is the inconsistency explained by a credible
#'   subgroup?
#'
#'   Since 0.5.1 this argument is also read on the \emph{automated} path, on
#'   its own: when \code{inconsistency_ci_diff} is \code{NULL} and the
#'   automated zone tally lands on opposite sides of the threshold,
#'   \code{"yes"} rates the domain \code{"not_serious"} (present the subgroups
#'   separately) and \code{"no"} keeps \code{"very_serious"}. Leaving it
#'   unanswered also keeps \code{"serious"}, which is the conservative
#'   default. Before 0.5.1 the automated note advised supplying it while the
#'   automated path ignored it.
#'
#'   \strong{How to decide.} pmatools cannot assess credibility; Core GRADE 3
#'   points at a formal instrument and three key criteria. Verbatim (Core
#'   GRADE 3 summary points): "Key criteria for determining the credibility of
#'   a subgroup analysis include the P value associated with a test of
#'   interaction, consistency with a priori hypotheses that include direction
#'   of effect, and whether the subgroup effect is based on within study
#'   comparisons". The instrument is ICEMAN
#'   (\url{https://www.iceman.help}; Schandelmaier S, Briel M, Varadhan R,
#'   et al. CMAJ 2020;192:E901-6. doi:10.1503/cmaj.200077).
#'
#'   \strong{This implementation is more permissive than Core GRADE 3.}
#'   Passing \code{"yes"} lets the pooled estimate through without rating down.
#'   Core GRADE 3 instead says (verbatim) that "a conclusion of moderate or
#'   high credibility warrants the creation of separate PICO questions for each
#'   subgroup, separate presentation of results for each subgroup, separate
#'   ratings of certainty considering all five domains of rating down, and
#'   separate conclusions in keeping with each estimate of effect". So
#'   \code{"yes"} should be reserved for credibility that is at least moderate,
#'   and the faithful next step is to split the analysis and rate each subgroup
#'   separately (see \code{\link{grade_meta_multi}}), not to keep reporting the
#'   pooled estimate.
#' @param threshold_type (v0.5) Which threshold the certainty rating is
#'   anchored to (Core GRADE 2 Fig 2, step 1). One of:
#'   \itemize{
#'     \item \code{"mid"} (default): "Are you interested in whether there is
#'       an important effect or not?" — requires a minimal important
#'       difference (\code{threshold}).
#'     \item \code{"null"}: "Are you interested in whether there is a true
#'       underlying effect, benefit or harm?" — the null is the threshold and
#'       a MID is optional.
#'   }
#'   With \code{threshold_type = "mid"} and no \code{threshold}, the call
#'   aborts unless \code{require_threshold = FALSE}.
#'
#'   \strong{Guideline use forces \code{"mid"}.} Core GRADE 7, verbatim: "To
#'   inform recommendations, that threshold must be the MID (the smallest
#'   difference in effect that patients would consider important) rather than
#'   the null. Thus, decisions on the MID must precede certainty ratings in the
#'   evidence synthesis." A rating produced with \code{threshold_type = "null"}
#'   is therefore not a suitable input to a recommendation, however defensible
#'   it is as a systematic review result.
#' @param require_threshold (v0.5) Gate for the above. \code{TRUE} (default)
#'   makes a MID mandatory when \code{threshold_type = "mid"}. Set to
#'   \code{FALSE} to run without a MID (backward-compatible escape hatch); the
#'   rating target then falls back to a non-null effect and imprecision is
#'   judged against the null.
#' @param rating_target (v0.5) Target of the certainty rating (Core GRADE 2
#'   Fig 2). \code{NULL} (default) derives it automatically from the pooled
#'   point estimate:
#'   \tabular{llll}{
#'     \strong{threshold_type} \tab \strong{point estimate} \tab
#'       \strong{target} \tab \strong{imprecision threshold} \cr
#'     \code{"mid"}  \tab \eqn{|TE| >} MID    \tab
#'       \code{"important_effect"}        \tab \eqn{\pm}MID \cr
#'     \code{"mid"}  \tab \eqn{|TE| \le} MID  \tab
#'       \code{"little_to_no_difference"} \tab \eqn{\pm}MID \cr
#'     \code{"null"} \tab very near null      \tab
#'       \code{"little_to_no_difference"} \tab \eqn{\pm}MID \cr
#'     \code{"null"} \tab not near null       \tab
#'       \code{"non_null_effect"}         \tab null (0) \cr
#'   }
#'   "Very near null" is operationalized as \eqn{|TE| \le} MID; with no MID
#'   supplied, nearness cannot be judged and the target falls back to
#'   \code{"non_null_effect"} (recorded in \code{rating_target_note}).
#'   Supplying a value overrides the automatic derivation and requires
#'   \code{rating_target_rationale}.
#' @param rating_target_rationale Free-text justification, required whenever
#'   \code{rating_target} is supplied (manual override of the Core GRADE 2
#'   Fig 2 derivation). See \code{rob_rationale} for how it is recorded.
#'   Default \code{NULL}.
#' @param threshold_sides (v0.5.1) Which \strong{sides} of the chosen threshold
#'   the Imprecision test asks about. \code{threshold_type} says which
#'   threshold; this says how much of it is being tested. One of:
#'   \itemize{
#'     \item \code{"both"} (default): does the CI cross \emph{either} side of
#'       the threshold? The question an \strong{equivalence} claim asks, and
#'       the question every release up to 0.5.1 asked. A call that omits the
#'       argument is unchanged.
#'     \item \code{"worse_only"}: does the CI cross the threshold on the
#'       \strong{worse side alone}? The question a \strong{non-inferiority}
#'       claim asks. A CI running far past the \emph{better}-side threshold is
#'       not evidence against non-inferiority and no longer rates the claim
#'       down.
#'   }
#'   Which side is worse follows from \code{small_values} and from nothing
#'   else: \code{"desirable"} (a small outcome value is good) makes the worse
#'   side \eqn{+}Threshold, \code{"undesirable"} makes it \eqn{-}Threshold.
#'
#'   \strong{Only the one-level test becomes one-sided.} The two-level
#'   ("crosses both thresholds") branch keeps its two-sided \eqn{\pm}Threshold
#'   definition, deliberately. Non-inferiority is a strictly weaker claim about
#'   the same interval than equivalence, so asking it must never earn a
#'   \emph{deeper} downgrade; restating the two-level branch one-sidedly would
#'   rate a CI of \eqn{(-0.5T, +1.5T)} — a CI straddling the null with its
#'   upper limit past the margin, the commonest real non-inferiority result —
#'   two levels down where the two-sided rule rates it one. See SPEC.md
#'   §4.5.1b, which carries the full argument, and the file header of
#'   \code{R/domain_imprecision.R}.
#'
#'   \strong{A threshold is mandatory}, and there is no escape hatch: the
#'   margin \emph{is} the question, so \code{require_threshold = FALSE} has
#'   nothing to mean here. \code{"worse_only"} on a rating whose threshold is
#'   the null aborts with condition class \code{"pmatools_threshold_gate"},
#'   and the message offers \strong{no number} — a margin is a protocol design
#'   value, not a convention (\code{\link{suggest_threshold}} is unchanged and
#'   suggests nothing for one).
#' @param plain_language_frame (v0.5.1) Which family of plain-language
#'   statements the Summary of Findings sentence is drawn from.
#'   \strong{Presentation only}: nothing selected here reaches a judgment.
#'   \code{NULL} (default) keeps the Core GRADE 6 Box 1 wording chosen by
#'   \code{threshold_type}, which is what every rating before 0.5.1 used.
#'   \code{"equivalence"} and \code{"non_inferiority"} select statements keyed
#'   by where the CI sits relative to the margin (within / crosses / beyond)
#'   rather than by the direction of the effect, because both questions are
#'   about a boundary and not about a direction.
#'
#'   \strong{Neither family is GRADE wording.} Core GRADE 6 Box 1 writes only
#'   a null column and a MID column, and neither states a claim about a margin
#'   having been respected, so these sentences are \strong{pmatools
#'   conventions} built on Box 1's grammar and on nothing else of Box 1's. Do
#'   not cite them as GRADE wording. SPEC.md §5.5c lists all eighteen
#'   verbatim.
#'
#'   \code{"equivalence"} is never inferred from the other arguments:
#'   \code{threshold_type = "mid"} with a pinned
#'   \code{rating_target = "little_to_no_difference"} is a legitimate
#'   pre-existing override, and reading it as an equivalence question would
#'   change the wording of ratings already made. \code{"non_inferiority"} is
#'   the one fallback, taken when \code{threshold_sides = "worse_only"} and no
#'   family was named, because those two travel together by construction.
#' @param threshold (v0.2) Numeric clinical decision Threshold (a minimally
#'   important effect). This is a cross-cutting parameter shared by the three
#'   Threshold-aware domains — it is not a Risk-of-Bias-specific setting:
#'   \itemize{
#'     \item Inconsistency: Step 2 3-zone classification of study point
#'       estimates around \eqn{\pm}Threshold.
#'     \item Imprecision: CI-vs-Threshold check (Zeng et al. BMJ 2025) and
#'       the OIS calculation when explicit OIS values are not supplied.
#'     \item Risk of bias: sensitivity comparison of the pooled estimate with
#'       vs without high-RoB studies, zone-classified around
#'       \eqn{\pm}Threshold.
#'   }
#'   The same Threshold is used across all three domains.
#' @param threshold_scale (v0.2) How to interpret \code{threshold}. One of:
#'   \itemize{
#'     \item \code{"auto"} (default): infer from \code{meta_obj$sm}
#'       (OR/RR/HR/RoM \eqn{\to} ratio scale; SMD/MD \eqn{\to} TE scale;
#'       ARD \eqn{\to} ARD scale).
#'     \item \code{"te_scale"}: \code{threshold} is already on the same
#'       scale as \code{meta_obj$TE} (log scale for ratios, raw for MD/SMD).
#'     \item \code{"ratio"}: \code{threshold} is supplied as a ratio (e.g.,
#'       \code{1.25} for a 25 percent relative effect); internally
#'       converted to \code{log(threshold)}.
#'     \item \code{"ard"}: \code{threshold} is an absolute risk difference
#'       (binary outcomes only; a proportion, e.g., \code{0.05} for 50 per
#'       1,000). When the effect measure is a ratio (OR/RR/HR; RoM
#'       approximated as RR), the ARD Threshold is converted to an
#'       equivalent ratio at the baseline risk (see
#'       \code{threshold_baseline}): RR uses
#'       \eqn{T = (p_0 + ARD) / p_0}, OR uses
#'       \eqn{T = odds(p_0 + ARD) / odds(p_0)}, and HR is approximated by
#'       the RR formula (accurate only for low event rates; interpret with
#'       care).
#'   }
#' @param threshold_baseline (v0.4) Baseline (control-arm) risk as a
#'   proportion in (0, 1) (e.g., \code{0.18} for 180 per 1,000), used to
#'   convert an absolute Threshold (\code{threshold_scale = "ard"}) to the
#'   ratio scale when the effect measure is OR/RR/HR/RoM. If \code{NULL}
#'   (default), it is inherited from \code{ois_p0} or \code{baseline_risk}
#'   when either was supplied (v0.5.1; see \strong{One control-arm risk});
#'   failing that, the pooled control event rate
#'   (\eqn{\sum event_c / \sum n_c}) of \code{meta_obj} is used, and if that is
#'   unavailable too, an informative error is raised. Ignored unless an ARD
#'   Threshold requires conversion.
#' @param imprecision Optional overall imprecision scalar judgment: a GRADE
#'   level (see the \strong{Domain judgment levels} section). If provided, the
#'   automated imprecision assessment (CI-vs-null/Threshold and OIS checks)
#'   is bypassed entirely and \code{imprecision_rationale} is required.
#'   Default \code{NULL} (automated assessment).
#' @param imprecision_rationale Free-text justification, required whenever
#'   \code{imprecision} is supplied (manual override of the automated
#'   assessment). See \code{rob_rationale} for how it is recorded.
#'   Default \code{NULL}.
#' @param outcome_name Optional label for the outcome (used in SoF table).
#' @param outcome_type \code{"relative"} (RR/OR/HR/IRR, null = 1) or
#'   \code{"absolute"} (MD/SMD/RoM/RD). Selects the optimal-information-size
#'   formula. Default \code{NULL}: read off the effect measure of
#'   \code{meta_obj}. A value that contradicts the effect measure is replaced
#'   with a warning.
#' @param ois_events For binary outcomes: target number of events for the
#'   Optimal Information Size (OIS). Takes precedence over auto-calculated OIS.
#' @param ois_n For continuous outcomes: target total sample size for OIS.
#'   Takes precedence over auto-calculated OIS.
#' @param ois_alpha Type I error rate for OIS calculation (default 0.05, two-sided).
#' @param ois_beta Type II error rate for OIS calculation (default 0.20, ie 80 percent power).
#' @param ois_p0 For binary outcomes: baseline (control) event rate for OIS
#'   calculation. Used with \code{ois_p1} to auto-compute target events. If
#'   \code{NULL} (default), it is inherited from \code{threshold_baseline} or
#'   \code{baseline_risk} when either was supplied (v0.5.1; see \strong{One
#'   control-arm risk}), and otherwise falls back to the pooled control event
#'   rate of the analysis being rated.
#' @param ois_p1 For binary outcomes: experimental arm event rate for OIS
#'   calculation. When supplied it takes precedence over \code{ois_rrr}.
#' @param ois_rrr (v0.5) For binary outcomes: the "modest relative risk
#'   reduction" the OIS is powered to detect, used to derive \code{ois_p1}
#'   from \code{ois_p0} as \eqn{p_1 = p_0 (1 \mp ois\_rrr)}. Default \code{0.20}.
#'   \strong{Which sign} depends on \code{small_values} and on the pooled
#'   effect (v0.5.1): the paper writes "reduction" because its worked example
#'   has an undesirable event, but when \code{small_values = "undesirable"} the
#'   events themselves are the desirable outcome and the intervention raises
#'   them, so the alternative rate is \eqn{p_0 (1 + ois\_rrr)}.
#'   Core GRADE 2 specifies exactly this input for binary outcomes: "For binary
#'   outcomes, these involve specifying the acceptable error rates: alpha
#'   (typically 0.05) and beta (typically 0.20), the control group event rate
#'   (chosen from the context), and a modest relative risk reduction, typically
#'   20 percent or 25 percent." Pass \code{0.25} for the other value the paper
#'   names. Ignored when \code{ois_p1}, \code{ois_events} or \code{ois_n} is
#'   supplied, and ignored for continuous outcomes, where the same paragraph
#'   directs users to the MID instead (\code{ois_delta}).
#'   \strong{Behaviour change (v0.5)}: \code{ois_p1} was previously derived
#'   from the MID for binary outcomes too.
#'
#'   \code{ois_rrr = "threshold"} (v0.11.0) powers the OIS against the
#'   imprecision threshold instead of a fixed RRR, in the same benefit
#'   direction: an ARD threshold gives \eqn{p_1 = p_0 \pm ARD}; a ratio
#'   threshold \eqn{T} gives \eqn{p_1 = p_0 T^{\pm 1}} for RR-type measures and
#'   \eqn{odds(p_1) = odds(p_0) T^{\pm 1}} for an OR fit. It needs a threshold
#'   (aborts otherwise) and aborts when \eqn{p_1} falls outside (0, 1). An
#'   explicit \code{ois_p1} still wins, and the notes say where \eqn{p_1} came
#'   from. Core GRADE 2's own default input remains the modest RRR.
#' @param ois_delta For continuous outcomes: minimally important difference for OIS
#'   calculation. Used with \code{ois_sd}.
#' @param ois_sd For continuous outcomes: pooled SD for OIS calculation. When
#'   left \code{NULL} it is derived from the contributing studies with
#'   \code{\link{compute_pooled_sd}()} (v0.5.1); before that the continuous OIS
#'   was simply unavailable unless the caller supplied one, and Fig 4's
#'   large-effect path fell through to "do not rate down" without saying why.
#'   The domain notes state when the value was derived rather than supplied.
#' @param baseline_risk Baseline (control-arm) event rate used for computing
#'   absolute risk differences (ARD per 1,000) in the SoF table. Accepts:
#'   \itemize{
#'     \item A numeric scalar in \code{[0, 1]}: used directly.
#'     \item \code{"simple"}: pooled control-arm proportion
#'       (\eqn{\sum events_c / \sum n_c}).
#'     \item \code{"metaprop"}: GLMM-pooled proportion via
#'       \code{meta::metaprop()} (logit back-transform); falls back to simple
#'       if convergence fails.
#'     \item \code{NULL} (default): inherits \code{threshold_baseline} or
#'       \code{ois_p0} when either was supplied (v0.5.1; see \strong{One
#'       control-arm risk}), otherwise auto-computes via \code{"simple"} for
#'       binary outcomes.
#'   }
#'   Only meaningful for binary outcomes with a relative effect measure
#'   (RR, OR, HR, IRR). Set to \code{NULL} explicitly to suppress ARD display.
#'
#' @param pubias_important_effect (v0.6) \code{NULL} (default), \code{"yes"}
#'   or \code{"no"}: the answer to the first node of Core GRADE Guide Fig 9-1,
#'   "Did the studies show an important effect?". \code{NULL} derives it: yes
#'   when the pooled point estimate lies beyond the rating-target threshold
#'   (\eqn{\pm}MID, or the null for a non-null-effect target), measured from
#'   the null on either side. With a null threshold any non-null estimate
#'   answers yes, so the node then effectively always answers yes; an
#'   unavailable estimate is assumed yes (conservative). No means do not rate
#'   down, and the remaining publication-bias nodes are not evaluated. A
#'   manual \code{"no"} overrides the derivation and requires
#'   \code{pubias_rationale}; a manual \code{"yes"} does not.
#' @param pubias_small_industry \code{"yes"} / \code{"no"}: Are most or all of
#'   the studies small and industry sponsored? (Core GRADE Guide Fig 9-1,
#'   second node; formerly Core GRADE 4 Fig 5 Q1). Default \code{NULL}
#'   (treated as \code{"no"}).
#' @param pubias_funnel_asymmetry \code{"yes"} / \code{"no"}: Does visual
#'   inspection of the funnel plot demonstrate substantial asymmetry, and/or
#'   is the asymmetry statistically significant? Only used when k
#'   \eqn{\geq} 10. If \code{NULL} (default), Egger's test is run
#'   automatically (p < 0.05, a pmatools convention).
#'   \strong{Breaking change (v0.4.0)}: supplying this argument replaces the
#'   automated Egger's test with a manual visual judgment and therefore
#'   requires \code{pubias_rationale}.
#' @param pubias_rationale Free-text justification, required whenever
#'   \code{pubias_funnel_asymmetry} is supplied (manual override of the
#'   automated Egger's test) or \code{pubias_important_effect = "no"} (manual
#'   override of the important-effect derivation). The informational inputs
#'   \code{pubias_small_industry}, \code{pubias_unpublished} and
#'   \code{pubias_registry_complete} do not require a rationale. See
#'   \code{rob_rationale} for how it is recorded. Default \code{NULL}.
#' @param pubias_unpublished \code{"yes"} / \code{"no"}: Did the review team
#'   discover and document unpublished studies of sufficient size to
#'   appreciably influence effect estimates (eg, in a trial registry or FDA
#'   records)? Only used when k < 10.
#'   If \code{NULL} (default), assumed \code{"no"} with a warning.
#' @param rare_flow Logical. \code{TRUE} when the estimate comes from the
#'   rare-event workflow (\code{\link{rare_event_diagnostics}}'s
#'   \code{rare_flow}). It changes three computations and no decision rule: the
#'   optimal information size switches to an event basis, the Inconsistency
#'   I-squared surrogate is withdrawn as not assessable, and the
#'   publication-bias flowchart takes its \code{k < 10} branch at any \code{k}
#'   because Egger's test loses validity on sparse binary data. No domain
#'   rates down because of it.
#' @param rare_one_arm_total_zero Logical. \code{TRUE} when one arm has no
#'   events at all across every study (\code{rare_event_diagnostics()}'s
#'   \code{one_arm_total_zero}). Imprecision is then reported as not
#'   assessable: there is no finite effect and no interval to compare with the
#'   threshold. No downgrade follows from it.
#' @param rare_method Method id of the \code{\link{run_rare_ma}} primary that
#'   produced the estimate (e.g. \code{"BB_CR"}). Recorded on the returned
#'   object as \code{$rare} so the exported record names the method; it is read
#'   by nothing that rates anything.
#' @param pubias_registry_complete \code{"yes"} / \code{"no"}: Top-level structural
#'   rule-out for fields where pre-registration is universal and all registered
#'   trials can be accounted for. \code{"yes"} short-circuits the publication
#'   bias domain to "no" regardless of Egger's test or k. Default \code{NULL}.
#' @param rule_set (v0.8) Which set of rules rates the evidence.
#'   \code{"core_grade_guide"} (default) follows the Core GRADE Guide figures
#'   (Fig 7-2 for risk of bias, Fig 9-1 for publication bias) and is what every
#'   release since 0.6.0 does; passing it changes nothing.
#'   \code{"core_grade_bmj_2025"} re-runs a review rated with pmatools 0.5.x
#'   under the rules of the BMJ 2025 Core GRADE series it was rated with:
#'   \itemize{
#'     \item \code{rob_direction_check} defaults to \code{TRUE} (the 0.5.x
#'       direction-of-bias check of Core GRADE 4 Fig 2) and
#'       \code{rob_some_concerns} to \code{"high"} (the 0.5.1/0.5.2 default).
#'       Either argument passed explicitly wins over the rule set.
#'     \item Publication bias does not ask Guide Fig 9-1's first node ("Did the
#'       studies show an important effect?"), which Core GRADE 4 Fig 5 does
#'       not have: Q1-Q4 rate exactly as in 0.5.x, the domain note says Q0 was
#'       not asked, the \code{important_effect} fact records
#'       \code{"not asked"}, and the \code{flow_path} starts at Q1. Passing
#'       \code{pubias_important_effect} with this rule set aborts, because the
#'       answer would be ignored.
#'   }
#'   \itemize{
#'     \item \code{ci_ratio_shortcut} defaults to \code{"always"} and
#'       \code{ci_ratio_scale} to \code{"fitted"} (v0.11.0), the Imprecision
#'       behaviour of every release before 0.11.0 and, since 0.14.0, of the
#'       current rule set too. Either argument passed
#'       explicitly wins over the rule set.
#'   }
#'   Indirectness and Inconsistency rate identically under both sets, and so
#'   does Imprecision apart from those two defaults. The flowcharts in
#'   \code{\link{grade_flowcharts}} stay the Guide's; the legacy set lights
#'   the nodes the 0.5.x rules walked. Versions before 0.5 are not reproduced.
#' @param large_effect (v0.11.0) Who answers Core GRADE 2 Fig 4's "large
#'   effect?" node on the path where the CI does not cross the threshold.
#'   Core GRADE 2 says to \emph{consider} rating down when effects are
#'   "implausibly large (certainly relative risk reduction >40\%,
#'   possibly >30\%)" and "the sample size and number of events \ldots are
#'   limited";
#'   GRADE guidance 34 (Zeng 2022, section 4.1) applies the OIS when the
#'   effect is large enough "that the authors consider the results
#'   implausible". Both are judgments that depend on the field: the magnitude
#'   rule cannot know whether effects of that size are accepted as credible
#'   there. One of:
#'   \itemize{
#'     \item \code{"auto"} (default): the magnitude rule (RRR > 30\% for ratio
#'       measures; standardized effect \eqn{\geq} 0.8 for continuous outcomes,
#'       a pmatools convention). Unchanged from earlier releases.
#'     \item \code{"plausible"}: the reviewer judges the large effect credible,
#'       or the sample not limited. Fig 4 takes the "moderate effect" edge, the
#'       domain is not rated down, and the OIS is reported for information
#'       only. The notes quote the rationale beside what the magnitude rule
#'       would have said.
#'     \item \code{"implausible"}: enter the OIS approach even when the
#'       magnitude rule reads the effect as moderate.
#'   }
#'   Not consulted when the CI crosses the threshold (Fig 4's "Yes" branch).
#' @param large_effect_rationale Free-text justification, required (a
#'   non-empty string) whenever \code{large_effect} is not \code{"auto"}.
#'   Quoted in the Imprecision notes and in the \code{large_effect} fact.
#' @param ci_ratio_shortcut (v0.11.0) When Fig 4's binary two-level rule
#'   ("relative risk CI ratio \eqn{\geq} 3 or odds ratio CI ratio
#'   \eqn{\geq} 2.5") is consulted on the OIS path.
#'   \code{"always"} (default) consults the rule first, as the figure draws
#'   it: a ratio at or past the cut-off is rated down two levels, and the OIS
#'   is calculated only when the ratio stays below it.
#'   \code{"when_ois_unavailable"} consults it only when the OIS could not be
#'   calculated: GRADE guidance 34 (section 4.2) derives the rule as a sign
#'   that the sample is "very far from meeting the OIS", so that authors
#'   "would not need to calculate the OIS". When the OIS was calculated, its
#'   answer decides (met: do not rate down; not met: rate down one level) and
#'   the CI ratio is reported for information. That was the default from
#'   0.11.0 to 0.13.1. \strong{Behaviour change (v0.14.0)}: a large binary
#'   effect whose CI clears the threshold and whose CI ratio reaches the
#'   cut-off is now rated \code{"very_serious"} whatever its OIS.
#' @param ci_ratio_scale (v0.11.0) Which scale the binary CI ratio is read on
#'   when the fit is an odds ratio. \code{"fitted"} (default) reads it on the
#'   fitted scale with that scale's own cut-off in Fig 4: 2.5 for an odds
#'   ratio, 3 for a risk ratio. \code{"rr"} refits the same analysis as a risk
#'   ratio (\code{update()} with \code{sm = "RR"}, every other setting kept)
#'   when arm-level event counts are available, and compares the relative-risk
#'   CI ratio with 3; when the refit is not possible the fitted OR ratio and
#'   its cut-off of 2.5 are used and the notes say so. Other measures are
#'   unaffected. \strong{Behaviour change (v0.14.0)}: \code{"rr"} was the
#'   default from 0.11.0 to 0.13.1.
#'
#' @section One control-arm risk:
#' \code{threshold_baseline}, \code{ois_p0} and \code{baseline_risk} are three
#' names for the control-arm event rate, consumed by three different
#' calculations: converting an absolute Threshold to the analysis scale,
#' powering the Optimal Information Size, and printing the absolute-risk
#' columns of the Summary of Findings table. Since v0.5.1 you supply the number
#' \strong{once}, to whichever of the three you think of first, and the other
#' two inherit it:
#'
#' \enumerate{
#'   \item An argument you supplied keeps its own value. Always. The three can
#'     legitimately differ -- a Summary of Findings table may be drawn against
#'     a named risk group while the OIS is powered from the trials' own control
#'     arms -- and an explicit value is never displaced by an inherited one.
#'   \item An argument left \code{NULL} takes the first value supplied to any
#'     of the others, in the order \code{threshold_baseline}, \code{ois_p0},
#'     \code{baseline_risk}.
#'   \item An argument still \code{NULL} after that falls back to the pooled
#'     control event rate of the analysis being rated, exactly as before.
#' }
#'
#' Only a number in (0, 1) is inherited. A character \code{baseline_risk}
#' (\code{"simple"} / \code{"metaprop"}) names a computation rather than a
#' value and does not donate; each use then computes its own pooled default.
#'
#' Which argument the value came from and which ones took it is recorded in
#' \code{$control_risk} and stated in the Imprecision domain notes, so a reader
#' of the Evidence Profile or the exported bundle can see it without reading
#' the call. Consolidating the three onto a single \code{baseline_risk} remains
#' the eventual destination; see SPEC.md section 4.5.4 for why it is not this
#' release.
#'
#' @section Domain judgment levels:
#' The vocabulary used by every domain argument and by
#' \code{$domain_assessments$judgment} is Core GRADE's own. Core GRADE 1,
#' verbatim: "We characterise limitations in each of these domains involved in
#' rating down certainty as not serious; serious; very serious; or, rarely,
#' extremely serious."
#'
#' \tabular{lll}{
#'   \strong{pmatools value} \tab \strong{Core GRADE wording} \tab \strong{levels down} \cr
#'   \code{"not_serious"}       \tab not serious       \tab  0 \cr
#'   \code{"serious"}           \tab serious           \tab -1 \cr
#'   \code{"very_serious"}      \tab very serious      \tab -2 \cr
#'   \code{"extremely_serious"} \tab extremely serious \tab -3 \cr
#' }
#'
#' \code{"extremely_serious"} is \strong{manual only}: no assessor in this
#' package produces it, because no Core GRADE flowchart describes a three-level
#' downgrade. Supply it through a scalar domain argument with the rationale
#' that argument already requires.
#'
#' \code{"no"} is a permanent alias for \code{"not_serious"}, and
#' \code{"some"} / \code{"some_concerns"} for \code{"serious"}; all three have
#' always meant what they mean now.
#'
#' \strong{\code{"serious"} on its own is refused in this release.} Up to 0.5.0
#' it was this package's internal name for the source's \emph{very serious}
#' (\eqn{-2}); from 0.5.1 it carries the source's meaning (\eqn{-1}). A script
#' passing it would keep running and report a different certainty, so pmatools
#' aborts and asks which was meant: write \code{"some_concerns"} for \eqn{-1}
#' or \code{"very_serious"} for \eqn{-2}. The refusal is temporary and will be
#' lifted once one release has passed. \code{$downgrade} always carries the
#' signed number, so read that when in doubt.
#'
#' @section Parts of Core GRADE not implemented:
#' \itemize{
#'   \item \strong{Rating up} non-randomised evidence. Core GRADE 1, verbatim:
#'     Core GRADE users "can rate up certainty in non-randomised studies (but
#'     not randomised controlled trials) for large effects and for evidence of
#'     a dose-response gradient". Certainty can only be rated down here; record
#'     an upgrade by hand with
#'     \code{evidence_profile(other_text =, other_downgrade =)}. Rating up for
#'     plausible confounding is correctly absent: Core GRADE 1 drops it
#'     explicitly, saying it "has proved too difficult to apply and too rarely
#'     applicable to be part of Core GRADE".
#'   \item \strong{Automatic "extremely serious" (\eqn{-3})}. The level exists
#'     and can be recorded by hand (see the vocabulary table above), but no
#'     assessor reaches it: Core GRADE's flowcharts describe no three-level
#'     downgrade, so the deepest any automated path goes is \eqn{-2}.
#'   \item \strong{The cross-domain gestalt step.} Core GRADE 1 asks for
#'     "stepping back and taking an overall view of the threats to certainty of
#'     evidence" after the individual domains, precisely so that several
#'     borderline domains do not add up to an unduly low rating. pmatools sums
#'     the per-domain downgrades arithmetically, so a result with two or three
#'     near-threshold domains can land lower than a Core GRADE panel would put
#'     it. Inspect \code{$domain_assessments$notes} and override the domains
#'     you judge borderline.
#' }
#'
#' @return An S3 object of class \code{pmatools} containing:
#'   \describe{
#'     \item{domain_assessments}{A tibble with one row per GRADE domain.}
#'     \item{domain_facts}{A named list of tibbles (\code{key}, \code{label},
#'       \code{value}, \code{numeric}), one per domain that recorded the
#'       numbers behind its judgment: currently \code{"Risk of bias"},
#'       \code{"Inconsistency"}, \code{"Imprecision"} and
#'       \code{"Publication bias"}, plus \code{"Indirectness"} when it was
#'       assessed from \code{indirectness_subdomains}. Each of them records a
#'       \code{flow_path} fact naming the decision nodes its judgment
#'       traversed in the corresponding figure of
#'       \code{\link{grade_flowcharts}}. A domain with nothing recorded is
#'       absent, and the list is empty when no domain recorded anything. The
#'       prose in \code{domain_assessments$notes} remains authoritative; this
#'       is its machine-readable companion. Read it with
#'       \code{\link{domain_facts}}.}
#'     \item{certainty}{Final certainty label: "High", "Moderate", "Low", or "Very Low".}
#'     \item{certainty_score}{Numeric score (1–4).}
#'     \item{starting_quality}{Starting certainty label.}
#'     \item{outcome_name}{Outcome label.}
#'     \item{threshold_type}{\code{"mid"} or \code{"null"} (Core GRADE 2 Fig 2).}
#'     \item{rating_target}{Target of the certainty rating.}
#'     \item{rating_target_note}{How the target was derived (or overridden).}
#'     \item{rating_target_auto}{\code{TRUE} when the target was derived
#'       automatically rather than supplied by the user.}
#'     \item{threshold_sides}{(v0.5.1) \code{"both"} or \code{"worse_only"} —
#'       which sides of the threshold the Imprecision test asked about.}
#'     \item{threshold_zone}{(v0.5.1) \code{"within"}, \code{"crosses"} or
#'       \code{"beyond"} — where the confidence interval sat relative to the
#'       threshold it was tested against. \strong{Lifted from the Imprecision
#'       \code{threshold_zone} fact, not recomputed}, so it describes the
#'       interval the rating was actually made on. \code{NULL} when the domain
#'       recorded no facts (the scalar \code{imprecision} override) or when no
#'       threshold zone applied; the plain-language column that reads it is
#'       then dropped rather than guessed.}
#'     \item{imprecision_settings}{(v0.11.0) A list of \code{large_effect},
#'       \code{large_effect_rationale}, \code{ci_ratio_shortcut} and
#'       \code{ci_ratio_scale} as resolved, so that
#'       \code{\link{export_bundle}} replays them.}
#'     \item{plain_language_frame}{(v0.5.1) \code{NULL},
#'       \code{"equivalence"} or \code{"non_inferiority"} — which
#'       plain-language family the Summary of Findings sentence is drawn from.
#'       Presentation only.}
#'     \item{indirectness_subdomains}{The normalised Core GRADE subdomain
#'       tibble (\code{subdomain}, \code{target}, \code{evidence},
#'       \code{judgment}, \code{grade_level}), or \code{NULL} when none was
#'       supplied. Render it with \code{\link{indirectness_table}}.}
#'     \item{meta}{The meta object every domain was assessed on: the refitted
#'       low-RoB analysis when one was performed, otherwise the original.}
#'     \item{meta_full}{The original (all-studies) meta object.}
#'     \item{rob_analysis_set}{\code{"all"} or \code{"low_only"} — the analysis
#'       set Core GRADE Guide Fig 7-2 recommends.}
#'     \item{rob_refit}{\code{TRUE} when the low-RoB refit was actually
#'       performed.}
#'     \item{rob_sensitivity}{(v0.12.0) After a low-RoB refit, the
#'       all-studies analysis summarised as the sensitivity analysis it is:
#'       \code{label} ("Sensitivity analysis including high risk of bias
#'       studies"), \code{sm}, \code{estimate}, \code{lower}, \code{upper}
#'       (display scale), \code{k}, \code{model}, \code{effect} (the
#'       formatted Effect string) and \code{text} (the footnote sentence).
#'       \code{NULL} otherwise. The Summary of Findings tables, the report and
#'       the bundle print it as a footnote, never as the main estimate.}
#'     \item{rob_flowchart}{(v0.12.0) The two Core GRADE Guide Fig 7-2
#'       decision nodes: \code{computed_dominated},
#'       \code{computed_substantial} (\code{NA} when not reached or not
#'       assessable), \code{manual_dominated}, \code{manual_substantial}
#'       (\code{NULL} unless answered manually), \code{rationale},
#'       \code{dominated} and \code{substantial} (the answers the route
#'       used), \code{subgroup_test} (\code{computable}, \code{statistic},
#'       \code{df}, \code{pval}, \code{model}, \code{source}) and
#'       \code{subgroup_alpha}. Only \code{subgroup_alpha} is set when the
#'       flowchart was bypassed.}
#'     \item{rob_direction_check}{(v0.6) \code{TRUE} when the legacy 0.5.x
#'       direction-of-bias check decided risk of bias.}
#'     \item{rob_some_concerns}{(v0.6) \code{"low"} or \code{"high"}: the
#'       side "some concerns" studies were folded into.}
#'     \item{rule_set}{(v0.8) \code{"core_grade_guide"} or
#'       \code{"core_grade_bmj_2025"}: the rule set the rating was made under.}
#'     \item{control_risk}{How the one control-arm risk was shared across
#'       \code{threshold_baseline}, \code{ois_p0} and \code{baseline_risk}
#'       (see \strong{One control-arm risk}): \code{value} and \code{donor}
#'       name the number and the argument it came from, \code{inherited} the
#'       arguments that took it, \code{note} the sentence appended to the
#'       Imprecision domain notes, and \code{used} the number each of the
#'       three uses ended up with once its own pooled default had run
#'       (\code{NULL} for a use that did not need one -- a threshold that was
#'       never on the absolute scale, or a continuous outcome).}
#'   }
#'
#' @examples
#' \dontrun{
#' library(meta)
#' m <- metabin(Ee, Ne, Ec, Nc, studlab = study, data = Olkin1995, sm = "RR")
#' # threshold_type defaults to "mid", which requires a threshold (MID).
#' g <- grade_meta(m, study_design = "RCT", rob = "some",
#'                 rob_rationale = "RoB2 consensus: some concerns from missing outcome data",
#'                 threshold = 1.2, threshold_scale = "ratio",
#'                 outcome_name = "Mortality")
#' print(g)
#' print(g$rating_target)
#' sof_table(g)
#'
#' # Rating certainty in a true underlying effect instead (null threshold).
#' g_null <- grade_meta(m, threshold_type = "null", outcome_name = "Mortality")
#' }
#'
#' @seealso \code{\link{domain_facts}} for the structured numbers behind each
#'   domain judgment, and \code{\link{grade_flowcharts}} for the decision
#'   flowcharts those judgments follow, each naming the function that
#'   implements it.
#'
#' @export
grade_meta <- function(meta_obj,
                       study_design                     = c("RCT", "obs"),
                       rob                              = NULL,
                       rob_rationale                    = NULL,
                       rob_some_concerns                = c("low", "high"),
                       rob_overrides                    = NULL,
                       rob_override_rationale           = NULL,
                       rob_dominant_threshold           = 0.55,
                       rob_refit                        = TRUE,
                       rob_inflation_threshold          =
                         PMA_ROB_INFLATION_THRESHOLD,
                       # Legacy 0.5.x direction-of-bias check; Beyond Core
                       # GRADE. Off by default (Guide Fig 7-2).
                       rob_direction_check              = FALSE,
                       # Required. The NULL default is kept only so that the
                       # omission is answered by .check_small_values()'s message
                       # rather than by R's "argument is missing" -- the same
                       # shape as `threshold`, whose gate works this way too.
                       small_values                     = NULL,
                       indirectness                     = NULL,
                       indirectness_dominant_threshold  = 0.55,
                       indirectness_rationale           = NULL,
                       indirectness_subdomains          = NULL,
                       inconsistency                    = NULL,
                       inconsistency_rationale          = NULL,
                       inconsistency_ci_diff            = NULL,
                       inconsistency_threshold_side     = NULL,
                       inconsistency_subgroup_explained = NULL,
                       imprecision                      = NULL,
                       imprecision_rationale            = NULL,
                       threshold_type                   = c("mid", "null"),
                       threshold                        = NULL,
                       threshold_scale                  = "auto",
                       threshold_baseline               = NULL,
                       rating_target                    = NULL,
                       rating_target_rationale          = NULL,
                       require_threshold                = TRUE,
                       # Which sides of the chosen threshold the Imprecision
                       # test asks about, and which wording the Summary of
                       # Findings sentence is drawn from. Both optional with a
                       # behaviour-preserving default; see SPEC.md 4.5.1b and
                       # 5.5c. `plain_language_frame` is PRESENTATION ONLY --
                       # nothing it selects reaches a judgment.
                       threshold_sides                  = c("both",
                                                            "worse_only"),
                       plain_language_frame             = NULL,
                       outcome_name                     = NULL,
                       outcome_type                     = NULL,
                       ois_events                       = NULL,
                       ois_n                            = NULL,
                       ois_alpha                        = 0.05,
                       ois_beta                         = 0.20,
                       ois_p0                           = NULL,
                       ois_p1                           = NULL,
                       ois_rrr                          = 0.20,
                       ois_delta                        = NULL,
                       ois_sd                           = NULL,
                       baseline_risk                    = NULL,
                       pubias_important_effect          = NULL,
                       pubias_small_industry            = NULL,
                       pubias_funnel_asymmetry          = NULL,
                       pubias_unpublished               = NULL,
                       pubias_registry_complete         = NULL,
                       pubias_rationale                 = NULL,
                       # ----- Rare events (shiny/SPEC.md 3.4.14) -------------
                       # Three facts about the analysis being rated, not three
                       # new rules. `rare_flow` and `rare_one_arm_total_zero`
                       # are rare_event_diagnostics() fields; `rare_method` is
                       # the run_rare_ma() primary the estimate came from, kept
                       # so the rated object says which method produced it.
                       #
                       # Explicit rather than derived from meta_obj, for the
                       # reason every other Core GRADE input here is explicit:
                       # a rating must not change because a detector's default
                       # threshold moved. They default off, so an analysis that
                       # never met the rare-event workflow is unaffected.
                       rare_flow                        = FALSE,
                       rare_one_arm_total_zero          = FALSE,
                       rare_method                      = NULL,
                       # Which set of rules rates the evidence (v0.8). Last in
                       # the signature so no positional call shifts. See
                       # .check_rule_set() and the roxygen for what the
                       # legacy set changes.
                       rule_set                         = c("core_grade_guide",
                                                            "core_grade_bmj_2025"),
                       # Imprecision, Core GRADE 2 Fig 4's large-effect path
                       # (v0.11.0). After rule_set, so no positional call
                       # shifts. See R/domain_imprecision.R.
                       large_effect                     = c("auto",
                                                            "plausible",
                                                            "implausible"),
                       large_effect_rationale           = NULL,
                       ci_ratio_shortcut                = c("always",
                                                            "when_ois_unavailable"),
                       ci_ratio_scale                   = c("fitted", "rr"),
                       # Risk of bias, Guide Fig 7-2 (v0.12.0): the subgroup
                       # test's significance level and the reviewer's own
                       # answers to the two decision nodes. Last, so no
                       # positional call shifts. See R/domain_rob.R.
                       rob_subgroup_alpha               =
                         PMA_ROB_SUBGROUP_ALPHA,
                       rob_dominated                    = NULL,
                       rob_substantial_difference       = NULL,
                       rob_flowchart_rationale          = NULL) {

  # --- input check ---
  if (!inherits(meta_obj, "meta")) {
    rlang::abort("meta_obj must be an object of class 'meta' (from the {meta} package).")
  }
  # The rule set changes the DEFAULTS of two risk-of-bias arguments, so it is
  # resolved before they are validated -- and missing() is read before either
  # argument is touched, which is the only point at which it is reliable.
  rule_set <- .check_rule_set(rule_set)
  is_legacy_rules <- identical(rule_set, PMA_RULE_SET_LEGACY)
  if (is_legacy_rules) {
    if (missing(rob_direction_check)) rob_direction_check <- TRUE
    if (missing(rob_some_concerns))   rob_some_concerns   <- "high"
    # 0.5.x consulted the CI-ratio rule first and read it on the fitted
    # scale. The current defaults agree (v0.14.0); pinned here so that a later
    # change of default cannot move a legacy rating.
    if (missing(ci_ratio_shortcut))   ci_ratio_shortcut   <- "always"
    if (missing(ci_ratio_scale))      ci_ratio_scale      <- "fitted"
    if (!is.null(pubias_important_effect)) {
      rlang::abort(paste0(
        "pubias_important_effect cannot be combined with rule_set = ",
        "'core_grade_bmj_2025': that rule set (pmatools 0.5.x, Core GRADE 4 ",
        "Fig 5) does not ask whether the studies showed an important effect. ",
        "Drop pubias_important_effect, or use rule_set = 'core_grade_guide'."
      ))
    }
  }
  # What the caller supplied, before any of it is resolved, so that
  # export_bundle() can replay the call without being handed grade_args.
  supplied_args     <- .supplied_grade_args(
    mget(setdiff(names(match.call())[-1L], "meta_obj"),
         envir = environment()), meta_obj)
  study_design      <- match.arg(study_design)
  outcome_type      <- .resolve_grade_outcome_type(outcome_type, meta_obj)
  threshold_type    <- match.arg(threshold_type)
  # Enum only here, for the same reason threshold_type is resolved here: a typo
  # must abort before any domain runs rather than on a rating. The threshold
  # REQUIREMENT for "worse_only" needs the rating target first and is checked
  # once that has resolved, below.
  threshold_sides   <- .check_threshold_sides(threshold_sides)
  # The Imprecision large-effect settings (v0.11.0), resolved here for the
  # same reason: a typo, or a reviewer judgment without its rationale, must
  # abort before any domain runs -- including on the scalar `imprecision`
  # override branch, which never calls the assessor.
  large_choice      <- .check_large_effect(large_effect, large_effect_rationale)
  large_effect      <- large_choice$value
  ci_ratio_shortcut <- .check_impre_choice(
    ci_ratio_shortcut, PMA_CI_RATIO_SHORTCUT_CHOICES, "ci_ratio_shortcut",
    "See ?grade_meta.")
  ci_ratio_scale    <- .check_impre_choice(
    ci_ratio_scale, PMA_CI_RATIO_SCALE_CHOICES, "ci_ratio_scale",
    "See ?grade_meta.")
  # Presentation only, and therefore deliberately NOT classed as a threshold
  # gate: grade_meta_multi() should demote a bad family like any other
  # per-outcome failure rather than abandon the batch over a wording choice.
  .check_plain_language_frame(plain_language_frame)
  # Validated by .check_rob_some_concerns() rather than match.arg() so that a
  # bad value gets the message explaining what the setting does.
  rob_some_concerns <- .check_rob_some_concerns(
    if (length(rob_some_concerns) > 1L) rob_some_concerns[1] else rob_some_concerns
  )
  rob_direction_check <- .check_rob_direction_check(rob_direction_check)
  # Checked here too, not only inside assess_rob(): a bad level, or a manual
  # node answer without its rationale, must abort before any gate that
  # offers the caller something else to fix first.
  rob_subgroup_alpha  <- .check_rob_subgroup_alpha(rob_subgroup_alpha)
  .check_rob_flowchart_answers(rob_dominated, rob_substantial_difference,
                               rob_flowchart_rationale)

  # --- Core GRADE 5 Indirectness subdomains (PICO) ---
  # With a subdomain table the domain judgment defaults to the worst case, and
  # `indirectness` becomes an optional manual override. "No judgment supplied"
  # is therefore encoded as NULL rather than detected with missing(): callers
  # that always pass every argument (do.call(), the Shiny UI) would otherwise
  # have their pass-through of the old "no" default read as an override.
  # assess_indirectness() maps NULL back to "no" when no subdomains are given,
  # so behaviour without a subdomain table is unchanged.
  indirectness_sub_tbl <-
    .normalize_indirectness_subdomains(indirectness_subdomains)

  # --- Core GRADE 2 Fig 2 step 1: the chosen threshold must be explicit ---
  # "mid" means importance is being judged, which is impossible without a MID.
  #
  # Guarded, since 0.5.1. This gate is the one that OFFERS A NUMBER: it embeds
  # suggest_threshold()'s actual return value so the caller can paste the
  # argument out of the message. That is right for a threshold of clinical
  # importance and wrong for a MARGIN, which is a protocol design value (see
  # PMA_NO_MARGIN_PLACEHOLDER). A pinned rating_target and
  # threshold_sides = "worse_only" are the two ways of saying "this is a
  # margin question", and both are then caught downstream by gates that offer
  # nothing: .resolve_rating_target()'s existing abort and
  # .check_threshold_sides(). rating_target.R stays untouched.
  if (is.null(rating_target) && identical(threshold_sides, "both")) {
    .check_threshold_type_gate(meta_obj, threshold_type, threshold,
                               require_threshold)
  }

  # --- the outcome direction must be explicit (v0.5.1) ---
  # Imprecision consumes it (and risk of bias under the legacy
  # rob_direction_check), and both used to guess in its absence. Checked here,
  # before any domain runs, so the call stops rather than returning a rating
  # that a guess helped produce.
  .check_small_values(small_values)

  # --- starting certainty ---
  start_score     <- if (study_design == "RCT") 4L else 2L
  starting_quality <- score_to_certainty(start_score)

  # --- one control-arm risk for the three arguments that name it ---
  # threshold_baseline, ois_p0 and baseline_risk are three names for the
  # control-arm event rate. Passing it once is enough; see
  # .resolve_control_risk() for the order and for why the three arguments still
  # exist separately.
  control_risk       <- .resolve_control_risk(threshold_baseline, ois_p0,
                                              baseline_risk)
  threshold_baseline <- control_risk$threshold_baseline
  ois_p0             <- control_risk$ois_p0
  baseline_risk      <- control_risk$baseline_risk

  # --- resolve Threshold to TE scale (used by RoB, Inconsistency, Imprecision) ---
  # `meta_full` is the all-studies analysis; `meta_obj` is rebound below to
  # the refitted low-RoB analysis when Core GRADE Guide Fig 7-2 calls for one.
  meta_full          <- meta_obj
  threshold_resolved <- threshold_to_te_scale(
    threshold, threshold_scale, .sm_of(meta_obj),
    threshold_baseline = threshold_baseline,
    meta_obj           = meta_obj
  )
  threshold_internal <- .threshold_band(threshold_resolved$threshold_internal,
                                        threshold_resolved$threshold_bounds)
  threshold_kind     <- threshold_resolved$threshold_kind
  threshold_ard      <- threshold_resolved$threshold_ard
  threshold_note     <- threshold_resolved$threshold_note
  threshold_p0       <- threshold_resolved$threshold_baseline

  # --- Risk of bias first (Core GRADE Guide Fig 7-2) ---
  # RoB is assessed on the full analysis and may hand back the recommendation
  # to restrict the evidence to low-RoB studies. Everything downstream (rating
  # target, the other domains, baseline risk, SoF) then works from the
  # restricted analysis, so RoB has to run before them.
  d_rob   <- assess_rob(rob, meta_obj,
                        rob_some_concerns       = rob_some_concerns,
                        rob_overrides           = rob_overrides,
                        rob_override_rationale  = rob_override_rationale,
                        rob_dominant_threshold  = rob_dominant_threshold,
                        rob_inflation_threshold = rob_inflation_threshold,
                        small_values            = small_values,
                        threshold_internal      = threshold_internal,
                        rationale               = rob_rationale,
                        rob_direction_check     = rob_direction_check,
                        rob_subgroup_alpha      = rob_subgroup_alpha,
                        rob_dominated           = rob_dominated,
                        rob_substantial_difference = rob_substantial_difference,
                        rob_flowchart_rationale = rob_flowchart_rationale)
  rob_analysis_set <- attr(d_rob, "analysis_set") %||% "all"
  rob_high_idx     <- attr(d_rob, "high_idx")
  rob_flowchart    <- attr(d_rob, "flowchart")
  # Read immediately, for the same reason as the two attributes above: neither
  # .append_domain_note() nor dplyr::bind_rows() promises to carry attributes
  # of the row through.
  rob_facts        <- attr(d_rob, "facts")

  # The RoB domain note is written against the full analysis, so it keeps the
  # threshold note that was resolved above even if an ARD threshold is
  # re-resolved after the refit.
  if (!is.null(threshold_note)) {
    d_rob <- .append_domain_note(d_rob, threshold_note)
  }

  # A per-study indirectness judgment names the studies of the full analysis,
  # so a refit has to drop the same studies from it.
  indirectness_full <- .indirectness_by_study(indirectness, meta_obj)

  # --- act on the "use low risk of bias studies only" leaf ---
  refit_done <- FALSE
  rob_refit_skipped <- NULL
  if (identical(rob_analysis_set, "low_only") && isTRUE(rob_refit)) {
    refit_res  <- .refit_low_rob(meta_obj, rob_high_idx)
    meta_obj   <- refit_res$meta
    refit_done <- isTRUE(refit_res$refit)
    if (!refit_done) rob_refit_skipped <- refit_res$note
    d_rob      <- .append_domain_note(d_rob, refit_res$note)
    if (refit_done && length(indirectness_full) > 1L) {
      indirectness <- .subset_study_vector(indirectness_full, meta_full,
                                           !rob_high_idx)
    }

    # An absolute (ARD) threshold is anchored to the pooled control-arm risk,
    # which the restricted analysis changes; re-resolve it so the downstream
    # domains judge against the right equivalent ratio.
    # A supplied baseline risk does not move with the refit.
    if (refit_done && identical(threshold_kind, "ard") &&
        is.null(threshold_baseline)) {
      threshold_resolved <- threshold_to_te_scale(
        threshold, threshold_scale, .sm_of(meta_obj),
        threshold_baseline = threshold_baseline,
        meta_obj           = meta_obj
      )
      threshold_internal <- .threshold_band(
        threshold_resolved$threshold_internal,
        threshold_resolved$threshold_bounds)
      threshold_kind     <- threshold_resolved$threshold_kind
      threshold_ard      <- threshold_resolved$threshold_ard
      threshold_note     <- threshold_resolved$threshold_note
      threshold_p0       <- threshold_resolved$threshold_baseline
      d_rob <- .append_domain_note(d_rob, paste0(
        "Absolute (ARD) threshold re-resolved on the restricted analysis ",
        "because the pooled baseline risk changed."
      ))
    }
  } else if (identical(rob_analysis_set, "low_only")) {
    d_rob <- .append_domain_note(d_rob, paste0(
      "rob_refit = FALSE: the recommendation to use low risk of bias studies ",
      "only is reported but not applied; the pooled estimate still includes ",
      "all studies."
    ))
  }

  # --- Core GRADE 2 Fig 2 steps 2-3: target of the certainty rating ---
  # Derived from the point estimate of the analysis actually being rated, so
  # this must sit after the refit and before the Imprecision domain (which
  # consumes target_info$threshold_for_imprecision).
  auto_target <- .derive_rating_target(
    te_point           = .pooled_te(meta_obj),
    threshold_internal = threshold_internal,
    threshold_type     = threshold_type,
    sm                 = .sm_of(meta_obj),
    threshold_kind     = threshold_kind
  )
  target_info <- .resolve_rating_target(rating_target, rating_target_rationale,
                                        auto_target, threshold_internal)

  # The other half of the threshold_sides gate, now that the threshold Fig 4
  # will be applied to is known. Called HERE and not only inside
  # assess_imprecision(), because the scalar `imprecision` override below
  # never calls the assessor at all -- and the gate would leak on exactly the
  # branch where a reviewer is least likely to notice.
  .check_threshold_sides(threshold_sides, target_info$threshold_for_imprecision)

  # --- remaining domain assessments (on the possibly refitted analysis) ---
  d_indir <- assess_indirectness(
    indirectness,
    meta_obj,
    rationale          = indirectness_rationale,
    subdomains         = indirectness_sub_tbl,
    dominant_threshold = indirectness_dominant_threshold
  )

  # Inconsistency evaluates point estimates "in relation to chosen threshold"
  # (Core GRADE 3 Fig 2), which is the same threshold the rating target
  # resolved for Imprecision -- +/-MID, or the null when the target is a
  # non-null effect. Passing the raw MID here instead (pre-v0.5) let the two
  # domains judge against different boundaries.
  d_incon <- assess_inconsistency(
    meta_obj,
    inconsistency                    = inconsistency,
    inconsistency_ci_diff            = inconsistency_ci_diff,
    inconsistency_threshold_side     = inconsistency_threshold_side,
    inconsistency_subgroup_explained = inconsistency_subgroup_explained,
    threshold_chosen                 = target_info$threshold_for_imprecision,
    rationale                        = inconsistency_rationale,
    rare_flow                        = rare_flow
  )
  incon_facts <- attr(d_incon, "facts")

  # Imprecision: scalar override bypasses the automated assessment entirely
  # (v0.4.0). Requires imprecision_rationale (Core GRADE transparency).
  d_impre <- if (!is.null(imprecision)) {
    if (!is.character(imprecision) || length(imprecision) != 1L) {
      rlang::abort(paste0(
        "imprecision must be a single GRADE level (",
        paste0("'", GRADE_LEVELS, "'", collapse = ", "), ") or NULL."
      ))
    }
    validate_grade_level(imprecision, "imprecision")
    .check_override_rationale(imprecision_rationale, "imprecision_rationale",
                              "Imprecision")
    make_domain_row(
      domain    = "Imprecision",
      judgment  = imprecision,
      auto      = FALSE,
      notes     = paste0("Overall judgment provided by user (scalar; ",
                         "automated assessment not applied)."),
      rationale = imprecision_rationale
    )
  } else {
    assess_imprecision(
      meta_obj,
      outcome_type       = outcome_type,
      ois_events         = ois_events,
      ois_n              = ois_n,
      ois_alpha          = ois_alpha,
      ois_beta           = ois_beta,
      ois_p0             = ois_p0,
      ois_p1             = ois_p1,
      ois_rrr            = ois_rrr,
      ois_delta          = ois_delta,
      ois_sd             = ois_sd,
      # Same outcome direction assess_rob() receives above. Imprecision needs
      # it because Core GRADE 2's "modest relative risk REDUCTION" assumes an
      # undesirable event; when the events are the desirable thing the OIS has
      # to be powered against p0 * (1 + rrr) instead.
      small_values       = small_values,
      threshold_internal = threshold_internal,
      threshold_kind     = threshold_kind,
      threshold_ard      = threshold_ard,
      threshold_p0       = threshold_p0,
      rating_target      = target_info$target,
      threshold_type     = threshold_type,
      threshold_for_imprecision = target_info$threshold_for_imprecision,
      threshold_sides    = threshold_sides,
      rare_flow          = rare_flow,
      rare_one_arm_total_zero = rare_one_arm_total_zero,
      large_effect       = large_effect,
      large_effect_rationale = large_effect_rationale,
      ci_ratio_shortcut  = ci_ratio_shortcut,
      ci_ratio_scale     = ci_ratio_scale
    )
  }
  # The scalar-override branch above records no facts; the domain is then
  # simply absent from `domain_facts`.
  impre_facts <- attr(d_impre, "facts")
  # The control-arm rate the OIS was actually powered from, which is only known
  # after assess_imprecision() has applied its own pooled default. Read here
  # for the same reason as the RoB attributes above -- bind_rows() drops it --
  # and recorded so export_bundle() can pin it into the bundled analysis.R.
  ois_p0_used <- attr(d_impre, "ois_p0") %||% ois_p0
  # Where the interval sat relative to the threshold, LIFTED from the facts the
  # domain recorded rather than recomputed here. A second derivation is a
  # second chance to disagree with the first, and the plain-language sentence
  # that reads this must describe the interval the rating was actually made on.
  # NULL when the scalar override branch ran (it records no facts) or when no
  # threshold zone applied; the column that reads it is then dropped.
  threshold_zone_used <- if (!is.null(impre_facts) &&
                             "threshold_zone" %in% impre_facts$key) {
    as.character(impre_facts$value[match("threshold_zone", impre_facts$key)])
  } else {
    NULL
  }

  # Record how the rating target was chosen in the Imprecision notes: the
  # target decides which threshold Fig 4 evaluates the CI against, so the two
  # must be auditable together (and the note then propagates to
  # evidence_profile / grade_report / export_bundle).
  d_impre$notes <- ifelse(is.na(d_impre$notes), target_info$note,
                          paste0(d_impre$notes, " | ", target_info$note))

  # Absolute-threshold conversion note: surface it in every Threshold-aware
  # domain so the baseline-risk assumption is auditable per domain. (Risk of
  # bias already carries the pre-refit note, appended above.)
  if (!is.null(threshold_note)) {
    d_incon <- .append_domain_note(d_incon, threshold_note)
    d_impre <- .append_domain_note(d_impre, threshold_note)
  }

  # A shared control-arm risk is only safe if the reader can see which of the
  # three arguments it came from. Imprecision carries the note because that is
  # where the number does the most work (it powers the OIS) and where the
  # neighbouring provenance already lives; from there it reaches summary(),
  # evidence_profile(), grade_report() and the bundle like any domain note.
  if (!is.null(control_risk$note)) {
    d_impre <- .append_domain_note(d_impre, control_risk$note)
  }

  d_pubias <- assess_pubias(
    meta_obj,
    pubias_small_industry    = pubias_small_industry,
    pubias_funnel_asymmetry  = pubias_funnel_asymmetry,
    pubias_unpublished       = pubias_unpublished,
    pubias_registry_complete = pubias_registry_complete,
    rationale                = pubias_rationale,
    rare_flow                = rare_flow,
    # Q0 of Guide Fig 9-1 is judged against the rating target's threshold,
    # the same one Inconsistency and Imprecision are handed.
    pubias_important_effect  = pubias_important_effect,
    threshold_chosen         = target_info$threshold_for_imprecision,
    # The 0.5.x rule set has no Q0 (Core GRADE 4 Fig 5).
    pubias_ask_q0            = !is_legacy_rules
  )
  # bind_rows() below drops attributes, so every domain's facts have to be
  # lifted off its row BEFORE the bind. Publication bias was the one assessor
  # that recorded nothing at all until v0.5.1; forgetting this line is what
  # would make it silently record nothing again.
  pubias_facts <- attr(d_pubias, "facts")
  # Only the subdomain-table shape records anything (its Fig 8-2 route); the
  # scalar, per-study and column-name shapes never walk the figure.
  indir_facts  <- attr(d_indir, "facts")

  domains <- dplyr::bind_rows(d_rob, d_indir, d_incon, d_impre, d_pubias)

  # Named by GRADE domain; a domain that recorded nothing is simply absent.
  domain_facts <- list()
  if (!is.null(rob_facts))    domain_facts[["Risk of bias"]]     <- rob_facts
  if (!is.null(indir_facts))  domain_facts[["Indirectness"]]     <- indir_facts
  if (!is.null(incon_facts))  domain_facts[["Inconsistency"]]    <- incon_facts
  if (!is.null(impre_facts))  domain_facts[["Imprecision"]]      <- impre_facts
  if (!is.null(pubias_facts)) domain_facts[["Publication bias"]] <- pubias_facts

  # --- Certainty score ---
  # The five domains' downgrades are summed and clamped at 1 ("Very low"): GRADE
  # has no rating below it, so a body of evidence with four serious concerns and
  # one with six land in the same place. The unclamped sum is deliberately not
  # kept -- see score_to_certainty() in R/grade_vocabulary.R.
  total_downgrade <- sum(domains$downgrade)
  final_score     <- max(1L, start_score + total_downgrade)
  certainty       <- score_to_certainty(final_score)

  # Resolved once: "metaprop" fits a GLMM, and the object records this number
  # in two places.
  baseline_risk_used <- .resolve_baseline_risk(baseline_risk, meta_obj, ois_p0)

  # How this estimate was produced, said once, on the object rather than in
  # five domain notes. Every consumer of the rating -- the app's Configuration
  # tab, results.txt in the bundle -- reads it from here, so a reader of the
  # Summary of Findings can tell a beta-binomial estimate from an
  # inverse-variance one. NULL when the rare-event workflow was not used, which
  # is the only signal a consumer needs to print nothing.
  rare_record <- if (isTRUE(rare_flow)) {
    list(
      flow             = TRUE,
      method           = rare_method,
      method_label     = .rare_method_label(rare_method,
                                            .sm_of(meta_obj) %||% "OR"),
      one_arm_total_zero = isTRUE(rare_one_arm_total_zero),
      method_statement = rare_method_statement(rare_method,
                                               .sm_of(meta_obj) %||% "OR"),
      # Whether zero cells were corrected, read off the method that produced
      # the estimate (R/rare_step3.R). Stated on the object because a 0.5 that
      # was never added leaves no trace anywhere else, and because the suite
      # also holds methods that do add one.
      no_cc_note       = .rare_cc_note(rare_method, .sm_of(meta_obj) %||% "OR")
    )
  } else {
    NULL
  }

  # --- output object ---
  structure(
    list(
      domain_assessments = domains,
      certainty          = certainty,
      certainty_score    = final_score,
      starting_quality   = starting_quality,
      study_design       = study_design,
      outcome_name       = if (is.null(outcome_name)) "Outcome" else outcome_name,
      outcome_type       = outcome_type,
      # The direction the rating was made under. Required since v0.5.1, so it
      # is always here -- which is what lets export_bundle() write it into the
      # bundled analysis.R by reading the object instead of falling back to a
      # NULL that reproduced a different analysis.
      small_values       = small_values,
      baseline_risk      = baseline_risk_used,
      # Provenance for the one number the three arguments share: which argument
      # supplied it, which ones inherited it, and the value each of the three
      # uses ended up with once its own pooled default had run. `used` is what
      # makes the bundled analysis.R reproduce this rating instead of
      # re-deriving a baseline of its own.
      control_risk       = list(
        value     = control_risk$value,
        donor     = control_risk$donor,
        inherited = control_risk$inherited,
        note      = control_risk$note,
        used      = list(
          threshold_baseline = threshold_p0,
          ois_p0             = ois_p0_used,
          baseline_risk      = baseline_risk_used
        )
      ),
      threshold_type     = threshold_type,
      rating_target      = target_info$target,
      rating_target_note = target_info$note,
      rating_target_auto = is.null(rating_target),
      threshold          = threshold,
      threshold_scale    = threshold_scale,
      # The increase side as a plain number, and both sides, c(lower, upper).
      # They mirror each other except for an absolute (ARD) threshold.
      threshold_internal = if (!is.null(threshold_internal)) {
        as.numeric(threshold_internal)
      },
      threshold_bounds   = threshold_resolved$threshold_bounds,
      threshold_ard      = threshold_ard,
      threshold_note     = threshold_note,
      threshold_baseline = threshold_p0,
      # Which sides of the threshold Imprecision tested, where the interval
      # sat relative to it, and which wording the SoF sentence is drawn from.
      # All three additive: an object created before 0.5.1 carries none of
      # them, and every consumer treats their absence as "as before".
      threshold_sides      = threshold_sides,
      threshold_zone       = threshold_zone_used,
      plain_language_frame = plain_language_frame,
      # Kept at the top level (not as a list-column of domain_assessments,
      # which must stay one row per domain with atomic columns).
      indirectness_subdomains = indirectness_sub_tbl,
      # Same reason: the structured facts behind the Risk of bias,
      # Inconsistency and Imprecision judgments are one tibble per domain, so
      # they cannot live in a tibble that must stay one row per domain with
      # atomic columns. Read them with domain_facts().
      domain_facts            = domain_facts,
      meta               = meta_obj,
      meta_full          = meta_full,
      rob_analysis_set   = rob_analysis_set,
      rob_refit          = refit_done,
      # Why a refit that was called for did not happen; NULL when it did, or
      # when the caller declined it (rob_refit = FALSE).
      rob_refit_skipped  = rob_refit_skipped,
      # (v0.12.0) The all-studies analysis, summarised, whenever the rated
      # estimate is the low-RoB refit: every renderer shows it as a
      # labelled sensitivity analysis and never as the main estimate.
      rob_sensitivity    = if (refit_done) {
        .rob_sensitivity_record(meta_full, outcome_type)
      },
      # (v0.12.0) Both Fig 7-2 decision nodes: computed answer, the
      # reviewer's manual answer (NULL = none), the rationale and the
      # subgroup test, so the Shiny app can label its "Auto (computed: ...)"
      # choice and export_bundle() can replay the manual answers.
      rob_flowchart      = c(rob_flowchart,
                             list(subgroup_alpha = rob_subgroup_alpha)),
      # Which risk-of-bias reading produced the judgment. Kept on the object so
      # export_bundle() can replay a legacy rating as one even without
      # grade_args: the two readings rate the same data differently.
      rob_direction_check = rob_direction_check,
      # The fold the rating used, so export_bundle() replays it even when the
      # caller relied on the default (which moved in 0.5.1 and again in 0.6.0).
      rob_some_concerns   = rob_some_concerns,
      # Which rule set rated the evidence (v0.8), so export_bundle() can replay
      # a legacy rating as one: the two sets rate the same data differently.
      rule_set            = rule_set,
      # The Imprecision large-effect settings (v0.11.0), so export_bundle()
      # can replay them without grade_args. An object made before 0.11.0
      # carries none of them and was rated under "auto" / "always" /
      # "fitted"; export_bundle() falls back to exactly those.
      imprecision_settings = list(
        large_effect           = large_effect,
        large_effect_rationale = large_choice$rationale,
        ci_ratio_shortcut      = ci_ratio_shortcut,
        ci_ratio_scale         = ci_ratio_scale
      ),
      rare               = rare_record,
      supplied_args      = supplied_args
    ),
    class = "pmatools"
  )
}

# The supplied arguments in export_bundle()'s grade_args shape. A column name
# is replaced by the column's values: the bundled script rebuilds the
# meta-analysis from data_long.csv, and its $data holds no such column.
.supplied_grade_args <- function(args, meta_obj) {
  args <- Filter(Negate(is.null), args)
  for (nm in intersect(c("rob", "indirectness"), names(args))) {
    v <- args[[nm]]
    if (is.character(v) && length(v) == 1L && v %in% names(meta_obj$data)) {
      args[[nm]] <- as.character(meta_obj$data[[v]])
    }
  }
  lapply(args, function(v) {
    list(value = v, origin = if (length(v) == 1L) "scalar" else "vector")
  })
}

# `indirectness` with a column name replaced by that column's values; every
# other shape is returned as it came. assess_indirectness() resolves a column
# itself, but on the analysis it is handed, and after a refit that is no longer
# the one the column was filled in for.
.indirectness_by_study <- function(indirectness, meta_obj) {
  is_column <- is.character(indirectness) && length(indirectness) == 1L &&
    !indirectness %in% c(GRADE_LEVELS, names(GRADE_LEVEL_ALIASES)) &&
    indirectness %in% names(meta_obj$data)
  if (is_column) as.character(meta_obj$data[[indirectness]]) else indirectness
}

# One value per study, reduced to the studies a refit kept. `x` holds either
# one value per row of the analysis or one per pooled study; `keep` is per row.
# The result has one value per pooled study of the refit. A length that is
# neither is returned unchanged, for the domain's own length check to report.
.subset_study_vector <- function(x, meta_obj, keep) {
  pooled <- is.finite(meta_obj$TE) & !.excluded_studies(meta_obj)
  if (length(keep) != length(pooled)) return(x)
  if (length(x) == length(pooled)) return(x[keep & pooled])
  if (length(x) == sum(pooled))    return(x[keep[pooled]])
  x
}

# Which OIS formula and display scale the effect measure calls for. The measure
# decides: an SMD rated as "relative" asked the binary OIS for event rates the
# analysis does not have, and the large-effect path then ended in "OIS could not
# be computed". Only a measure this function does not know leaves the caller's
# value (or the historical default, "relative") in force.
.resolve_grade_outcome_type <- function(outcome_type, meta_obj) {
  choices <- c("relative", "absolute")
  # The pre-0.13 default, still passed on by callers that spell it out.
  if (identical(outcome_type, choices)) outcome_type <- NULL
  if (!is.null(outcome_type)) outcome_type <- match.arg(outcome_type, choices)

  sm <- .sm_of(meta_obj)
  implied <- if (is.null(sm)) {
    NULL
  } else if (sm %in% c("OR", "RR", "HR", "IRR")) {
    "relative"
  } else if (sm %in% c("MD", "SMD", "RoM", "RD", "ARD")) {
    "absolute"
  }
  if (is.null(implied)) return(outcome_type %||% "relative")
  if (!is.null(outcome_type) && !identical(outcome_type, implied)) {
    rlang::warn(sprintf(
      "outcome_type = '%s' does not fit effect measure %s; '%s' is used.",
      outcome_type, sm, implied),
      class = "pmatools_outcome_type_mismatch")
  }
  implied
}

# The two rule sets grade_meta() can rate under. The Guide is the default and
# the only one maintained forward; the BMJ 2025 set is pmatools 0.5.x, kept so
# a review rated with 0.5.x can be re-run under the rules it was rated with.
PMA_RULE_SETS       <- c("core_grade_guide", "core_grade_bmj_2025")
PMA_RULE_SET_LEGACY <- "core_grade_bmj_2025"
PMA_RULE_SET_LABELS <- c(
  core_grade_guide    = "Core GRADE Guide",
  core_grade_bmj_2025 = "BMJ 2025 Core GRADE series (pmatools 0.5.x)"
)

# The rule_set argument: its unsupplied c(...) default resolves to the first
# entry; anything outside the two names aborts with what each one means.
.check_rule_set <- function(rule_set) {
  if (is.null(rule_set)) return(PMA_RULE_SETS[[1]])
  if (identical(as.character(rule_set), PMA_RULE_SETS)) {
    return(PMA_RULE_SETS[[1]])
  }
  if (!is.character(rule_set) || length(rule_set) != 1L || is.na(rule_set) ||
      !rule_set %in% PMA_RULE_SETS) {
    rlang::abort(paste0(
      "rule_set must be 'core_grade_guide' (default: the Core GRADE Guide ",
      "figures) or 'core_grade_bmj_2025' (the pmatools 0.5.x rules of the BMJ ",
      "2025 Core GRADE series)."
    ))
  }
  rule_set
}

# The label every renderer prints above or beside the all-studies estimate
# after a low-RoB refit. One constant, so the SoF tables, the report, the
# bundle and the Shiny app cannot word it differently.
PMA_ROB_SENSITIVITY_LABEL <-
  "Sensitivity analysis including high risk of bias studies"

# The all-studies analysis, summarised for display after a low-RoB refit:
# pooled estimate and CI on the display scale (ratio measures
# back-transformed), k, the model, and the formatted string the SoF Effect
# column would have shown. NULL when the object has no usable estimate.
.rob_sensitivity_record <- function(meta_full, outcome_type = "relative") {
  if (is.null(meta_full)) return(NULL)
  pooled <- .pooled_estimate(meta_full)
  if (is.null(pooled$est) || length(pooled$est) != 1L ||
      !is.finite(pooled$est)) {
    return(NULL)
  }
  sm <- .sm_of(meta_full)
  is_log <- !is.null(sm) && sm %in% c("RR", "OR", "HR", "IRR", "RoM")
  disp <- function(x) {
    if (is.null(x) || length(x) != 1L) return(NA_real_)
    if (is_log) exp(x) else x
  }
  effect_text <- tryCatch(format_effect(meta_full, outcome_type),
                          error = function(e) NA_character_)
  k <- as.integer(meta_full$k %||% NA_integer_)
  list(
    label    = PMA_ROB_SENSITIVITY_LABEL,
    sm       = sm,
    estimate = disp(pooled$est),
    lower    = disp(pooled$lower),
    upper    = disp(pooled$upper),
    k        = k,
    model    = if (isTRUE(meta_full$random)) "random" else "common",
    effect   = effect_text,
    text     = sprintf("%s: %s, k = %d (all studies; not the analysis rated).",
                       PMA_ROB_SENSITIVITY_LABEL, effect_text, k)
  )
}

# Append a sentence to a domain row's notes, preserving the " | " separator
# style (and the row's attributes, which assess_rob() uses to carry the
# analysis-set recommendation).
.append_domain_note <- function(d, note) {
  if (is.null(note) || !nzchar(note)) return(d)
  d$notes <- ifelse(is.na(d$notes), note, paste0(d$notes, " | ", note))
  d
}

#' @export
print.pmatools <- function(x, ...) {
  cat("\n-- Certainty Assessment (Core GRADE series) -------------\n")
  cat(sprintf(" Outcome      : %s\n", x$outcome_name))
  cat(sprintf(" Study design : %s  (starting quality: %s)\n",
              x$study_design, x$starting_quality))
  if (!is.null(x$rating_target)) {
    target_label <- unname(RATING_TARGET_LABELS[x$rating_target])
    if (is.na(target_label)) target_label <- x$rating_target
    # The existing parenthetical is EXTENDED, never restructured: a default
    # call must print byte-identically to what it printed before 0.5.1. The
    # four-question name is deliberately absent -- the package does not know
    # which of them the caller was asking, only how it was configured.
    cat(sprintf(" Rating target: %s  (threshold: %s%s%s)\n",
                target_label,
                x$threshold_type %||% "?",
                if (isTRUE(x$rating_target_auto)) ", auto" else ", manual",
                if (identical(x$threshold_sides, "worse_only")) {
                  ", worse side only"
                } else {
                  ""
                }))
  }
  # Printed only for the legacy set, so a default call prints as it always did.
  if (identical(x$rule_set, PMA_RULE_SET_LEGACY)) {
    cat(sprintf(" Rule set     : %s\n",
                PMA_RULE_SET_LABELS[[PMA_RULE_SET_LEGACY]]))
  }
  if (isTRUE(x$rob_refit)) {
    cat(sprintf(" Analysis set : low risk of bias studies only (%d of %d studies)\n",
                x$meta$k, x$meta_full$k))
  } else if (identical(x$rob_analysis_set, "low_only")) {
    cat(paste0(" Analysis set : all studies ",
               "(Core GRADE Guide Fig 7-2 recommends low risk of bias studies only)\n"))
  }
  cat("\n Domain assessments:\n")

  domain_rows <- x$domain_assessments
  for (i in seq_len(nrow(domain_rows))) {
    row <- domain_rows[i, ]
    dg  <- if (row$downgrade < 0) sprintf(" [%d]", row$downgrade) else "    "
    cat(sprintf("  %-20s %-14s %s\n",
                row$domain, row$judgment, dg))
  }

  cat(sprintf("\n Final certainty : %s  %s\n",
              x$certainty, CERTAINTY_SYMBOLS[[x$certainty]]))
  cat("----------------------------------------------------------\n\n")
  invisible(x)
}

#' @export
summary.pmatools <- function(object, ...) {
  print(object, ...)
  cat("Domain details:\n")
  d <- object$domain_assessments
  for (i in seq_len(nrow(d))) {
    row <- d[i, ]
    if (!is.na(row$notes)) {
      cat(sprintf("  [%s] %s\n", row$domain, row$notes))
    }
  }
  invisible(object)
}
