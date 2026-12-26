# flowcharts.R - documentation-only topic for the decision flowcharts.
#
# No code lives here. The figures are in inst/figures/ (canonical, and staged
# into the Shiny bundle) with byte-identical copies in man/figures/, which is
# the only directory Rd's \figure{} macro resolves against. Both are generated
# by data-raw/build_figures.R; tests/testthat/test-flowchart-nodes.R asserts
# they match.
#
# The \if{html}{} wrapper is not decoration. The PDF manual cannot render SVG,
# and converting to PNG at build time would mean a new rendering dependency,
# which the deploy lifeline in CLAUDE.md makes expensive; the \if{latex}{}
# branch therefore points the reader at the HTML help instead.

#' Core GRADE decision flowcharts implemented by pmatools
#'
#' @name grade_flowcharts
#'
#' @description
#' All five Core GRADE domains reach their judgment by walking a decision
#' flowchart: four from the BMJ Core GRADE series, and Indirectness from the
#' living Core GRADE Guide, whose chapter 8 added a decision algorithm (Fig
#' 8-2) that the BMJ paper did not have. This topic draws each of the five and
#' names the function that implements it, so a judgment can be traced from
#' the picture to the code without reading the code first.
#'
#' These are pmatools' \emph{operationalisation} of the decision each cited
#' figure describes, not reproductions of the published artwork, and they
#' deliberately differ from the source where pmatools had to make the decision
#' executable. Every difference is stated below, and every figure's caption
#' says it is pmatools' operationalisation. Where a figure and the source
#' disagree, the source is right about GRADE and the figure is right about
#' pmatools.
#'
#' The risk-of-bias and publication-bias figures follow the living Core GRADE
#' Guide (Fig 7-2 and Fig 9-1), which revised the corresponding figures of the
#' BMJ Core GRADE 4 article (Fig 2 and Fig 5). The imprecision and
#' inconsistency figures still cite the BMJ articles, whose figures the Guide
#' left unchanged. The indirectness figure is the Guide's Fig 8-2, which has no
#' counterpart in the BMJ Core GRADE 5 article.
#'
#' Each assessment also records the route it took through its figure, as a
#' fact keyed \code{"flow_path"} in \code{\link{domain_facts}}: a
#' space-separated list of the element ids the judgment traversed. The
#' companion Shiny app reads it and highlights the path.
#'
#' @section Risk of bias - Core GRADE Guide Fig 7-2:
#' Implemented by \code{assess_rob()} in \code{R/domain_rob.R}, which delegates
#' the flowchart itself to \code{.flowchart_rob()} in the same file; the
#' substantial-differences node is answered by \code{.assess_rob_magnitude()},
#' also in \code{R/domain_rob.R}. The figure is Guide Fig 7-2 (formerly Core
#' GRADE 4 Fig 2), in its own wording and shape.
#'
#' \strong{Dominated evidence is rated down, with no further check} (since
#' 0.6.0). Core GRADE 4 Fig 2 asked users to "check direction of bias" before
#' rating down dominated evidence; the Guide removed that node and treats the
#' direction of bias as a consideration beyond Core GRADE (Guide Appendix 11).
#' pmatools follows: when the high risk of bias studies carry at least the
#' dominance threshold of the weight (55\% by default, the conservative of
#' the footnote's two candidates), the judgment is "serious", rated down one
#' level, and every study is analysed.
#'
#' Departs from the source once. The undominated branch asks "Are there
#' substantial differences in estimate of effect between high and low risk of
#' bias studies?", and the Guide's criteria are qualitative - differing
#' clinical decisions, or point estimates on different sides of and far from
#' the MID threshold, supported by formal tests of subgroup differences.
#' pmatools answers it with numbers of its own, symmetrically: yes when the
#' pooled estimate and the estimate restricted to the low risk of bias
#' studies fall in different zones relative to the chosen threshold, or in
#' the same non-trivial zone with a relative change in magnitude above
#' \code{rob_inflation_threshold} (20\%) in either direction -- and, since
#' 0.12.0, only when the test for subgroup differences between the high and
#' low risk of bias studies (the one \code{\link{plot_forest_rob}} prints) also
#' reaches \code{p < rob_subgroup_alpha} (0.05, a pmatools convention). Yes
#' restricts the analysis to the low risk of bias studies and neither answer
#' rates down. A comparison that cannot be made, or a test that cannot be
#' computed, takes the No edge, and the judgment notes say which it was. The
#' restricted estimate is a fixed-effect pool. Either decision node can be
#' answered manually (\code{rob_dominated}, \code{rob_substantial_difference},
#' with \code{rob_flowchart_rationale}); the highlighted path then follows the
#' reviewer's route. Two smaller conveniences are also pmatools': the count share used
#' when study weights are unavailable, and \code{rob_some_concerns}, which
#' folds a three-level rating into the binary one the source asks for.
#'
#' The appreciable-evidence box is a statement in the source, not a question,
#' and has one outgoing edge: not dominating leaves the low risk of bias
#' studies more than 45\% of the weight at the default gate and more than
#' 35\% at 0.65, the footnote's "corresponding thresholds". A body of evidence
#' with no high risk of bias study takes the undominated route like any other.
#'
#' \strong{The legacy direction-of-bias check is not drawn.}
#' \code{grade_meta(rob_direction_check = TRUE)} restores the pmatools 0.5.x
#' behaviour on both branches, for reproducibility of 0.5.x analyses: five
#' zone rules decide the dominated branch (rule 5, a sign flip across the null
#' beyond the threshold, rates down two levels, which no Core GRADE source
#' describes), and the same directional verdict, gated on
#' \code{small_values}, answers the undominated node. It is Beyond Core GRADE,
#' every judgment made with it says so in its \code{notes}, and its route
#' lights only the dominance node and its Yes edge; the rule number rides on
#' the \code{fig2_branch} fact. The Shiny app does not offer it.
#'
#' \if{html}{\figure{rob.svg}{options: width="100\%" alt="pmatools risk-of-bias decision flowchart after Core GRADE Guide Figure 7-2: whether evidence is dominated by high risk of bias studies, which leads to using all studies and rating down, or else whether there are substantial differences in estimate of effect between high and low risk of bias studies, which decides between using only the low risk of bias studies and using all studies, neither rating down."}}
#' \if{latex}{Figure omitted from the PDF manual (SVG); see the HTML help.}
#'
#' @section Inconsistency - Core GRADE 3 Fig 2:
#' Implemented by \code{assess_inconsistency()} in
#' \code{R/domain_inconsistency.R}; the automated route through the same three
#' steps is \code{.auto_inconsistency()} in that file.
#'
#' Departs from the source twice.
#'
#' First, the numbers on the edges are pmatools'. Core GRADE 3 words Step 1 as
#' a visual inspection of the forest plot and Step 2 as "majority on one side"
#' versus "a substantial proportion on opposite sides", quantifying neither.
#' pmatools automates them as I-squared above 30% (the only figure Core GRADE 3
#' names, and it names it grudgingly), a largest-zone share of 80%, and 20% on
#' each side (both pmatools' operationalization of the wording). Supplying the manual
#' flowchart inputs after looking at \code{\link{plot_forest}} follows the
#' source instead.
#'
#' Second, and more consequentially, the opposite-sided leaf rates down
#' \strong{two} levels. Core GRADE 3 declines to describe a two-level
#' inconsistency downgrade at all, holding that a compelling reason to rate
#' down twice for inconsistency is "sufficiently unusual that it need not
#' concern users of Core GRADE". pmatools rates down two here because the
#' branch is reached only when a substantial share of point estimates sits
#' above the chosen threshold, a substantial share sits below it, and no
#' credible subgroup explains the split: the direction of the effect is
#' unresolved, and moderate certainty would overstate the evidence. The
#' neighbouring scattered leaf, which is what ordinary disagreement between
#' studies reaches, still rates down one level. Every judgment on the
#' two-level branch carries the departure in its \code{notes}.
#'
#' \if{html}{\figure{incon.svg}{options: width="100\%" alt="pmatools inconsistency decision flowchart: three sequential steps asking about differences in point estimates and confidence-interval overlap, then the position of the estimates relative to the chosen threshold, then whether a credible subgroup explains an opposite-sided difference."}}
#' \if{latex}{Figure omitted from the PDF manual (SVG); see the HTML help.}
#'
#' @section Imprecision - Core GRADE 2 Fig 4:
#' Implemented by \code{assess_imprecision()} in
#' \code{R/domain_imprecision.R}; the branch itself is
#' \code{.classify_imprecision()} in that file, and the optimal information
#' size it consults is computed by \code{.compute_ois_pct()}.
#'
#' Follows the source most closely of the four BMJ figures. The one pmatools number on the
#' figure is the continuous definition of an implausibly large effect (a
#' standardised effect of 0.8 or more, Cohen's convention): Core GRADE 2 gives
#' a definition for binary outcomes only.
#'
#' \if{html}{\figure{impre.svg}{options: width="100\%" alt="pmatools imprecision decision flowchart: whether the pooled confidence interval crosses the chosen threshold and then the second threshold, or, when it does not, whether the effect is implausibly large and how the total sample compares with the optimal information size."}}
#' \if{latex}{Figure omitted from the PDF manual (SVG); see the HTML help.}
#'
#' @section Publication bias - Core GRADE Guide Fig 9-1:
#' Implemented by \code{assess_pubias()} in \code{R/domain_pubias.R}; the
#' first node is \code{.pubias_important_effect()}, and the two branches out of
#' the study-count node are \code{.pubias_statistical()} (k at least 10) and
#' \code{.pubias_registry()} (k below 10), all in the same file. The figure is
#' Guide Fig 9-1 (formerly Core GRADE 4 Fig 5).
#'
#' \strong{The first node is new in the Guide}: "Did the studies show an
#' important effect?" - no means do not rate down, and nothing else is asked
#' (since 0.6.0). pmatools computes the answer: yes when the pooled point
#' estimate lies beyond the threshold the rating target uses (the MID, or the
#' null for a non-null-effect target), on either side. With a null threshold
#' every non-null estimate is yes, so the node then effectively always answers
#' yes; an unavailable estimate is assumed yes. \code{pubias_important_effect}
#' overrides the derivation, and a manual "no" needs a written rationale.
#' Under \code{grade_meta(rule_set = "core_grade_bmj_2025")} (the pmatools
#' 0.5.x rules, after Core GRADE 4 Fig 5) the node is not asked and is not
#' lit: the route starts at the small-and-industry-sponsored node.
#'
#' Departs from the source by one whole node: the registry-coverage box is a
#' pmatools input and appears nowhere in Fig 9-1, whose only registry node is
#' the unpublished-studies question. The box says so on its own third line. It
#' is evaluated after the small-and-industry-sponsored node, so a body of such
#' trials still rates down even when the reviewer asserts complete coverage.
#' The p < 0.05 cut-off for Egger's test is also pmatools': the Guide asks
#' whether asymmetry is "statistically significant" and names no alpha.
#'
#' The important-effect and study-count nodes are computed rather than asked,
#' and each says so on its own last line. \code{flow_path} lights the node AND
#' the edge out of it, so a reader can see which branch was chosen.
#'
#' The chart prints no question numbers. The domain \code{notes} refer to the
#' nodes as \code{"Q0:"} to \code{"Q4:"}: Q1 to Q4 keep the numbering Core
#' GRADE 4 Fig 5 gave them, which exports from earlier releases carry, and the
#' Guide's new first node is Q0 rather than a renumbering of the other four.
#'
#' \if{html}{\figure{pubias.svg}{options: width="100\%" alt="pmatools publication-bias decision flowchart after Core GRADE Guide Figure 9-1: whether the studies showed an important effect, whether most studies are small and industry sponsored, a pmatools registry-coverage input, whether there are enough studies to examine funnel plot asymmetry, and then either funnel-plot asymmetry or documented unpublished studies."}}
#' \if{latex}{Figure omitted from the PDF manual (SVG); see the HTML help.}
#'
#' @section Indirectness - Core GRADE Guide Fig 8-2:
#' Implemented by \code{assess_indirectness()} in
#' \code{R/domain_indirectness.R}, which hands the subdomain table to
#' \code{.assess_indirectness_subdomains()} in the same file; the route each
#' answer takes is \code{.indirectness_row_route()}.
#'
#' The living Core GRADE Guide (chapter 8, online 2025-2026) gives
#' indirectness a decision algorithm, its Fig 8-2, which the BMJ Core GRADE 5
#' paper did not have. Its four branches compare the question of interest
#' with the PICO of the available studies. Population, Intervention and
#' Comparator each ask whether there are differences versus the target; "no"
#' does not rate down, and "yes" leads to one shared question - are the
#' biological or social factors sufficiently similar that one would
#' anticipate a similar impact on the target outcome? - whose answers are do
#' not rate down, rate down once (dissimilar) or rate down twice (very
#' dissimilar). Outcome asks whether the outcome is a surrogate: a surrogate
#' very close to the patient-important endpoint does not rate down, a close
#' one rates down once and a far one twice; an outcome that is not a
#' surrogate rates down once when its definition or time frame differs from
#' the target. One answer code per row of \code{indirectness_subdomains}
#' encodes the whole route (see \code{\link{grade_meta}}).
#'
#' Departs from the source three times. First, the four branches are parallel in
#' the figure, which does not say how they combine; pmatools takes the worst
#' case across them, symmetrically, which also does not reproduce the
#' gradient Core GRADE 5 Table 2 sets (Population low, Intervention
#' intermediate, Comparison substantial, Outcome high likelihood of rating
#' down). Second, answers on pmatools' pre-Fig-8-2 legacy scale are still
#' accepted with their levels unchanged: on the Population, Intervention and
#' Comparison branches they are drawn as no difference, similar, dissimilar
#' and very dissimilar, and on the Outcome branch, where the legacy scale
#' never said whether the outcome was a surrogate, they light only the
#' surrogate question and the notes say the route was not determined. Third,
#' a "very close" surrogate does not rate down only with a written
#' \code{rationale} on its row: Core GRADE gives no worked example of one,
#' only the figure's footnote, so pmatools asks for the reason. The
#' Outcome column also places the definition question below the pathway
#' leaves rather than beside them, for room. \code{\link{indirectness_table}}
#' renders the subdomain table beside the figure.
#'
#' Only the subdomain-table input walks the figure and records a
#' \code{flow_path}: the union of the routes of every row. A scalar level, a
#' per-study vector and a column name record none.
#'
#' \if{html}{\figure{indirect.svg}{options: width="100\%" alt="pmatools indirectness decision flowchart after Core GRADE Guide Fig 8-2: four branches from comparing the question of interest with the PICO of the studies; Population, Intervention and Comparator lead through a shared similarity question to do not rate down, rate down once or twice; Outcome asks whether it is a surrogate and how far it is from the patient-important endpoint, or whether its definition and time frame match the target."}}
#' \if{latex}{Figure omitted from the PDF manual (SVG); see the HTML help.}
#'
#' @references
#' Guyatt G, Brignardello-Petersen R, Hultcrantz M, et al. Core GRADE 2:
#' choosing the target of certainty rating and assessing imprecision. BMJ.
#' 2025;389:e081904. \doi{10.1136/bmj-2024-081904}
#'
#' Guyatt G, Brignardello-Petersen R, Hultcrantz M, et al. Core GRADE 3:
#' rating certainty of evidence - assessing inconsistency. BMJ.
#' 2025;389:e081905. \doi{10.1136/bmj-2024-081905}
#'
#' Guyatt G, Brignardello-Petersen R, Hultcrantz M, et al. Core GRADE 4:
#' rating certainty of evidence - risk of bias and publication bias. BMJ.
#' 2025;389:e083864. \doi{10.1136/bmj-2024-083864}
#'
#' Guyatt G, et al. Core GRADE Guide. MAGIC Evidence Ecosystem; 2025-.
#' \url{https://core-grade.gitbook.io/org}. Accessed 2026-11-02. Risk of
#' bias: Fig 7-2 and Appendix 11; publication bias: Fig 9-1.
#'
#' Guyatt G, Brignardello-Petersen R, Hultcrantz M, et al. Core GRADE 5:
#' rating certainty of evidence - indirectness. BMJ. 2025;389:e083865.
#' \doi{10.1136/bmj-2024-083865}
#'
#' Core GRADE Guide. Chapter 8: Rating certainty of evidence - indirectness
#' (Fig 8-2, decision-algorithm for assessing indirectness in core GRADE).
#' Living online guide, 2025-2026.
#' \url{https://core-grade.gitbook.io/org/08-8-rating-certainty-of-evidence-indirectness}
#'
#' @seealso \code{\link{grade_meta}}, \code{\link{domain_facts}},
#'   \code{\link{indirectness_table}}.
#'
#' @keywords internal
NULL
