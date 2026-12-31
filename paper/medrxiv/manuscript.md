---
title: "pmatools: development and verification of an open-source R package and web application that applies the Core GRADE series to pairwise meta-analysis"
author:
  - Yuki Furukawa
bibliography: [references.json, references_manual.bib]
csl: american-medical-association.csl
link-citations: false
---

# Abstract {.unnumbered}

**Background.** GRADE certainty ratings are usually made by hand, in software separate from the meta-analysis, so results are re-typed and the reasons for each judgement are recorded unevenly. The 2025 Core GRADE series restated the main GRADE judgements as flowcharts, which makes parts of the rating amenable to explicit, auditable rules.

**Methods.** I developed pmatools, an R package with a Shiny web application. It uses {meta} for estimation and adds one decision procedure per Core GRADE domain. Where a flowchart node is qualitative, pmatools proposes a labelled numerical rule that the reviewer can replace with their own answer. I checked agreement of pooled estimates with {meta} called directly and with {metafor}, reproducibility across runs, and the rating procedures in published aggregate data from 17 randomised trials of cognitive behavioural therapy for insomnia in major depression, including a sensitivity analysis over the decision threshold.

**Results.** For two binary and two continuous outcomes, estimates from the three implementations agreed to within 10^−13^, the level of floating-point rounding, once {metafor} was set to the sampling-variance formula that {meta} uses for standardised mean differences; with its default formula it differed by at most 0.002. Repeated runs were byte-identical, and 4,816 package and 3,535 application test expectations passed. Certainty was moderate for depression response and depression severity (both rated down for inconsistency) and high for insomnia remission and insomnia severity. For depression response it was high with a null threshold and low with an odds-ratio threshold of 2.0. The comparison also showed that the web application's Summary of Findings table counted participants of a trial that did not report the outcome (4,808 instead of 4,762); this has been corrected.

**Conclusions.** pmatools makes Core GRADE ratings for pairwise meta-analysis reproducible from data to Summary of Findings table and records how, and by whom, each judgement was made. Its numerical rules are operational proposals rather than Core GRADE criteria. The software is freely available at https://github.com/ykfrkw/pmatools.

**Keywords:** GRADE; certainty of evidence; meta-analysis; systematic review; R package; reproducibility; Summary of Findings

\newpage

# Introduction

Systematic reviews and clinical practice guidelines report an effect estimate together with a judgement of how much confidence readers can place in it. The Grading of Recommendations Assessment, Development and Evaluation (GRADE) approach is the most widely used framework for that second judgement.[@pmid18436948] For a body of randomised evidence, certainty starts at high and is rated down for risk of bias, inconsistency, indirectness, imprecision and publication bias, and the result is presented in a Summary of Findings table or an evidence profile.

In practice, the rating is usually done after, and apart from, the statistical analysis. Reviewers run the meta-analysis in one program and transcribe the pooled estimates into another, often GRADEpro GDT,[@gradepro] before rating each domain. This arrangement has three consequences. Transcription can introduce errors. The rationale for each judgement is recorded in free text, if at all, so a reader cannot check how a rating followed from the numbers. And because GRADE domains are judgements rather than formulas, different reviewers looking at the same data can reach different conclusions. In one study of trained raters following GRADE, agreement between two independent raters was substantial but far from complete (inter-rater reliability 0.66 to 0.72).[@pmid23623694]

In 2025 the GRADE Working Group's Core GRADE series in *The BMJ* restated the essential judgements for comparing two interventions.[@pmid40233981; @pmid40262844] Several articles in the series express a domain as a flowchart: choosing the target of the certainty rating and assessing imprecision,[@pmid40300802] inconsistency,[@pmid40328467] risk of bias and publication bias,[@pmid40360206] and indirectness.[@pmid40393729; @pmid41386580] Further articles cover Summary of Findings tables[@pmid40425239] and the move from evidence to recommendations.[@pmid40461180] A flowchart is closer to an algorithm than a narrative description is, but its nodes still contain qualitative questions such as "is evidence dominated by high risk of bias studies?" or "are the point estimates on both sides of the threshold?". To be applied consistently, each such question needs either an explicit numerical rule or an explicit answer from the reviewer, recorded together with its reason.

The R ecosystem has mature packages for pairwise meta-analysis, such as {meta}[@pmid31563865] and {metafor},[@viechtbauer2010] but neither of these carries a meta-analysis through to a GRADE certainty rating. CINeMA addresses certainty for network meta-analysis,[@pmid32243458] a different setting with different domains. I therefore developed pmatools, an R package with a companion web application that takes a pairwise meta-analysis from data to Summary of Findings table and operationalises the Core GRADE flowcharts. This article describes its design and reports three checks: numerical agreement of its estimates with two established implementations, reproducibility of its outputs, and the behaviour of its rating procedures when applied to published trial data.

# Methods

## Design principles

pmatools was built around four principles.

*Reuse, do not re-implement, estimation.* All pooled estimates, confidence intervals, heterogeneity statistics, forest plots and funnel plots come from {meta}.[@pmid31563865] pmatools adds data handling, the certainty rating and the outputs. A user who already has a {meta} object can pass it directly to the rating function `grade_meta()`.

*One threshold, used consistently.* Core GRADE asks reviewers first to choose the target of the certainty rating: whether there is any effect (a null threshold) or whether the effect is important (a minimal important difference, MID).[@pmid40300802] In pmatools this choice is made once per outcome, before any domain is rated, and the same threshold is then used by the risk of bias, inconsistency, imprecision and publication bias procedures. The threshold can be entered on the ratio scale or as an absolute risk difference at a stated control-group risk; an absolute difference is converted separately for an increase and a decrease in risk, because the two do not correspond to reciprocal ratios. For guideline use, Core GRADE requires an MID rather than the null;[@pmid40461180] pmatools therefore makes the MID the default and requires a value before rating.

*Every judgement carries its provenance.* For each domain `grade_meta()` returns the judgement, the number of levels rated down, whether the judgement was computed by pmatools or supplied by the reviewer, and a note that states the numbers and the flowchart route behind it. A reviewer can override any computed judgement, and an override requires a written rationale. Judgements use the Core GRADE vocabulary: not serious, serious, very serious and (only by reviewer entry) extremely serious.[@pmid40262844]

*Reproducibility by default.* Every analysis can be exported as a single archive that contains the input data in long format, an `analysis.R` script that re-runs the full workflow with `library(pmatools)`, the plots, the Summary of Findings table and evidence profile as Word documents, and a plain-text results file.

## Implementation

pmatools is written in R (version 4.1 or later). Version 0.14.0, described here, exports 33 functions and depends on {meta}, {flextable}, {officer}, {tibble}, {dplyr}, {rlang}, {glue} and {zip}. Binary outcomes are pooled as odds ratios or risk ratios and continuous outcomes as mean differences, standardised mean differences or ratios of means. The defaults are a random-effects model with the restricted maximum-likelihood estimator of between-study variance[@pmid30067315] and, when three or more studies are available, the Hartung–Knapp adjustment of the confidence interval[@pmid24548571] and a 95% prediction interval. For rare events, a separate function fits several methods recommended for sparse data and reports them side by side.[@pmid29650528; @pmid38750630]

The web application (version 3.15.0 at the time of writing) is a Shiny wizard[@shiny] with four steps: data, meta-analysis, certainty and export. It does not reimplement the analysis; it loads the package source code and calls the same functions as the R interface. Data can be uploaded as CSV, TSV or Excel files or pasted from a spreadsheet. Each certainty domain has its own page with the question, the evidence the procedure used, the flowchart with the route taken, and the decision, and a domain counts as complete only after the reviewer has ticked that they reviewed it. Outcomes are saved as they are completed, so that a review with several outcomes produces one combined Summary of Findings table.

## Operationalisation of the Core GRADE domains

Table 1 summarises how each domain is operationalised. Numbers that appear in a Core GRADE source are reported as such; all other cut-offs are pmatools conventions, are labelled as such in the notes attached to every judgement, and can be changed or bypassed by the reviewer.

**Risk of bias.** Reviewers enter a risk-of-bias rating for each study, for example from RoB 2.[@pmid31462531] Studies are classified as low or high risk of bias (the reviewer decides on which side "some concerns" falls). Following the Core GRADE Guide's risk-of-bias flowchart,[@coregradeguide] pmatools first asks whether the evidence is dominated by studies at high risk of bias, operationalised as those studies carrying at least 55% of the inverse-variance weight; the Guide names >65% and ≥55% as candidate cut-offs. If it is dominated, the domain is rated down by one level. If not, pmatools asks whether the estimates from high and low risk of bias studies differ substantially. It counts a difference as substantial only when the two pooled estimates fall in different zones relative to the threshold (or differ by more than 20% in magnitude within the same zone) *and* a test for subgroup differences has p < 0.05. If they differ substantially, the analysis is restricted to the low risk of bias studies, without rating down; otherwise all studies are used, again without rating down.

**Inconsistency.** Core GRADE relies on visual inspection of the forest plot and warns against hard rules for I².[@pmid40328467] pmatools therefore treats its automatic path as a proposal. Step 1 uses I² > 30%, the only number the source gives,[@pmid40328467; @pmid12958120] as a surrogate for important heterogeneity. If heterogeneity is present, step 2 classifies each study's point estimate as above, within or below the threshold. If at least 80% of studies fall in one zone (pmatools' operationalisation of the "majority" in Core GRADE 3, which gives no number) the domain is not rated down. If at least 20% fall on each side, the domain is rated down two levels unless the reviewer judges that a credible subgroup effect, assessed for example with ICEMAN,[@pmid32778601] explains the split; if it does, the domain is not rated down. When neither share is reached, it is rated down one level. The two-level rule is pmatools' own: Core GRADE 3 regards rating down two levels for inconsistency as rarely warranted, and its flowchart does not distinguish one level from two. A reviewer who prefers one level can override the judgement with a written reason. The flowchart nodes can also be answered directly.

**Indirectness.** Indirectness cannot be computed from the data. pmatools accepts an overall judgement, a judgement per study (displayed as a forest plot stratified by indirectness), or answers for each PICO element following the published indirectness decision algorithm.[@pmid40393729; @pmid41386580]

**Imprecision.** pmatools follows the Core GRADE imprecision flowchart.[@pmid40300802] If the 95% confidence interval crosses the threshold, the domain is rated down one level, or two if it crosses the threshold on both sides. If it does not cross, an effect of moderate size is not rated down. For an effect large enough to be implausible (by default a relative risk reduction above 30%, or its mirror image for an increase, for binary outcomes and a standardised effect of 0.8 or more for continuous outcomes), the route continues. Whether an effect of that size is implausible depends on the field, so the reviewer can answer this question instead; if the effect is judged plausible, the domain is not rated down. For binary outcomes the ratio of the upper to the lower confidence limit is read first, and a ratio of at least 2.5 for an odds ratio or 3 for a risk ratio leads to a proposal of two levels. Otherwise the optimal information size (OIS) is checked:[@pmid21839614] with fewer participants than the OIS the domain is rated down one level. For continuous outcomes, a total of 800 participants or more is not rated down, and otherwise fewer than 30% of the OIS leads to a proposal of two levels. For binary outcomes the OIS is computed from the control-group risk and a modest relative risk change (20% by default), as Core GRADE 2 advises, and for continuous outcomes from the threshold, with every step written to the notes.

**Publication bias.** pmatools follows the Core GRADE Guide's publication bias flowchart.[@coregradeguide; @pmid40360206] It first asks whether the studies showed an important effect, since an unimportant effect gives publication bias nothing to exaggerate. It then asks whether most studies are small and industry-sponsored (rate down one level if so). With ten or more studies it examines funnel-plot asymmetry by Egger's test[@pmid9310563; @pmid21784880] (p < 0.05 is a pmatools convention; the source names no p-value), and with fewer it asks whether unpublished studies are documented. pmatools adds one question that is not in the flowchart: if the reviewer states that registry coverage is complete enough to make reporting bias unlikely, the domain is not rated down. It is asked after the question on small, industry-sponsored studies and has no effect unless the answer is yes. A forest plot of studies with and without results for the outcome supports the assessment of missing evidence.[@pmid37984978]

The final certainty is the starting level minus the sum of the domain downgrades. Core GRADE asks reviewers to step back and avoid double counting when several domains are borderline;[@pmid40262844] pmatools does not model this step, and the notes direct reviewers to override borderline domains where appropriate.

Summary of Findings tables follow the Core GRADE 6 layout and plain-language statements.[@pmid40425239] Absolute effects are computed from the control-group risk and the pooled relative effect, and a standardised mean difference can optionally be re-expressed as an odds ratio by Chinn's method.[@pmid11113947]

## Verification

I verified the software in three ways. All analyses used version 0.14.0 (commit 5916ded) with R 4.5.1, {meta} 8.3-0 and {metafor} 5.0-1, and can be reproduced with the scripts in the repository's `paper/medrxiv/analysis/` directory.

*Data.* pmatools ships with aggregate data from a published systematic review of CBT-I for major depressive disorder with comorbid insomnia.[@pmid39242039] The file contains, for each of 18 randomised trials, arm-level counts and means as reported by the trials and per-trial RoB 2 ratings, given separately for depression and insomnia outcomes. I analysed four outcomes: depression response (binary; 17 trials), depression severity (continuous; 17 trials), insomnia remission (binary; 16 trials) and insomnia severity (continuous; 17 trials), the severity outcomes at end of treatment. One trial reported insomnia severity only, and another reported the depression outcomes only. Because the data are published aggregate data, no ethical approval was required.

*Numerical concordance.* For each outcome I fitted the random-effects model (REML, Hartung–Knapp interval; odds ratio with a continuity correction of 0.5 for zero cells, or Hedges' standardised mean difference) in three ways: through `pmatools::run_ma()`, by calling {meta}'s `metabin()` or `metacont()` directly on the arm-level data with the same settings, and with {metafor}'s `rma()` on effect sizes computed by `escalc()`. For the standardised mean difference the two packages use different default formulas for the sampling variance, so I ran {metafor} both with its default and with the formula {meta} uses (`vtype = "UB"`). I compared the pooled estimate, confidence limits, between-study variance (τ²) and I². Because {metafor} by default reports an I² derived from τ², I recomputed Higgins' Q-based I² from its Q statistic so that the same quantity was compared.

*Reproducibility.* I ran the full analysis script twice in separate R processes and compared SHA-256 hashes of all output files. I also ran the package test suite (49 test files) and the web application's test suite.

*Worked application and sensitivity analysis.* I rated the four outcomes with `grade_meta()`, using a threshold of odds ratio 1.25 for the binary outcomes and a standardised mean difference of 0.2 for the severity outcomes. The binary OIS used a control-group risk of 25%. Indirectness was entered as not serious and industry sponsorship as absent, as these require reviewer judgement. For depression response I then varied the threshold (null, odds ratio 1.25, 1.5 and 2.0) and the risk of bias dominance cut-off (55% and 65%). Separately, I entered the same data into the web application and compared its forest plot, domain judgements and Summary of Findings table with the R output. These ratings illustrate the software; they are not a re-rating of the published review, which used different methods.

# Results

## Numerical concordance

Table 2 shows the results. For depression response and insomnia remission, the pooled log odds ratios, confidence limits, τ² and I² from the three implementations agreed to within 10^−13^, the level of floating-point rounding; the pmatools and direct {meta} results were identical. For depression severity and insomnia severity, pmatools and {meta} were again identical. With its default settings {metafor} differed by at most 0.0010 and 0.0017, respectively, in the standardised mean difference and its confidence limits, by at most 0.0011 in τ² and by at most 0.2 percentage points in I². The study-level effect sizes (Hedges' g) were identical; the differences came only from the default formula for their sampling variance. With {meta}'s formula, {metafor} agreed to within 10^−13^.

## Reproducibility

Two independent runs of the analysis script produced byte-identical output files. The package test suite (4,816 expectations) and the application test suite (3,535 expectations) passed without failures or skipped tests.

## Worked application

Figure 1 shows the meta-analysis step of the web application for depression response, and Figure 2 the risk of bias page with the flowchart and the route taken. Table 3 and Figure 4 give the certainty ratings.

For depression response (17 trials, 4,762 participants), the pooled odds ratio was 2.33 (95% CI 1.62 to 3.34; I² 36%). Studies at high risk of bias carried 38% of the weight, below the 55% cut-off, and the estimates from high and low risk of bias studies were in the same zone and differed by 5% (Figure 3), so risk of bias was not rated down. I² exceeded 30%; 13 of 17 study estimates (76%) lay above the threshold and four within it, short of the 80% rule, so inconsistency was rated down one level. The confidence interval lay entirely above the threshold. The effect exceeded the size pmatools treats as implausibly large, so the ratio of the confidence limits was read first (2.06, below the odds-ratio cut-off of 2.5) and then the OIS; the number of participants exceeded it (2,496 needed), and imprecision was not rated down. Egger's test gave p = 0.93. Certainty was moderate.

For depression severity (17 trials, 4,564 participants), the pooled standardised mean difference was −0.49 (95% CI −0.70 to −0.27; I² 68%). Ten of 17 study estimates (59%) lay beyond the threshold in the direction of benefit, six within it and one beyond it in the direction of harm, so inconsistency was rated down one level. No other domain was rated down, and certainty was moderate.

For insomnia remission (16 trials, 4,721 participants; odds ratio 3.67, 95% CI 2.34 to 5.74; I² 32%) and insomnia severity (17 trials, 4,542 participants; standardised mean difference −0.83, 95% CI −1.09 to −0.57; I² 75%), no domain was rated down and certainty was high. For insomnia remission the ratio of the confidence limits was 2.45, just below the cut-off of 2.5 at which imprecision would have been rated down two levels. The two severity outcomes illustrate the difference between I² and Core GRADE inconsistency. I² was higher for insomnia severity than for depression severity, but 16 of 17 insomnia estimates (94%) lay beyond the threshold in the direction of benefit, so the heterogeneity did not change the clinical conclusion and the procedure did not rate down, whereas the depression estimates were split between important and unimportant effects. A reviewer who judges the spread in magnitude important can override this, with a reason.

## Sensitivity of the rating to the threshold

The certainty rating for depression response depended on the threshold (Table 3). With a null threshold the rating target became "any non-null effect"; 15 of 17 study estimates (88%) favoured CBT-I, so inconsistency was not rated down, and certainty was high. With odds ratio thresholds of 1.25 and 1.5 it was moderate. With 2.0 the confidence interval (1.62 to 3.34) crossed the threshold, imprecision was rated down as well, and certainty fell to low. Changing the dominance cut-off from 55% to 65% did not change any judgement.

## Discrepancy found in the web application

The forest plot and domain judgements in the web application matched the R output. The Summary of Findings table did not: it reported 4,808 participants for depression response instead of 4,762. The difference is the 46 participants of the one trial that did not report the outcome. The application keeps such a trial in the data set so that missing evidence can be displayed, and {meta} retains its arm sizes with a missing effect estimate; the participant total summed every row, whereas the number of studies (17) correctly excluded it. The same summation also entered the optimal information size check. The analysis script of this article removes the trial before calling the package, so the figures in this article were not affected. I corrected the count so that only studies contributing an estimate are summed, added regression tests for the package and the application, and confirmed that the outputs of the analysis script are unchanged (pmatools pull request 44, commit 3b85095).

A later review of the statistical code of version 0.12.1, assisted by Claude (Anthropic), found further errors, most of them in options that the worked application does not use, such as absolute-risk thresholds, ratios of means, multi-arm trials and non-randomised evidence. They are listed in the package's change log and corrected in version 0.13.0, with regression tests. Version 0.14.0 then changed the default for imprecision so that the confidence interval ratio is read before the OIS, as the Core GRADE flowchart draws it. Re-running the analyses with version 0.14.0 left every estimate, judgement and threshold scenario in this article unchanged.

# Discussion

pmatools links a pairwise meta-analysis to a Core GRADE certainty rating in one reproducible workflow. Its estimates agree with {meta} and {metafor}, its outputs are reproducible to the byte, and each domain judgement records its route through the Core GRADE flowchart, the numbers behind it and whether a person or the software made it. In the worked application the ratings followed the flowcharts as intended, and the sensitivity analysis showed that the threshold, a choice the reviewer must make before rating, changed the final certainty by up to two levels, whereas the one pmatools cut-off that I varied, the dominance cut-off, changed nothing.

This last finding has a practical implication. Core GRADE places the choice of threshold before the rating,[@pmid40300802; @pmid40461180] and pmatools enforces that order. The CBT-I example shows why it matters: the same 17 trials support high, moderate or low certainty depending on whether the question is "is there any effect?" or "is the effect at least an odds ratio of 2?". Software that hides the threshold, or applies a default silently, would make this dependence invisible to the reader. pmatools prints the threshold, its source and the resulting rating target with every judgement and in the Summary of Findings footnotes.

Some of the rules pmatools uses are its own and not those of Core GRADE: the I² surrogate for visual inspection, the 80% and 20% zone shares, the two-level rule for inconsistency, the standardised effect of 0.8 as a large effect, the registry-coverage question, the p < 0.05 cut-offs for Egger's test and for the subgroup test, the 20% magnitude rule and the default dominance cut-off. I chose each to match the nearest statement in the Core GRADE articles or Guide, or an established tool, and each is labelled in the output as a pmatools convention. They are meant to make a first proposal transparent and reproducible, not to settle the judgement. The insomnia severity outcome shows the point: a reviewer who reads Core GRADE 3 may reasonably rate down for an I² of 75% even when almost all trials show an important benefit, and pmatools allows that, provided a reason is recorded.

The verification also detected an error in the web application's participant count. The discrepancy arose because the same information is assembled along two code paths, and it was found only by comparing the application's output with the R functions on real data.

## Limitations

pmatools covers pairwise comparisons of randomised trials. Network meta-analysis, which requires its own certainty framework,[@pmid32243458] and rating up non-randomised evidence are not supported. Indirectness and several flowchart nodes cannot be computed and depend on the reviewer. The rating procedures are only as good as their inputs: risk of bias depends on correct per-trial ratings, and Egger's test has low power and is uninformative with few studies.[@pmid21784880] The final certainty is an arithmetic sum of domain downgrades without the holistic step Core GRADE describes. The verification checked numerical agreement, reproducibility and agreement between the two interfaces; it did not test whether reviewers using pmatools rate more consistently, more quickly or more accurately than reviewers working without it. That question needs a study in which independent reviewers rate the same reviews with and without the software. Finally, pmatools is not an official GRADE Working Group tool, and the software and this article were developed by a single author.

## Conclusions

pmatools makes Core GRADE certainty ratings for pairwise meta-analysis reproducible from data to Summary of Findings table and makes the basis of each judgement visible. It is intended to support, not replace, the judgement that GRADE requires, and to be used within a systematic review that has a pre-specified, registered protocol.

# Declarations {.unnumbered}

**Software and data availability.** pmatools is available at https://github.com/ykfrkw/pmatools under a CC BY 4.0 licence; the analyses in this article used version 0.14.0, commit 5916ded. The web application is available at https://yukifurukawa.jp/pmatools/. The aggregate trial data are distributed with the package (`inst/extdata/cbti_depression.csv`) and were extracted from published reports. The scripts that reproduce every result, table and figure in this article, their outputs and the R session information are in `paper/medrxiv/analysis/` of the same repository.

**Ethics.** This study used only aggregate data from published trials and did not involve human participants; ethical approval was not required.

**Licence.** This preprint is made available under a CC BY 4.0 licence (Creative Commons Attribution 4.0 International).

**Funding.** This work received no external funding.

**Competing interests.** The author declares no competing interests.

**Author contributions (CRediT).** Yuki Furukawa: conceptualisation, methodology, software, validation, writing – original draft, writing – review and editing.

**Use of artificial intelligence.** The author used Claude (Anthropic) to assist with writing code and with drafting and editing this manuscript, including the verification scripts. The author reviewed all AI-assisted code and text and takes full responsibility for the software and the article.

**Acknowledgements.** I thank the Core GRADE methodologists who reviewed an earlier version of the web application and advised on the Core GRADE approach. Their help does not imply endorsement of pmatools; the author is responsible for the software and the article.

# References {.unnumbered}

::: {#refs}
:::

\newpage

# Tables {.unnumbered}

**Table 1. How pmatools operationalises each Core GRADE domain.** Values marked † are pmatools conventions, not Core GRADE criteria; each is reported in the notes of the judgement it affects and can be changed or replaced by a reviewer answer.

| Domain | Core GRADE source | Computed by pmatools | Reviewer input |
|---|---|---|---|
| Target of rating | Core GRADE 2, Fig 2 | Target (important effect, little or no difference, non-null effect) from the point estimate and threshold | Threshold type and value (MID required by default); direction of benefit; clinical question |
| Risk of bias | Core GRADE Guide Fig 7-2 | Weight of high risk of bias studies vs cut-off (55%, one of the Guide's two candidates); shift between low- and all-study estimates (zones; 20%†) with subgroup test p < 0.05† | Per-study ratings; side for "some concerns"; answers to nodes |
| Inconsistency | Core GRADE 3, Fig 2 | I² > 30% as surrogate for visual inspection; zone shares ≥ 80%† and ≥ 20%†; two levels when ≥ 20% fall on each side without a credible subgroup effect† | Answers to nodes; credibility of subgroup explanation |
| Indirectness | Core GRADE 5; indirectness decision algorithm | None (display only) | Overall, per-study or per-PICO-element judgements |
| Imprecision | Core GRADE 2, Fig 4 | CI against threshold; for implausibly large effects (relative risk reduction > 30% or its mirror image; SMD ≥ 0.8†), CI ratio (binary) and OIS | Control-group risk; plausibility of a large effect |
| Publication bias | Core GRADE Guide Fig 9-1 | Important effect; k ≥ 10; Egger's test p < 0.05† | Small industry-sponsored studies; complete registry coverage†; documented unpublished studies; visual asymmetry |

\newpage

**Table 2. Pooled estimates from pmatools, {meta} called directly and {metafor}.** Random-effects model, REML estimator of τ², Hartung–Knapp confidence interval. I² for {metafor} is Higgins' Q-based I², recomputed from its Q statistic.

| Outcome (k) | Implementation | Estimate (95% CI) | τ² | I² (%) |
|---|---|---|---|---|
| Depression response, OR (17) | pmatools | 2.328 (1.622 to 3.341) | 0.1678 | 36.1 |
| | {meta} | 2.328 (1.622 to 3.341) | 0.1678 | 36.1 |
| | {metafor} | 2.328 (1.622 to 3.341) | 0.1678 | 36.1 |
| Depression severity, SMD (17) | pmatools | −0.488 (−0.703 to −0.273) | 0.1012 | 68.1 |
| | {meta} | −0.488 (−0.703 to −0.273) | 0.1012 | 68.1 |
| | {metafor}, default variance | −0.489 (−0.704 to −0.273) | 0.1017 | 68.2 |
| | {metafor}, {meta}'s variance | −0.488 (−0.703 to −0.273) | 0.1012 | 68.1 |
| Insomnia remission, OR (16) | pmatools | 3.665 (2.342 to 5.736) | 0.2050 | 31.9 |
| | {meta} | 3.665 (2.342 to 5.736) | 0.2050 | 31.9 |
| | {metafor} | 3.665 (2.342 to 5.736) | 0.2050 | 31.9 |
| Insomnia severity, SMD (17) | pmatools | −0.829 (−1.091 to −0.568) | 0.1820 | 75.3 |
| | {meta} | −0.829 (−1.091 to −0.568) | 0.1820 | 75.3 |
| | {metafor}, default variance | −0.831 (−1.093 to −0.569) | 0.1831 | 75.5 |
| | {metafor}, {meta}'s variance | −0.829 (−1.091 to −0.568) | 0.1820 | 75.3 |

CI, confidence interval; OR, odds ratio; SMD, standardised mean difference (Hedges' g). Maximum absolute differences between pmatools and {metafor}: < 10^−13^ for every quantity of both binary outcomes (log scale) and, with {meta}'s variance formula, of both continuous outcomes; with {metafor}'s default formula, 0.0010 (depression severity) and 0.0017 (insomnia severity) for the SMD and its confidence limits.

\newpage

**Table 3. Certainty ratings in the worked application and sensitivity of depression response to the threshold and dominance cut-off.** Entries are levels rated down (0 = not rated down). Indirectness was entered as not serious in all analyses.

| Outcome and scenario | Rating target | RoB | Inconsistency | Imprecision | Publication bias | Certainty |
|---|---|---|---|---|---|---|
| **Depression response** | | | | | | |
| Null threshold | Non-null effect | 0 | 0 | 0 | 0 | High |
| OR 1.25 (base case) | Important effect | 0 | −1 | 0 | 0 | Moderate |
| OR 1.5 | Important effect | 0 | −1 | 0 | 0 | Moderate |
| OR 2.0 | Important effect | 0 | −1 | −1 | 0 | Low |
| OR 1.25, dominance cut-off 65% | Important effect | 0 | −1 | 0 | 0 | Moderate |
| **Depression severity**, SMD 0.2 | Important effect | 0 | −1 | 0 | 0 | Moderate |
| **Insomnia remission**, OR 1.25 | Important effect | 0 | 0 | 0 | 0 | High |
| **Insomnia severity**, SMD 0.2 | Important effect | 0 | 0 | 0 | 0 | High |

OR, odds ratio; RoB, risk of bias; SMD, standardised mean difference.

\newpage

# Figures {.unnumbered}

![**Figure 1. Step 2 of the pmatools web application: meta-analysis of depression response.** The left panel holds the model configuration (outcome name, direction of benefit, outcome type); the right panel shows the forest plot computed by {meta}. The trial with no results for this outcome (Lopez2019) is kept in the data set so that missing evidence can be assessed later. Screen capture of version 3.14.0 run locally on the bundled sample data.](figures/fig1_app_step2.png){width=100%}

![**Figure 2. The risk of bias page of Step 3 for depression response.** The summary line states the judgement and whether it was computed or entered; the evidence panel shows the number and weight share of high risk of bias studies against the dominance cut-off and the subgroup test; the flowchart marks the route taken, with the answer to each node and who gave it ("No · auto"). Before the domain counts as complete, the reviewer must tick that it was reviewed (not shown).](figures/fig2_app_rob.png){width=88%}

![**Figure 3. Forest plot of depression response stratified by risk of bias, as produced by `plot_forest_rob()`.** The test for subgroup differences across the three RoB 2 categories is shown at the bottom.](figures/fig3_forest_rob.png){width=80%}

![**Figure 4. Summary of Findings table for the four outcomes, as produced by `grade_table()`.** The domain columns show which domains were rated down, and the footnotes give the numbers behind the inconsistency downgrades for the two depression outcomes.](figures/fig4_sof.png){width=100%}
