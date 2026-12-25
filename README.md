# pmatools

**End-to-end pairwise meta-analysis with certainty ratings following the Core GRADE series**

`pmatools` is an R package that runs the full pairwise meta-analysis pipeline — from data ingestion (long or wide format) through pooled effect estimation (binary or continuous) and forest/funnel plots — and rates the certainty of the resulting evidence following the **BMJ 2025 Core GRADE series** (Guyatt G et al., BMJ 2025). It produces a Summary of Findings flextable, a multi-outcome evidence-profile table, and a full Appendix report (docx/html/pdf/md), and bundles every artifact plus a reproducible `analysis.R` script into a single ZIP.

> **Disclaimer**: `pmatools` implements the Core GRADE series (Guyatt et al., BMJ 2025), which summarizes GRADE guidance; it is not an official GRADE Working Group tool.

---

## The Shiny app — how most people use pmatools

Most reviewers never call these functions directly. They use the **wizard**, a
Shiny front-end that walks a comparison from a spreadsheet to a finished
Summary of Findings without writing R — one outcome at a time, saving each as
it goes, so a review with several outcomes lands in one combined table. It is
for systematic reviewers and guideline panellists who have extracted their data
and now have to rate it; the R API below is for people who want the same
pipeline inside a script.

- **Live:** <https://yuki-furukawa.shinyapps.io/pmatools/>
- **Embedded** in the page at <https://yukifurukawa.jp/pmatools/>

The app lives in `shiny/` **in this repository** — it is not a separate
project. It does not install pmatools; the bundle carries the package sources
and `source()`s them, so a local run stages them first:

```bash
Rscript shiny/stage_bundle.R          # vendor R/ and inst/ into shiny/
Rscript -e 'shiny::runApp("shiny")'   # or shiny::runApp("shiny") in RStudio
```

Four steps, in order:

| Step | What you do |
|---|---|
| **1. Data** | load a file, paste a table, or take a bundled sample; map the columns; check the parsed rows |
| **2. Meta-analysis** | pick the effect measure and labels, pool, read the forest and funnel plots |
| **3. GRADE** | say which clinical question the rating answers, set the threshold it turns on, then work through the five domains, each with its algorithm explained and every automatic judgment overridable |
| **4. Export** | preview the Summary of Findings across every saved outcome, add the next one, then download the reproducible ZIP — data, `analysis.R`, plots, SoF and evidence profile |

**Step 3 opens by asking which clinical question the rating answers** — one of
*superiority* (is there any effect at all?), *clinically important superiority*
(is the effect large enough to matter?), *equivalence* (is the difference small
enough to be unimportant in either direction?) or *non-inferiority* (is it no
worse than the comparator by more than a set amount?). Clinically important
superiority is the default and is what earlier versions always assumed, so a
reviewer who never touches the control gets the rating they got before. The
choice decides which threshold is read, which sides of it are tested, whether a
threshold is required at all, and how the Summary of Findings sentence and its
footnote are worded — it is not a display option. The two margin questions are
deliberately **never prefilled**: a margin is a value from the review's protocol,
not something the app can suggest. See [shiny/SPEC.md](shiny/SPEC.md) §3.4.10b.

Outcomes are banked automatically the moment every certainty domain of one is
confirmed; Step 4 lists them beside the table they build. **+ Add next
outcome** there asks which kind is next: one to analyse from the data, or one
**no included study reported** — the row Core GRADE 6 wants for a prespecified
outcome the evidence base turns out to be silent on
([`not_reported_outcome()`](#outcomes-no-included-study-reported-v051),
without writing R).

The app has **its own version** (`shiny/DESCRIPTION`, currently 3.8.0), which
tracks separately from the package version (0.9.0) in the root `DESCRIPTION`.
They count different things: the package version counts changes to the
analysis and rating API, the app version counts changes to the wizard's UI, and
a release of one usually is not a release of the other. `shiny/DESCRIPTION` is
an rsconnect dependency manifest, never an installed package.

[shiny/SPEC.md](shiny/SPEC.md) is the app's authoritative specification.

---

## Installation

```r
# From GitHub
remotes::install_github("ykfrkw/pmatools")
library(pmatools)

# Local development (open pmatools.Rproj in RStudio)
devtools::load_all(".", reset = TRUE)
```

---

## Quick start

End-to-end: data -> meta-analysis -> certainty rating (Core GRADE series) -> SoF -> ZIP.

```r
library(pmatools)

# 1. Ingest study data (long or wide; auto-detected)
data <- ingest_data(system.file("extdata/cbti_depression.csv", package = "pmatools"))

# 2. Run meta-analysis
ma <- run_ma(data,
             outcome_type       = "binary",
             sm                 = "OR",
             experimental_label = "CBT-I",
             control_label      = "Control")

# 3. Plots (auto-laid-out; funnel includes Egger when k >= 10)
plot_forest(ma, title = "CBT-I for depression")
plot_funnel(ma)

# 4. Certainty rating, Core GRADE series (per-study RoB; Threshold drives
#    RoB / Inconsistency / Imprecision)
g <- grade_meta(ma,
                study_design = "RCT",
                rob          = data$rob[data$treat == "CBT-I"],
                small_values = "undesirable",
                threshold    = 1.25,    # OR-scale Threshold (auto-detected)
                ois_p0       = 0.25,
                outcome_name = "Depression response")

# 4b. Alternative (v0.4): specify the Threshold on the absolute scale.
#     50 per 1,000 ARD, converted to the OR scale at a 25% baseline risk.
#     The control-arm risk is given once and reaches all three places that
#     need it (see "One control-arm risk, three arguments" below).
g_abs <- grade_meta(ma,
                    study_design       = "RCT",
                    rob                = data$rob[data$treat == "CBT-I"],
                    small_values       = "undesirable",
                    threshold          = 0.05,   # absolute risk difference
                    threshold_scale    = "ard",
                    threshold_baseline = 0.25,   # control-arm risk (default: pooled)
                    outcome_name       = "Depression response")

print(g)
sof_table(g)                 # pastel palette, rates per 1,000
sof_table(g, per = 100)
sof_table(g, prediction = TRUE)

# 5. Reproducible ZIP bundle
export_bundle(ma, g, output_dir = "outputs", bundle_name = "cbti_depression")
```

`outputs/cbti_depression.zip` contains: `data_long.csv`, `analysis.R` (re-runs the
analysis with `library(pmatools)`), `results.txt`, the forest and funnel plots as
PDFs (`forest_plot.pdf`, `funnel_plot.pdf`, `funnel_trimfill.pdf`,
`pubias_missing_forest.pdf`), and the two tables as Word documents
(`sof_table.docx`, `grade_table.docx`). The certainty Appendix is a separate
call — `grade_report()`.

### Several outcomes in one session (v0.5)

Give the long-format data an `outcome` column and the whole pipeline runs once
per outcome. `run_ma()` still takes a single outcome; `run_ma_multi()` is the
orchestrator above it.

The bundled sample carries several outcomes in one wide file, so the first step is
to stack the ones you want into a long table with an `outcome` column. Three of
them — two binary, one continuous — are enough to show the shape:

```r
raw  <- read.csv(system.file("extdata/cbti_depression.csv", package = "pmatools"))
# Depression and insomnia outcomes were rated for risk of bias separately.
arms     <- data.frame(studlab = raw$study, treat = raw$treatment, rob = raw$rob_d)
arms_ins <- transform(arms, rob = raw$rob_i)

long <- rbind(
  cbind(arms, outcome = "Depression response",
        n = raw$n_randomized, event = raw$d_r,
        mean = NA_real_, sd = NA_real_),
  cbind(arms_ins, outcome = "Insomnia remission",
        n = raw$n_randomized, event = raw$n_remission,
        mean = NA_real_, sd = NA_real_),
  cbind(arms, outcome = "Depression severity",
        n = raw$d_ep_n, event = NA_integer_,
        mean = raw$d_ep_m, sd = raw$d_ep_sd)
)

# A study that did not measure an outcome simply has no row for it.
long <- subset(long, !is.na(n) & (!is.na(event) | !is.na(mean)))

data <- ingest_data(long, format = "long",
                    experimental_label = "CBT-I", control_label = "Control")

ma_list <- run_ma_multi(
  data,
  sm           = list("Depression response"  = "OR",     # or one value for all
                      "Insomnia remission"   = "OR",
                      "Depression severity"  = "SMD"),
  outcome_type = list("Depression response"  = "binary",
                      "Insomnia remission"   = "binary",
                      "Depression severity"  = "continuous")
)

# Each outcome keeps only the studies that reported it, so the risk-of-bias
# vector is read back per outcome rather than shared.
rob_of <- function(outcome) {
  data$rob[data$outcome == outcome & data$treat == "experimental"]
}

set <- grade_meta_multi(
  ma_list,
  common = list(study_design    = "RCT",
                threshold_type  = "mid",
                threshold       = 1.25,
                threshold_scale = "ratio",
                small_values    = "undesirable",
                follow_up       = "8-12 weeks"),
  per_outcome = list(
    "Depression response"  = list(rob = rob_of("Depression response"),
                                  ois_p0 = 0.25, ois_p1 = 0.40),
    "Insomnia remission"   = list(rob = rob_of("Insomnia remission"),
                                  ois_p0 = 0.18, ois_p1 = 0.30),
    "Depression severity"  = list(rob             = rob_of("Depression severity"),
                                  threshold       = 0.2,
                                  threshold_scale = "auto",
                                  outcome_type    = "absolute",
                                  small_values    = "desirable",
                                  unit            = "SD units")
  ),
  primary = "Depression response"
)

# An outcome the review prespecified that no included study reported (v0.5.1).
# It gets a row of the summary table, but no effect estimate and no rating.
set <- add_not_reported(set, "Quality of life",
                        follow_up = "8-12 weeks",
                        reason    = "Prespecified; no included trial measured it.")

print(set)                                   # certainty / rating target / analysis set
#> -- Multi-outcome Certainty Set (Core GRADE series) -------
#>  Outcomes : 4
#>  Primary  : Depression response
#>  Data     : 100 rows of long-format data
#>
#>   #  Outcome / certainty / rating target / analysis set
#>   1  Depression response  [primary]
#>      Moderate   | Important effect         | all studies
#>   2  Insomnia remission
#>      High       | Important effect         | all studies
#>   3  Depression severity
#>      Moderate   | Important effect         | all studies
#>   4  Quality of life
#>      <not reported> | -                        | -
#> ----------------------------------------------------------

set <- reorder_outcomes(set, c("Depression response", "Insomnia remission",
                               "Depression severity", "Quality of life"))
grade_table(set, style = "bmj")              # rows follow set$order
export_bundle(set, output_dir = "outputs", bundle_name = "all_outcomes")
```

`outputs/all_outcomes.zip` puts the summary table, the evidence profiles, the
multi-outcome `analysis.R`, the data and a `README.txt` at the top level, and one
`outcomes/NN_name/` directory per outcome (plots, `results.txt`, that outcome's
data and evidence profile). An outcome that fails to fit or rate is skipped with
a warning rather than taking the session down — the one exception being the Core
GRADE 2 entry gate, which still aborts.

Full walkthrough, `pmatools_set` reference and the export layout:
[Multi-outcome workflow](#multi-outcome-workflow-v05).

### Shorter version: certainty rating only, on an existing meta object

```r
m <- meta::metabin(event.e = c(10,15,20), n.e = c(50,60,70),
                   event.c = c(15,20,25), n.c = c(50,60,70),
                   studlab = c("A","B","C"), sm = "OR",
                   prediction = TRUE)

# v0.4 breaking change: every manual domain-judgment override (scalar rob,
# indirectness != "not_serious", inconsistency, imprecision, pubias_funnel_asymmetry)
# requires a matching *_rationale argument.
# v0.5 breaking change: threshold_type defaults to "mid", which requires a
# threshold. Use threshold_type = "null" to rate certainty in a true
# underlying effect, or require_threshold = FALSE to run without a MID.
g <- grade_meta(m, study_design = "RCT", rob = "some_concerns",
                rob_rationale = "RoB2 consensus: some concerns from missing outcome data",
                small_values = "undesirable", indirectness = "not_serious",
                threshold = 1.25, threshold_scale = "ratio",
                outcome_name = "My Outcome")
print(g)
sof_table(g)
```

---

## Background: GRADE and the BMJ 2025 Core GRADE series

GRADE is the international standard for rating certainty of evidence and grading strength of recommendations. The **BMJ 2025 Core GRADE series** (Guyatt G and colleagues) distills the essential judgments needed to summarize comparative evidence:

| Article | Topic | PMID |
|---------|-------|------|
| Introduction | Why Core GRADE is needed | — |
| Core GRADE 1 | Overview and PICO framing | 40262844 |
| Core GRADE 2 | Choosing the target of certainty rating and assessing imprecision | 40300802 |
| Core GRADE 3 | Rating inconsistency | 40328467 |
| Core GRADE 4 | Risk of bias, publication bias, rating up | 40360206 |
| Core GRADE 5 | Assessing indirectness | 40393729 |

GRADE certainty starts at **High** for RCTs (or **Low** for observational studies) and can be downgraded across five domains.

---

## The five Core GRADE domains

### Overview

| Domain | Auto-computed? | Source |
|--------|---------------|--------|
| Risk of Bias | Partial (auto flowchart when vector supplied) | User argument + meta weights |
| Inconsistency | **Yes** (flowchart auto-detected from I², Q, TE direction) | meta object |
| Indirectness | **No** — manual input (optionally as PICO subdomains) | User argument |
| Imprecision | **Yes** | CI width, null crossing, OIS |
| Publication Bias | **Yes** (Egger's test when k ≥ 10) | meta object |

### Downgrade scale

The values pmatools stores **are** the words the Core GRADE papers use. Core
GRADE 1:

> We characterise limitations in each of these domains involved in rating down
> certainty as **not serious; serious; very serious; or, rarely, extremely
> serious.**

| pmatools value | Core GRADE wording | Downgrade |
|----------------|--------------------|-----------|
| `"not_serious"` | not serious | 0 |
| `"serious"` | serious | −1 |
| `"very_serious"` | very serious | −2 |
| `"extremely_serious"` | extremely serious | −3 |

Read a Core GRADE paper with one hand and this code with the other and the two
now say the same thing. The `$downgrade` column still carries the signed number
if you want to be certain.

`"extremely_serious"` (−3) is **manual only**. No automated path in pmatools
produces it — none of the Core GRADE flowcharts describes a three-level
downgrade, and the source calls the level rare. Write it yourself, on any of
the scalar domain arguments (with the rationale they already require), or pick
`Extremely serious (-3)` from a domain override menu in the Shiny app. The
maximum any assessor reaches on its own is −2.

Legacy labels are accepted and normalized permanently, because their meaning
never moved: `"no"` → `"not_serious"` (0), and `"some"` / `"some_concerns"` →
`"serious"` (−1).

> **Migrating from 0.5.0 or earlier: a bare `"serious"` now errors.**
> Up to 0.5.0 `"serious"` was pmatools' own name for the source's *very
> serious* and rated a domain down **two** levels. From 0.5.1 it carries the
> source's meaning and rates down **one**. The spelling did not change, so a
> script written against either release would keep running and report a
> different certainty rating. pmatools therefore refuses the bare string for
> one release and tells you which to write instead:
>
> - you meant rate down **1** level (Core GRADE's *serious*) → write
>   `"some_concerns"`
> - you meant rate down **2** levels (Core GRADE's *very serious*) → write
>   `"very_serious"`
>
> Both mean exactly what they meant in 0.5.0. The refusal is temporary: a
> later release will accept a plain `"serious"` again, as −1.

### Starting and final certainty

| Study design | Starting score |
|-------------|---------------|
| RCT | 4 (High) |
| Observational | 2 (Low) |

| Final score | Certainty | Symbol |
|-------------|-----------|--------|
| 4 | High | ⊕⊕⊕⊕ |
| 3 | Moderate | ⊕⊕⊕○ |
| 2 | Low | ⊕⊕○○ |
| ≤1 | Very Low | ⊕○○○ |

---

## Domain-by-domain logic

### 0. Target of the certainty rating (BMJ Core GRADE 2, Fig 2)

Before any domain is judged, Core GRADE asks *what* the certainty is about.
`grade_meta()` makes that choice explicit and mandatory.

```r
# "Is there an important effect or not?" -> MID threshold (default).
# A threshold is REQUIRED; the error message quotes suggest_threshold().
grade_meta(m, threshold_type = "mid", threshold = 1.25, threshold_scale = "ratio")

# "Is there a true underlying effect, benefit or harm?" -> null threshold.
grade_meta(m, threshold_type = "null")

# Escape hatch: keep the pre-0.5 MID-free behaviour.
grade_meta(m, require_threshold = FALSE)
```

A second answer is required alongside it, and this one has no escape hatch:
`small_values` says which way benefit runs for the outcome (`"desirable"` if a
small value is good, `"undesirable"` if a small value is bad). Risk of bias and
Imprecision both consume it, both used to guess in its absence, and every
example below assumes it has been supplied — see the `small_values` table under
[Risk of Bias](#1-risk-of-bias-5-rule-mece-zone-based-decision-aligned-with-bmj-core-grade-4).

The target is then derived from the pooled point estimate:

| `threshold_type` | point estimate | target | threshold used by Imprecision |
|---|---|---|---|
| `"mid"`  | \|TE\| > MID   | `important_effect`        | ±MID |
| `"mid"`  | \|TE\| ≤ MID   | `little_to_no_difference` | ±MID |
| `"null"` | very near null | `little_to_no_difference` | ±MID |
| `"null"` | not near null  | `non_null_effect`         | null (0) |

"Very near null" is operationalized as \|TE\| ≤ MID (Core GRADE 2 gives no
numeric definition). Without a MID, nearness cannot be judged and the target
falls back to `non_null_effect`. The result is on the object as
`$rating_target`, `$rating_target_note` and `$rating_target_auto`, is printed
by `print()`, and is appended to the Imprecision domain notes.

Override it — with a mandatory rationale — when the panel disagrees:

```r
grade_meta(m, threshold = 1.25, threshold_scale = "ratio",
           rating_target = "little_to_no_difference",
           rating_target_rationale = "Panel targets an unimportant effect")
```

**If the rating will feed a guideline recommendation, `threshold_type = "null"`
is not an option.** Core GRADE 7:

> To inform recommendations, that threshold must be the MID (the smallest
> difference in effect that patients would consider important) rather than the
> null. Thus, **decisions on the MID must precede certainty ratings** in the
> evidence synthesis.

A null-threshold rating is a perfectly good systematic review result; it is just
not a usable input to a recommendation.

#### Which sides of the threshold: `threshold_sides` (v0.5.1)

`threshold_type` says *which* threshold the rating is anchored to.
`threshold_sides` says **which of its two sides Imprecision tests**, and it is
what an equivalence claim and a non-inferiority claim disagree about:

```r
# Equivalence: is the difference small enough to be unimportant EITHER way?
grade_meta(m, threshold = 1.25, threshold_scale = "ratio",
           threshold_sides       = "both",        # the default
           rating_target         = "little_to_no_difference",
           rating_target_rationale = "The review asks an equivalence question",
           plain_language_frame  = "equivalence")

# Non-inferiority: is it no worse than the comparator by more than the margin?
grade_meta(m, threshold = 1.25, threshold_scale = "ratio",
           threshold_sides       = "worse_only",  # one-sided
           rating_target         = "little_to_no_difference",
           rating_target_rationale = "The review asks a non-inferiority question",
           plain_language_frame  = "non_inferiority")
```

`"both"` is the default and is the two-sided question every earlier release
asked, so a call that omits the argument is unchanged. `"worse_only"` stops a
confidence interval that runs far past the **better**-side threshold from rating
the claim down — that is not evidence against non-inferiority. Which side is
worse comes from `small_values` and from nothing else: `"desirable"` (a small
value is good) makes the worse side `+threshold`, `"undesirable"` makes it
`−threshold`. `"worse_only"` **requires** a threshold and refuses without one,
with no number in the message, because a margin is a design parameter of the
review's own question and not a convention `suggest_threshold()` can propose.

**Only the one-level test becomes one-sided.** `crosses_both_thresholds` — the
two-level `−2` branch — keeps its two-sided definition deliberately:
non-inferiority is a strictly weaker claim about the same interval than
equivalence, so asking it must never earn a *deeper* downgrade. `SPEC.md`
§4.5.1b has the boolean table, the worked reductio, and the two named
non-crossing-branch exceptions to the global monotonicity inequality.

`plain_language_frame` is presentation only — it selects one of two new
plain-language families keyed by the threshold *zone* (`within` / `crosses` /
`beyond`) rather than by the direction of the effect. Core GRADE 6 Box 1 has no
wording for either question, so every cell of both families is tagged as having
no Box 1 counterpart and **must not be cited as GRADE wording** (`SPEC.md`
§5.5c). The rated object gains `$threshold_sides`, `$plain_language_frame` and
`$threshold_zone`.

### 1. Risk of Bias (Core GRADE Guide Fig 7-2, formerly Core GRADE 4 Fig 2)

**Scalar input — flowchart bypassed** (v0.4.0+: requires `rob_rationale`):

```r
grade_meta(m, rob = "very_serious",
           rob_rationale = "RoB2 consensus: high risk of bias in most domains")
```

**Per-study vector — Core GRADE Guide Fig 7-2 applied (v0.6.0):**

Studies are first folded into a binary low / high classification
(`rob_some_concerns` decides which side "some concerns" lands on), then the
figure's first node asks whether the evidence is **dominated** by high risk of
bias studies — whether they carry at least `rob_dominant_threshold` (default
`0.55`, compared with `>=`) of the inverse-variance weight. The Guide's
footnote names two candidate thresholds — ">65% weight or ≥55% weight=possibly
dominating" — and pmatools defaults to the conservative one; pass `0.65` for
the stricter reading.

```
Is evidence dominated by high risk of bias studies?*   (w_high >= 0.55)
├── yes → use results from all studies and rate down          (serious, −1)
└── no  → appreciable evidence exists from low risk of bias studies†
          Are there substantial differences in estimate of effect
          between high and low risk of bias studies?
            ├── yes → use only low risk of bias studies and do not rate down
            └── no  → use results from all studies and do not rate down
```

**Dominated evidence is always rated down one level** — whatever the two
estimates do, and without consulting `small_values`. The Core GRADE Guide
removed the "check direction of bias" node that Core GRADE 4 Fig 2 had; it now
sits in the Guide's Appendix 11, "Beyond Core GRADE". pmatools 0.5.x
implemented that node with five zone rules, which are still available on
request (`rob_direction_check = TRUE`, below).

The non-dominated branch **never rates the domain down**. When it lands on
"use only low risk of bias studies", `grade_meta()` refits the meta-analysis on
the low-RoB subset (`rob_refit = TRUE`, the default), so every other domain,
the rating target and the SoF table use the restricted estimate. The original
analysis stays available as `$meta_full`; `$rob_analysis_set` and `$rob_refit`
record what happened, and `sof_table()` footnotes the restriction.

After a refit the `results.txt` of an exported bundle **names the analysis set
in its heading** (v0.5.1) — `[ Meta-analysis summary - low risk of bias studies
only (3 of 4 studies; rated below) ]`, or `- all studies (4 studies; NOT the
analysis rated below)` when the caller handed `export_bundle()` the
all-studies object. In that second case the rated analysis is printed below as
a separate block, so the file always contains the analysis the certainty rating
was actually made on. Without a refit the heading is unchanged.

**"Substantial differences" — pmatools' numeric reading.** The Guide answers
the question qualitatively (differing clinical decisions on the low vs high
risk of bias studies, or point estimates on different sides of and far from
the decision threshold). pmatools compares the pooled effect from all studies
(`TE_all`) with the inverse-variance pooled effect of the low-RoB studies
(`TE_low`), each placed in one of three zones defined by the Threshold on the
analysis scale:

- `above`   : TE > +Threshold
- `trivial` : −Threshold ≤ TE ≤ +Threshold
- `below`   : TE < −Threshold

and counts a **shift** when the zones differ, or when both sit in the same
non-trivial zone and the relative change `(|TE_all| − |TE_low|) / |TE_low|`
exceeds `rob_inflation_threshold` (default 20%) **in either direction**. Since
0.12.0 a shift is **substantially different only when the test for subgroup
differences** (high vs low risk of bias, the same test the forest prints, from
{meta}'s `update(subgroup = )`) **has p < `rob_subgroup_alpha`** (default
0.05): a shift the test cannot tell from chance keeps all studies. Two
trivial-zone estimates are never substantially different: they lead to the
same decision. A comparison or test that cannot be made takes the "no" edge.
The domain notes say the numbers are pmatools', on both leaves, and quote Q,
df and p.

**Answering the nodes yourself (0.12.0).** `rob_dominated = TRUE/FALSE` and
`rob_substantial_difference = TRUE/FALSE` replace the computed answers, with a
required `rob_flowchart_rationale`; the computed answer is still recorded
beside yours. After a refit, `$rob_sensitivity` holds the all-studies result,
which every Summary of Findings table footnotes as "Sensitivity analysis
including high risk of bias studies".

```r
grade_meta(m,
  rob                     = rob_vec,        # character vector, length k
  threshold               = 1.20,           # Threshold on natural scale
  threshold_scale         = "ratio",        # OR/RR/HR/RoM: ratio; MD/SMD: te_scale
  small_values            = "undesirable",  # large OR = good (eg, response)
  rob_inflation_threshold = 0.20,           # a shift past 20% ...
  rob_subgroup_alpha      = 0.05)           # ... and a subgroup test p < 0.05
```

**Threshold placeholder: `suggest_threshold()`.** Returns a value to pre-fill an
input field with. **These are pmatools placeholders, not Core GRADE numbers** —
each one now says which it is, in a `source` field:

| `sm` | Value | `source` |
|---|---|---|
| OR / RR / HR | **ARD 0.05** (50 per 1,000), with the ratio value (1.25 / 1.20 / 1.20) demoted to `$threshold_ratio` | `package_convention` |
| ARD | 0.05 | `package_convention` |
| RoM | 1.10 | `package_convention` |
| MD | 0.20 × pooled SD | `package_convention` |
| SMD | 0.20 | `core_grade_6` |

```r
suggest_threshold(ma)              # binary outcome
#> $threshold_user   0.05
#> $threshold_scale  "ard"
#> $source           "package_convention"
#> $threshold_absolute  list(0.05, "ard", "package_convention")
#> $threshold_ratio     list(1.25, "ratio", "package_convention")
```

**Why the absolute candidate leads (v0.5).** Core GRADE 1, 6 and 7 contain
**no ratio-scale MID at all**; every binary MID they discuss is absolute. Core
GRADE 7's worked list is "MIDs associated with mortality of 1%, stroke of 2%,
myocardial infarction of 3%, and serious gastrointestinal bleeding of 5%". A
ratio-scale default is an extrapolation on our part. (`threshold_scale = "auto"`
in `grade_meta()` is unchanged by this — only the suggestion helper and the
entry-gate message reordered.)

**Why you should replace whatever it gives you.** Three reasons, all from the
source:

- **The MID belongs to the outcome, not to the effect measure.** Those Core
  GRADE 7 numbers "reflect the gradient of importance across these outcomes"
  (mortality five times as important as bleeding). One default shared across
  every outcome erases exactly that gradient.
- **Core GRADE 7 works in the opposite order.** Look at the CI first, and pin
  down a MID only where the verdict turns on it: "whether the MID for mortality
  is 2%, 1%, or less than 1%, the CI does not cross the MID threshold ... one
  need not specify a single particular value". Starting from a pre-filled
  number inverts that.
- **Even the one sourced value is hedged.** Core GRADE 6 does cite "an SMD of
  0.2 ... for a small and important effect", then immediately adds that
  "clinicians may be appropriately sceptical of this threshold, which is
  limited by large variability in the methods investigators use to calculate
  the SMD".

**`small_values` parameter** (consistent with `netmetaviz`). **Required since
0.5.1** — a call without it aborts before any domain is assessed:

| Value | Meaning | Example |
|-------|---------|---------|
| `"undesirable"` | Small values are bad; large = good | Response rate, remission |
| `"desirable"` | Small values are good | Mortality, symptom severity |

There is no third value and no escape hatch. Up to 0.5.0 the argument was
optional and two domains guessed in its absence: risk of bias fell back to
"further from the null" (`|TE_all| > |TE_low|`) and then *warned that the
assumption had determined the downgrade*, and the optimal information size used
Core GRADE 2's relative risk **reduction** as written, which powers the OIS
against the wrong tail for an outcome whose events are the desirable thing.
`require_threshold = FALSE` exists because rating without a MID is a legitimate
choice; rating without a direction is not one, because every outcome has a
direction.


**Dominance gate: deprecation retracted.** `rob_dominant_threshold` was
deprecated in v0.3.1 ("accepted but ignored"), on the reasoning that the
zone-and-magnitude comparison subsumed it. That decision was **retracted** in
v0.5.0: the gate is the first decision node of the figure, and the two
branches beneath it are not interchangeable — one rates down, the other only
chooses the analysis set. The default `0.55` is one of the two thresholds the
footnote names (the earlier `0.60` matched neither). (The CI-overlap and
CI-significance branches removed in v0.3.1 stay removed.)

**Legacy: the 0.5.x direction-of-bias check (`rob_direction_check = TRUE`).**
Beyond Core GRADE (Guide Appendix 11), retained so that a 0.5.x analysis can
be reproduced exactly; every judgment it produces says so in its notes, and
the Shiny app offers it only through its 0.5.x rule set (below). It replaces both readings above with a single
MECE 3×3 zone table, read as the downgrade on the dominated branch and as the
leaf on the other:

| zone(TE_all) → / zone(TE_low) ↓ | **above** | **trivial** | **below** |
|---|---|---|---|
| **above**    | rule 2 / 3 | rule 4    | **rule 5** |
| **trivial**  | rule 4    | rule 1    | rule 4    |
| **below**    | **rule 5** | rule 4    | rule 2 / 3 |

```
Rule 1: same trivial zone                                         → no
Rule 2: same non-trivial zone, inflation ≤ 20%                    → no
Rule 3: same non-trivial zone, bias-favouring inflation > 20%     → serious (−1)
Rule 4: zone differs without sign flip                            → serious (−1)
Rule 5: zone differs with sign flip (above ↔ below)               → very_serious (−2)
        …with no Threshold supplied                               → serious (−1)
```

The inflation is evaluated only when it runs in the bias-favouring direction
(per `small_values`), so a deflation never triggers a downgrade — and, on the
non-dominated branch, reads as "similar", which the Guide's undirected node
does not say. Rule 5's two-level downgrade has no counterpart in Core GRADE.
On the dominated branch the figure lights only the dominance node and its
"yes" edge, because the check has no box on the Guide's figure; the rule
number is recorded on the `fig2_branch` fact.

```r
grade_meta(m, rob = rob_vec, small_values = "undesirable",
           threshold = 1.20, threshold_scale = "ratio",
           rob_direction_check = TRUE)   # reproduces pmatools 0.5.x
```

**The whole 0.5.x rule set (`rule_set = "core_grade_bmj_2025"`, v0.8.0).**
To re-run a review rated with 0.5.x, pass the rule set rather than the
individual flags. It defaults `rob_direction_check` to `TRUE` and
`rob_some_concerns` to `"high"` (explicit values still win) and skips
publication bias Q0 ("Did the studies show an important effect?"), which
Core GRADE 4 Fig 5 does not have, so Q1–Q4 run as in 0.5.x. The flowcharts
stay the Guide's; `export_bundle()` writes the rule set into `analysis.R`. In
the Shiny app it is the *Rule set* dropdown on the Configuration tab.

```r
grade_meta(m, rob = rob_vec, small_values = "undesirable",
           threshold = 1.20, threshold_scale = "ratio",
           rule_set = "core_grade_bmj_2025")
```

**Study-level overrides.** A single study's classification can be corrected
without rebuilding the vector. Both arguments are named character vectors
keyed on `studlab`; a key that matches no study label is an error, and every
override needs a written rationale:

```r
grade_meta(m,
  rob                    = rob_vec,
  rob_overrides          = c("Smith 2020" = "high"),
  rob_override_rationale = c("Smith 2020" = "Unblinded outcome assessment"),
  ...)
```

**Cochrane RoB 2 judgments accepted directly** — no pre-mapping needed. RoB 2
has **three** levels, and these are its own words:

| Cochrane RoB 2 | Internal GRADE level |
|------------------|---------------------|
| `"Low risk of bias"` | `"not_serious"` |
| `"Some concerns"` | `"serious"` |
| `"High risk of bias"` | `"very_serious"` |

**ROBINS-I judgments** — for non-randomised studies — are accepted too. It has
four levels, and the top two fold together because Core GRADE describes no
three-level risk-of-bias downgrade:

| ROBINS-I | Internal GRADE level |
|------------------|---------------------|
| `"Low risk of bias"` | `"not_serious"` |
| `"Moderate risk of bias"` | `"serious"` |
| `"Serious risk of bias"` | `"very_serious"` |
| `"Critical risk of bias"` | `"very_serious"` |

Plain-English aliases (`"low"`, `"moderate"`, `"high"`) are also accepted, as
are pmatools' own older phrasings `"No concerns"` / `"Serious concerns"` /
`"Critical concerns"`. Those three were labelled "Cochrane RoB 2.0" here up to
v0.5.1 and are nobody's published vocabulary; they still work so that stored
extraction sheets keep loading.

```r
rob_map <- c(L = "Low risk of bias", S = "Some concerns",
             H = "High risk of bias", `*` = "Some concerns")
rob_vec <- unname(rob_map[df$rob_d])
grade_meta(m, rob = rob_vec, ...)   # works directly
```

**Manual override** (v0.4.0+: a scalar override requires `rob_rationale` —
Core GRADE transparency principle):
```r
grade_meta(m, rob = "not_serious", # bypass flowchart entirely
           rob_rationale = "RoB2 consensus: all domains low risk")
grade_meta(m, rob = "very_serious",   # force rate-down regardless of weights
           rob_rationale = "RoB2 consensus: high risk of bias in most domains")
```

**Visual companion: `plot_forest_rob()`.** Re-runs the meta-analysis with a
Risk-of-Bias subgroup (low / some / high / unknown) and draws a forest plot
with per-stratum pooled estimates next to the overall diamond — useful to see
whether high-RoB studies inflate the apparent effect. Accepts the same label
aliases as `grade_meta()` (`"L"/"S"/"H"`, the RoB 2 and ROBINS-I judgments,
..., matched case-insensitively); `NA` / `""` / `"?"` are kept as their own
"unknown" stratum, and any other unrecognized label is bucketed into "unknown"
**with a warning** (so a mistyped vocabulary can no longer collapse every trial
into a single meaningless stratum). `plot_forest_indirectness()` shares the
alias table, but indirectness is not risk of bias and has no RoB 2 of its own —
write `"low"` / `"some"` / `"high"` there.

```r
plot_forest_rob(ma, rob = rob_vec)   # rob_vec: character, length k
```

**The label vocabulary itself: `rob_strata()`.** The mapping from free-text
risk-of-bias judgments onto the four strata pmatools groups studies by is
exported, so a caller that stores or edits RoB judgments of its own (a
data-entry grid with a RoB dropdown, an import step reading someone else's
extraction sheet) can agree with `grade_meta()` about what a label means
instead of keeping a second copy of the alias table.

```r
rob_strata(c("L", "S", "H"))
#> [1] "low"  "some" "high"

# RoB 2's three judgments, verbatim.
rob_strata(c("Low risk of bias", "Some concerns", "High risk of bias"))
#> [1] "low"  "some" "high"

# ROBINS-I's four, verbatim; the top two share the "high" stratum.
rob_strata(c("Low risk of bias", "Moderate risk of bias",
             "Serious risk of bias", "Critical risk of bias"))
#> [1] "low"  "some" "high" "high"

# NA / "" / "?" / "unknown" become the "unknown" stratum quietly.
rob_strata(c("low", NA, "", "?"))
#> [1] "low"     "unknown" "unknown" "unknown"

# Anything unrecognised also becomes "unknown", but with a warning naming it.
rob_strata(c("low", "not sure yet"))
#> Warning: rob: unrecognized label(s) -> "unknown" stratum: not sure yet. ...

# `arg` names the caller's own argument in that warning.
rob_strata("not sure yet", arg = "my_app: rob column")
```

It returns exactly the strata `grade_meta()` and `plot_forest_rob()` will use.
It deliberately **warns rather than aborts** on an unrecognised label — it feeds
plots, and a plot with an "unknown" stratum is more useful than no plot; a
caller that needs a hard failure should check the result for `"unknown"` itself.

---

### 2. Inconsistency (BMJ Core GRADE 3, Fig 2 flowchart)

**Fully auto-detected when all flowchart parameters are `NULL` (default):**

```
AUTO Step 1: Is there important heterogeneity?
  surrogate: I² > 30%

  NO  → judgment = "not_serious" (do not rate down)

  YES → AUTO Step 2: where do the point estimates fall vs the chosen threshold?
          meta$TE is on null = 0 scale for all measures
          (log OR/RR/HR for relative; raw MD/SMD for absolute)
          three zones around ±threshold; largest single-zone share
            ≥ 80%                          → "majority_one_side"      → "not_serious"
          ≥ 20% of studies on each side    → "opposite_substantial"   → AUTO Step 3
          otherwise                        → "heterogeneous"          → "serious"

AUTO Step 3 (opposite_substantial only): is the split explained by a credible
          subgroup? (inconsistency_subgroup_explained)
          "yes"                → "not_serious", present the subgroups separately
          "no" / unanswered    → "very_serious"
```

**The numbers in that box are automation surrogates, not Core GRADE rules.**

| Value | Where it comes from |
|---|---|
| **I² > 30%** (Step 1) | The only number Core GRADE 3 puts on paper: "one will seldom see serious inconsistency with I² values <30%". *(v0.5: was 25% through v0.4.0, which had no source.)* |
| **80%** one-zone share | CINeMA (Nikolakopoulou 2020). Core GRADE 3 Fig 2 says only "Majority are on one side of threshold" and never quantifies it. |
| **20%** each-side share | A pmatools convention. Core GRADE 3's phrase is "substantial proportion", with no number attached. |

And Core GRADE 3 is emphatic that Step 1 is **not** a statistic at all:

> To address rating down for inconsistency, Core GRADE relies on the **visual
> inspection of forest plots** for the magnitude of differences in point
> estimates, the overlap of confidence intervals, and the relation of study
> estimates to the chosen threshold of the null effect or minimal important
> difference

and, about I² specifically:

> It is natural that review authors desire hard and fast rules for interpreting
> I². **The limitations of the statistic make such rules problematic.**

So the automated path is a stand-in for a judgment you are meant to make with
your eyes. Run `plot_forest(m)`, look at it, and pass the manual flowchart
arguments below if the picture and the I² disagree. Every auto-path domain note
says all of this.

**Judging a subgroup effect credible** is likewise not automatable.
`inconsistency_subgroup_explained = "yes"` should mean at least *moderate*
credibility on Core GRADE 3's three criteria — the P value from a test of
interaction, whether the comparison is within-study rather than between-study,
and whether a small number of direction-specifying a priori hypotheses was made
— assessed with **ICEMAN** (Schandelmaier S, et al. CMAJ. 2020). Note that
pmatools is more
permissive here than the source: passing `"yes"` lets the **pooled** estimate
through with no downgrade, whereas Core GRADE 3 says "a conclusion of moderate
or high credibility warrants the creation of separate PICO questions for each
subgroup, separate presentation of results for each subgroup, separate ratings
of certainty considering all five domains of rating down, and separate
conclusions". The faithful move is to split the analysis and rate each subgroup
in its own right (see `grade_meta_multi()`), not to keep reporting one pooled
number.

**The chosen threshold is shared with Imprecision (v0.5).** Core GRADE 3
Fig 2 node 2 reads "Evaluate point estimates of studies **in relation to
chosen threshold**", and its Fig 4 example shows the verdict reversing with
that choice. The zone classification therefore uses the same threshold the
rating target resolved for Imprecision: ±MID for an important-effect or
little-to-no-difference target, the null for a non-null-effect target. Before
v0.5 this domain received the raw MID even when Imprecision was rating
against the null.

**One branch rates down two levels, and it departs from the source (v0.5.1).**
Core GRADE 3: "A final issue is consideration of rating down twice for
inconsistency. Although this is a theoretical possibility, we have found
compelling reason to rate down twice for inconsistency sufficiently unusual
that it need not concern users of Core GRADE." v0.5.0 read that as a cap;
v0.5.1 does not. The opposite-sided branch fires only when a substantial share
of estimates sits above the chosen threshold, a substantial share sits below
it, and no credible subgroup explains the split — the direction of effect is
unresolved, and reporting that as Moderate certainty overstates it. Every other
path in this domain, and every risk-of-bias path, still stops at `serious`
(−1). See SPEC.md §5.2 for the full reasoning; the departure is restated in the
domain notes wherever the branch fires.

**Manual flowchart (for full BMJ Core GRADE 3 compliance):**

```r
grade_meta(m,
  inconsistency_ci_diff            = "yes",
  inconsistency_threshold_side     = "majority_one_side")
# → judgment = "not_serious"

grade_meta(m,
  inconsistency_ci_diff            = "yes",
  inconsistency_threshold_side     = "opposite_sides",
  inconsistency_subgroup_explained = "no")
# → judgment = "very_serious" (−2; see the departure above)
```

**Supplementary statistics** (always computed and noted, never the primary driver):
I², tau², Q p-value.

**Scalar override** (v0.4.0+: requires `inconsistency_rationale`):
```r
grade_meta(m, inconsistency = "very_serious",   # overrides flowchart entirely (−2)
           inconsistency_rationale = "Clinically divergent effects across settings")
```

---

### 3. Indirectness (manual — BMJ Core GRADE 5)

Cannot be automated — requires domain expertise.

**Considerations:**
- **Population:** Do trial populations match target patients (age, comorbidities, severity)?
- **Intervention:** Are the interventions the same as those used in practice (dose, delivery)?
- **Outcome:** Are surrogate outcomes used instead of patient-important outcomes?
- **Comparator:** Is the comparator representative of usual care?

```r
grade_meta(m, indirectness = "not_serious")          # scalar
grade_meta(m, indirectness = indirectness_vec)       # per-study vector
```

**Scope: this is PICO indirectness, not indirect comparison.** Core GRADE 5
Fig 1 splits indirectness in two — indirect comparisons (A vs B inferred from
A vs C and B vs C) and indirectness related to PICO issues — and marks only the
second with "Focus of this Core GRADE guidance". pmatools is pairwise-only, so
its scope matches: indirect comparison is a network meta-analysis concept and
is out of scope here.

**How much this domain matters depends on what you are writing.** Core GRADE 5:

> When researchers conduct systematic reviews independently from health
> technology assessments or guidelines, they can establish eligibility criteria
> that closely fit their target PICO and restrict their inclusion criteria
> accordingly. **As a result, indirectness is not often a major concern in such
> reviews.**

A standalone systematic review writes its own PICO and then only admits studies
that fit it, so indirectness is usually "no". Guideline panels and health
technology assessment teams are handed the question instead — they "must
therefore identify and summarise the current best evidence to address those
questions" — and routinely have to fall back on evidence that does not match.
If you are rating for a guideline or an HTA, expect this domain to do real work;
if you are rating your own review, a downgrade here often means the review's
eligibility criteria and the target PICO have drifted apart.

**Indirectness or inconsistency? The test is whether you have both sides.**
Core GRADE 5 draws the line cleanly. If evidence exists on *both* sides of the
variable — elderly *and* young, low dose *and* high dose, long *and* short
follow-up — you can test whether effects differ across it, and that is
**inconsistency**:

> If we have evidence from both elderly people and younger people, low dose and
> high dose, or long follow-up and short follow-up, we can test whether effects
> differ across these variables. We label such situations as potential
> inconsistency

If the evidence sits only on one side, there is nothing to test, and that is
**indirectness**:

> However, if Core GRADE users are interested in effects in elderly people but
> all or almost all evidence comes from younger people ... they lack the data to
> test whether effects differ across these variables.

Use one domain or the other for a given variable, never both — double-counting
the same concern is the commonest way to end up two levels lower than the
evidence deserves.

**Where you met the indirect evidence matters too.** Core GRADE 5 distinguishes
two search scenarios: "in the search for direct evidence (which typically does
not warrant rating down for indirectness)" versus "in the deliberate search for
indirect evidence (which typically warrants considering the issue of
indirectness)". Population differences turned up by an ordinary search — age,
ethnicity, comorbidity mix — usually do *not* justify a downgrade, because
"true subgroup effects related to such characteristics are uncommon". But the
paper names three exceptions that do, even on a direct search: **non-adherence
to interventions**, **surrogate rather than patient-important outcomes**, and
**problematic comparators**.

**Rating down two levels is mostly a surrogate-outcome move.** Core GRADE 5:
"Although one might consider rating down more than one level for indirectness
for any PICO element, this possibility is typically more salient for surrogate
outcomes", and "the decision to rate down one or two levels depends on one's
understanding of the likelihood that change in the patient important outcome
will follow change in the surrogate". A distant surrogate (calcium/phosphate
metabolism for fractures) warrants −2; a closer one (bone density for
fractures) warrants −1.

**Per-study input is aggregated by weight share, not worst case (v0.5).**
Indirectness is a judgment about the *body* of evidence, and Core GRADE 5
frames it that way: "if Core GRADE users are interested in effects in elderly
people but **all or almost all** evidence comes from younger people ... they
lack the data to test whether effects differ across these variables." A
worst-case fold rated the whole body of evidence down when one study out of
eighteen was indirect, which is the opposite of "all or almost all". A vector
or column name is now resolved as:

```
w_serious >= indirectness_dominant_threshold  → "very_serious"       (-2)
w_any     >= indirectness_dominant_threshold  → "serious"            (-1)
otherwise                                     → "not_serious"
```

where `w_serious` / `w_any` are the inverse-variance weight shares carried by
the `"very_serious"` studies and by the `"serious"` + `"very_serious"` studies (the
count share is used, and flagged, when weights are unavailable — that fallback
is a pmatools convention too, with no basis in the source).

**The `0.55` threshold has no basis in Core GRADE 5.** The paper speaks about
the body of evidence only qualitatively — its phrase is "**all or almost all**
evidence comes from ..." — and never turns that into a number, nor into a
per-study aggregation rule of any kind: the judgment it describes is made about
the body of evidence as a whole. `indirectness_dominant_threshold = 0.55` is a
pmatools convention, chosen to line up with `rob_dominant_threshold` (whose
value *is* sourced, from the Core GRADE Guide Fig 7-2 footnote). Every aggregated domain note says
so. If your reading of "all or almost all" is stricter, raise it.

The `indirectness_subdomains` table below keeps its worst-case fold —
subdomains are facets of one judgment, not units of evidence.

#### PICO subdomains: `indirectness_subdomains`, answered on Core GRADE Guide Fig 8-2

Core GRADE 5 asks the indirectness question **separately for each element of the
PICO**, and the living [Core GRADE Guide](https://core-grade.gitbook.io/org/08-8-rating-certainty-of-evidence-indirectness)
(chapter 8) turns that into a decision algorithm, its **Fig 8-2**. pmatools
implements it as a subdomain table: pass a data frame with the columns
`subdomain`, `target`, `evidence` and `judgment`, one row per PICO element, and
give each row the one answer code that encodes its route through the figure:

```r
ind_sub <- data.frame(
  subdomain = c("Population", "Intervention", "Comparison", "Outcome"),
  target    = c("Adults with major depressive disorder and comorbid insomnia",
                "Cognitive behavioural therapy for insomnia (CBT-I)",
                "Treatment as usual or attention control",
                "Depression response (>=50% reduction in severity)"),
  evidence  = c("17 RCTs, mostly recruited in sleep or psychiatry clinics.",
                "Therapist-delivered and digital CBT-I; both used in practice.",
                "Comparators ranged from waitlist to active attention control.",
                "Response derived from continuous scales at 8-12 weeks only."),
  judgment  = c("no_difference", "similar", "dissimilar", "similar_definition"),
  stringsAsFactors = FALSE
)

g_ind <- grade_meta(m_response,
                    study_design            = "RCT",
                    rob                     = rob_vec,
                    small_values            = "undesirable",
                    threshold_type          = "mid",
                    threshold               = 1.25,
                    threshold_scale         = "ratio",
                    indirectness_subdomains = ind_sub,   # `indirectness` left at NULL
                    ois_p0                  = 0.25, ois_p1 = 0.40,
                    outcome_name            = "Depression response")
```

**The answer codes** (one per row; the label picks the branch, case-insensitive,
and `"Comparator"` is accepted for `"Comparison"`):

| Branch | `judgment` | Fig 8-2 route | Levels down |
|---|---|---|---|
| Population / Intervention / Comparison | `"no_difference"` | no differences versus the target | 0 |
| | `"similar"` | differences, but biological or social factors sufficiently similar | 0 |
| | `"dissimilar"` | factors dissimilar | −1 |
| | `"very_dissimilar"` | factors very dissimilar | −2 |
| Outcome | `"similar_definition"` | not a surrogate; definition and time frames similar | 0 |
| | `"different_definition"` | not a surrogate; they differ | −1 |
| | `"surrogate_very_close"` | surrogate very close to the patient-important outcome — **needs a `rationale`** (below) | 0 |
| | `"surrogate_close"` | surrogate, close | −1 |
| | `"surrogate_far"` | surrogate, far | −2 |

An Outcome code on another row, or a Population / Intervention / Comparison code
on the Outcome row, aborts.

**A "very close" surrogate needs a written reason (v0.9.0).** Any row may carry
an optional `rationale` column; a row answered `"surrogate_very_close"` must, or
`grade_meta()` aborts. Core GRADE gives no worked example of a surrogate that
close — Fig 8-2 offers only its footnote that some surrogates always represent a
patient-important outcome — so not rating down rests on your reason, and pmatools
records it: the reason is quoted in the domain notes and shown in
`indirectness_table()`. Without one, answer `"surrogate_close"` (−1). This rule is
pmatools', stricter than the figure; the level itself is unchanged. The **domain judgment defaults to the worst case
across the four subdomains** — in the example above `dissimilar` for Comparison
drives the whole domain to `serious` (−1). The route every row took is recorded
as the `flow_path` fact (`domain_facts(g_ind, "Indirectness")`) and drawn in
`?grade_flowcharts`.

**The legacy scale still works.** Before Fig 8-2, pmatools asked "Is the evidence
sufficiently direct?" on its own 4-point scale — `yes` / `probably_yes` (0),
`probably_no` (−1), `no` (−2). Those answers are still accepted on any row with
the same levels, so existing scripts rate exactly as before. The scale is a
pmatools convention that appears nowhere in Core GRADE; on the Outcome row it
cannot say whether the outcome is a surrogate, so its Fig 8-2 route is left
undetermined and the domain notes say so.

> **Attribution.** The questions and answers are the Core GRADE Guide's Fig 8-2.
> The table, the legacy scale and the **worst-case fold** are pmatools': Fig 8-2
> draws four parallel branches and does not say how they combine.
>
> **Core GRADE 5 also weighs the four elements unequally, and the fold does
> not.** Table 2, "Likelihood of rating down":
>
> | PICO element | Likelihood of rating down (Core GRADE 5 Table 2) |
> |---|---|
> | Population | "Low likelihood because relative effects are typically similar across populations" |
> | Intervention | "Intermediate likelihood depending on underlying biology and on magnitude of issues such as non-adherence and frequency of switching" |
> | Comparison | "Substantial likelihood in trials of new agents when an effective treatment already exists, particularly more than one effective treatment" |
> | Outcome | "High likelihood because of frequent disappointing results in randomised controlled trials examining patient important outcomes" |
>
> The worst-case fold is symmetric, so a dissimilar population weighs exactly as
> much as a close surrogate. In the example above, a dissimilar **Comparison**
> carries the domain — which is a plausible reading of Table 2 — but the same
> answer on Population would be harder to defend. Read the table before
> accepting the default, and override with `indirectness` +
> `indirectness_rationale` where the gradient matters.

The normalized table comes back on the object as `$indirectness_subdomains`;
`$domain_assessments` keeps its one-row-per-domain schema, so nothing downstream
has to change.

**Overriding the worst case requires a rationale.** Leave `indirectness` at its
`NULL` default whenever the subdomain worst case should stand: once a subdomain
table is supplied, *any* non-`NULL` scalar `indirectness` is read as a manual
override and needs `indirectness_rationale`.

```r
# Aborts: "Overriding the Indirectness judgment requires indirectness_rationale ..."
grade_meta(m_response, indirectness_subdomains = ind_sub, indirectness = "not_serious",
           threshold = 1.25, threshold_scale = "ratio")

# Correct form of the override
grade_meta(m_response, indirectness_subdomains = ind_sub,
           indirectness           = "not_serious",
           indirectness_rationale = "Panel judged the waitlist comparator acceptable",
           threshold = 1.25, threshold_scale = "ratio")
```

#### `indirectness_table()` — PICO subdomain judgment table

```r
indirectness_table(g_ind)                       # flextable, renders in the RStudio Viewer
flextable::save_as_docx(indirectness_table(g_ind), path = "indirectness.docx")
```

Renders `$indirectness_subdomains`: the target question, the evidence found, the
Fig 8-2 answer in words, three colour-graded leaf columns (do not rate down /
rate down once / rate down twice) with the leaf each answer reached ticked, and a
merged "Judgment across subdomains" row carrying the overall judgment. It aborts
(with a message telling you how to record subdomains) when the object has none.
`export_bundle()` writes it as `indirectness_table.docx` for every outcome that
recorded subdomains.

**This is a pmatools table, not a Core GRADE 5 publication table.** The article
body carries exactly two tables — Table 1 (an adaptation of a summary of
findings table) and Table 2 ("Summary of indirectness issues": PICO element /
Reason for rating down / Examples / Likelihood of rating down) — and neither has
this shape. The layout implements Core GRADE 5's per-PICO reasoning with the
Core GRADE Guide's Fig 8-2 answers; the table itself, the worst-case fold and
the legacy 4-point scale are ours. (The online
supplementary appendices have not been checked.) That attribution is stated here
and in `?indirectness_table`, and no longer in the rendered footer — it describes
the tool rather than the evidence, and rode along on every exported copy of the
table. The footer carries the Table 2 likelihood gradient, the mark key, the
rate-down rule and the worst-case default: what a reader needs in order to read
the table in front of them.

---

### 4. Imprecision (auto — BMJ Core GRADE 2, Fig 4)

**Algorithm (Core GRADE 2 Fig 4):**

```
Does the CI cross the chosen threshold?
  (the target of the rating decides which threshold — see §0 above)

Yes -> rate down one level                                        (−1)
       rate down two levels when the CI crosses BOTH ±MID          (−2)
       (important benefit and important harm)
       -> sample size is NOT considered on this path

No  -> effect moderate       -> do not rate down                   (0)
                                (the OIS is not consulted at all)
    -> effect implausibly large -> OIS approach:
         Continuous: N >= OIS (or 800)  -> do not rate down        (0)
                     N <  OIS           -> rate down one level    (−1)
                     N <  30% of OIS    -> rate down two levels   (−2)
         Binary:     RR CI ratio >= 3 or OR CI ratio >= 2.5
                                        -> rate down two levels   (−2)
                     otherwise, calculate OIS:
                       N >= OIS         -> do not rate down        (0)
                       N <  OIS         -> rate down one level    (−1)
```

**Since 0.11.0 the binary CI-ratio rule stands in for the OIS only when the
OIS cannot be calculated** (`ci_ratio_shortcut = "when_ois_unavailable"`,
the default; GRADE guidance 34 §4.2 derives the rule as a way of not having to
calculate the OIS). When pmatools can calculate it, the OIS decides, and the
CI ratio is reported for information. An OR fit's ratio is read from an RR
refit of the same analysis and compared with 3 (`ci_ratio_scale = "rr"`).
`ci_ratio_shortcut = "always", ci_ratio_scale = "fitted"` restores the earlier
behaviour, and `rule_set = "core_grade_bmj_2025"` uses it by default.

Whether an effect is "implausibly large" is a judgment in Core GRADE 2, and
the reviewer can make it in place of the magnitude rule:

```r
grade_meta(m, small_values = "desirable", threshold = 1.25,
           large_effect = "plausible",
           large_effect_rationale = "Consistent dose-response; mechanism well established.")
```

`large_effect = "implausible"` enters the OIS approach even for a moderate
effect. Either needs `large_effect_rationale`, which the notes quote.
`ois_rrr = "threshold"` powers the binary OIS against the imprecision
threshold instead of a fixed 20% relative risk reduction.

**The two-level branch applies on the null-threshold path too (v0.5).**
Core GRADE 2: "The two considerations also apply to imprecision judgments when
Core GRADE users choose the null as the threshold of interest. For example,
consider a situation in which users rate their certainty in a benefit
(threshold the null) but the CI also includes clearly important harm. The
finding that the CI is consistent with both benefit and important harm
motivates a plain language summary stating that the intervention 'may' result
in a benefit, and rating down two levels for imprecision." So whenever a MID is
available, the ±MID span is evaluated even when the −1/−0 decision is made
against the null. Without a MID the two-level check is undecidable and the
judgment stops at −1.

**OIS is compared in participants (v0.5).** Fig 4 caption: "N=number of
participants; OIS=optimal information size". The auto-computed binary OIS is a
target sample size compared against `sum(n.e) + sum(n.c)`, not a target event
count; the implied event count is still reported in the notes. Supplying
`ois_events` explicitly keeps the event-based comparison.

"Implausibly large" follows the paper's binary wording (relative risk
reduction > 40% certainly, > 30% possibly). Core GRADE 2 does not define it
for continuous outcomes; pmatools uses Cohen's convention (standardized
effect >= 0.8) there and says so in the domain notes. The CI ratio is the
upper CI bound divided by the lower bound on the ratio scale (Fig 4 caption).
The domain notes always record which Fig 4 path produced the judgment.

**OIS specification options:**

```r
# Option 1: provide target event count directly (binary; event-based comparison)
grade_meta(m, ois_events = 400)

# Option 2: provide target total N directly
grade_meta(m, ois_n = 300)

# Option 3: auto-calculate from event rates (binary)
# Formula: n_arm = (z_α/2 + z_β)² × [p0(1−p0) + p1(1−p1)] / (p0−p1)²
grade_meta(m, ois_p0 = 0.25, ois_p1 = 0.40, ois_alpha = 0.05, ois_beta = 0.20)

# Option 3b (default, binary): p1 comes from a modest relative risk reduction.
# Core GRADE 2: "the control group event rate (chosen from the context), and a
# modest relative risk reduction, typically 20% or 25%". p0 defaults to the
# pooled control-arm rate; the MID is NOT used for binary OIS.
grade_meta(m, ois_rrr = 0.25)          # ois_p1 = ois_p0 × (1 − 0.25)

# Option 4: auto-calculate from Threshold/SD (continuous — the MID is used here)
# Formula: n_arm = 2 × (z_α/2 + z_β)² × σ² / δ²
grade_meta(m, ois_delta = 3, ois_sd = 7)
```

---

### 5. Publication Bias (Core GRADE Guide Fig 9-1, formerly Core GRADE 4 Fig 5)

```
Q0: Did the studies show an important effect?            (new in v0.6.0)
  computed: |pooled TE| beyond the rating-target threshold, either side
  pubias_important_effect = "no"  → judgment = "not_serious" (stop; needs pubias_rationale)
  pubias_important_effect = "yes" → continue (no rationale needed)

Q1: Are most or all studies small AND industry-sponsored?
  pubias_small_industry = "yes"        → judgment = "serious" (-1; stop)
  pubias_small_industry = "no" / NULL  → continue

[After Q1] pmatools convenience input (NOT a node of Fig 9-1):
  pubias_registry_complete = "yes"
    → judgment = "not_serious" (stop; the user asserts complete pre-registration coverage)

Q2: Is statistical analysis feasible (k ≥ 10)?
  YES → Q3
  NO  → Q4

Q3 (k ≥ 10): Visual asymmetry and/or statistical significance (Egger's test)
  pubias_funnel_asymmetry = NULL  → run Egger's test automatically
    Egger p < 0.05           → judgment = "serious"  (-1)
    Egger p ≥ 0.05           → judgment = "not_serious"
  pubias_funnel_asymmetry = "yes"  → judgment = "serious" (-1; visual override)
  pubias_funnel_asymmetry = "no"   → judgment = "not_serious"    (visual override)

Q4 (k < 10): Documentation of unpublished studies
  pubias_unpublished = "yes"        → judgment = "serious" (-1)
  pubias_unpublished = "no" / NULL  → judgment = "not_serious" (NULL: assumed "no" with warning)
```

**Q0 — "Did the studies show an important effect?" (v0.6.0, breaking).** The
Core GRADE Guide adds this node in front of Q1: an effect that is not important
gives publication bias nothing to exaggerate. pmatools answers it from the
pooled estimate — **yes** when it lies beyond the rating target's threshold on
either side of the null, **no** otherwise — so an outcome whose estimate sits
inside the threshold is no longer rated down here, whatever Egger's test says.
With a null threshold (`threshold_type = "null"`) any non-null estimate is
yes, and the note says the node then effectively always answers yes; an
unavailable estimate is assumed yes. `pubias_important_effect = "yes"` /
`"no"` overrides it, and `"no"` needs `pubias_rationale`. The notes prefix
the node `Q0:` so the `Q1:`–`Q4:` lines stay comparable with 0.5.x.

**Registry rule-out is evaluated after Q1 (v0.5).** Core GRADE 4 Fig 5 had
exactly four decision nodes and no structural rule-out; its only registry node
is Q4. Evaluating `pubias_registry_complete` first, as pmatools did up to
v0.4.0, let a body of small industry-sponsored trials escape the Q1 downgrade.
The domain note now states that the rule-out is the user's assertion rather
than a figure node.

**No two-level publication-bias downgrade, and no p-value in the source
(v0.5).** The `p < 0.01 → serious (-2)` tier is gone. The asymmetry node
asks about visual asymmetry "and/or statistical significance" and names no
threshold; the surviving `p < 0.05` cut-off is a pmatools
operational convention and is labelled as such in the domain notes.

```r
grade_meta(m,
  pubias_registry_complete = "no",   # default; "yes" if all trials pre-registered
  pubias_small_industry    = "no",
  pubias_funnel_asymmetry  = NULL,   # auto Egger (if k ≥ 10)
  pubias_unpublished       = NULL)   # assumed "no" (if k < 10)
```

**Visual inspection.** A contour-enhanced funnel plot is available as
`plot_funnel(g)` (or `plot_funnel(meta_obj)`). Reviewers who want to override
the auto Egger judgment from visual inspection can pass
`pubias_funnel_asymmetry = "yes"` or `"no"`.

**Trim-and-fill diagnostics.** Trim-and-fill no longer drives the certainty
judgment (the Egger asymmetry check supersedes the previous sign-flip escalation),
but the imputed studies and adjusted random-effects summary are still
informative. They are available through `plot_trimfill_forest(g)` for display
in the Reporting bias tab of the Shiny app in `shiny/`, which as of 0.5.1 also
prints whether the original pooled effect sits more than 20% further than the
adjusted one in the direction that favours the intervention — the same question
the risk-of-bias check asks of the low-RoB subset. That line is material for the
funnel-asymmetry judgment and rates nothing on its own.

**Available vs missing results: `plot_forest_pubias_subgroup()`.** Draws the
RoB-ME-style two-subgroup forest (Page et al., BMJ 2023): "Available results"
with the usual estimates and their effect [95% CI] numbers, one pooled diamond
with the analysis' own pooled estimate, CI and 95% prediction interval (its
Hartung-Knapp / REML / prediction settings are carried over; `prediction =
FALSE` hides the interval) and its heterogeneity line, stacked over "Missing
results" — registry/protocol entries supplied via `missing_df` (columns
`studlab`, `n`, `results_known`) plus auto-detected studies whose effect
estimate is `NA` (e.g. all-zero events). Missing rows show their sample size in
the "N" column, a blank effect cell and their status string in a "Results
known" column (`show_results_known = FALSE` omits that column), and contribute
nothing to pooling. The drawn two-subgroup meta object is returned invisibly.
Reference-only diagnostic — it does not drive the certainty judgment.

```r
miss <- data.frame(
  studlab       = "Trial X",
  n             = 40L,
  results_known = "Measured but not reported (suspect P > 0.05)")
plot_forest_pubias_subgroup(ma, missing_df = miss)
```

---

## Overriding automatic judgments

Every domain can be overridden with a scalar judgment. Standard workflow: run `grade_meta()` with auto-computed values, inspect the output, then override where your clinical judgment differs.

```r
# Step 1: inspect auto results
g <- grade_meta(m,
  study_design  = "RCT",
  rob           = rob_vec,
  small_values  = "undesirable",
  ois_p0        = 0.25, ois_p1 = 0.40,
  outcome_name  = "Depression response")

print(g)   # inspect domain_assessments

# Step 2: override specific domains
g_override <- grade_meta(m,
  study_design  = "RCT",
  rob           = "some_concerns",  # override: single overall judgment (= -1)
  rob_rationale = "RoB2 consensus: some concerns from missing outcome data",
  inconsistency = "very_serious",   # override: clinical judgment → very serious
  inconsistency_rationale = "Clinically divergent effects across settings",
  indirectness  = "not_serious",
  outcome_name  = "Depression response (manual override)")
```

**Which domains to override and when:**

| Domain | When to override |
|--------|-----------------|
| `rob` scalar | When a single overall judgment is more appropriate than the weight-based flowchart |
| `inconsistency` scalar | When CI differences, clinical context, or subgroup findings warrant a different judgment |
| `indirectness` | Always manual |
| `inconsistency_ci_diff` / `threshold_side` | When you want to apply the full BMJ flowchart manually |
| `ois_events` / `ois_n` | When you have a literature-based OIS |
| `pubias_funnel_asymmetry` | When visual funnel inspection differs from Egger's result |

**The `domain_assessments` tibble tracks judgment source:**

```r
g$domain_assessments
# # A tibble: 5 × 5
#   domain           judgment    auto  downgrade notes
#   Risk of bias     not_serious FALSE         0 "Not dominated: 38% weight..."
#   Indirectness     not_serious FALSE         0 NA
#   Inconsistency    serious     TRUE         -1 "AUTO Step 1: I²=36% > 30%..."
#   Imprecision      not_serious TRUE          0 "CI does not cross null; OIS = 311..."
#   Publication bias not_serious TRUE          0 "Egger p = 0.93"
```

`auto = TRUE` = computed by `pmatools`; `auto = FALSE` = supplied by the user.

### `domain_facts()` — the numbers behind a judgment (v0.5.1)

`$domain_assessments$notes` is the authoritative **prose** record of why a
domain was rated the way it was. `domain_facts()` is its machine-readable
companion: the same numbers, as a tibble per domain with a stable machine `key`,
a human `label`, the pre-formatted display `value`, and the raw `numeric` when
the fact is scalar-numeric. Read the facts when you need to compute with the
numbers or branch on them; read `notes` when you need the reasoning.

```r
names(domain_facts(g))          # every domain that recorded something
#> [1] "Risk of bias"  "Inconsistency" "Imprecision"  "Publication bias"

domain_facts(g, "Imprecision")
#> # A tibble: 8 x 4
#>   key                 label                              value           numeric
#> 1 confidence_interval 95% confidence interval            OR [1.62, 3.34]  NA
#> 2 crosses_null        Crosses the null                   no               NA
#> 3 threshold_position  Position relative to the threshold beyond Thresho~  NA
#> 4 ois                 Optimal information size           observed 4762 ~   1.20
#> 5 ois_target_rate     OIS alternative event rate         0.2107 (an inc~   0.211
#> 6 fig4_path           Core GRADE 2 Fig 4 path            CI does not cr~  NA
#> 7 ois_used            OIS approach applied               yes              NA
#> 8 flow_path           Flowchart path                     pma-impre-node~  NA

# The raw numbers are there to compute with, and the keys to branch on.
f <- domain_facts(g, "Inconsistency")
f$numeric[f$key == "i2"]
#> [1] 36.11877

isTRUE(domain_facts(g, "Imprecision")$value[
  domain_facts(g, "Imprecision")$key == "ois_used"] == "yes")
#> [1] TRUE
```

Which facts each domain records:

| Domain | Keys |
|---|---|
| Risk of bias | `high_rob_studies`, `high_rob_weight_share`, `estimate_shift`, `fig2_branch` |
| Inconsistency | `i2`, `tau2`, `q_pvalue`, `zone_counts`, `zone_decision` |
| Imprecision | `confidence_interval`, `crosses_null`, `threshold_position`, `ois`, `ois_target_rate`, `fig4_path`, `ois_used` |
| Publication bias | `k`, `egger_p` where the test ran |
| Indirectness | none — `domain_facts(g, "Indirectness")` returns `NULL`, which is a valid domain name with nothing recorded, not an error. Core GRADE 5 grades it on a gradient rather than a branch, so there is no path to record |

Every flowcharted domain also records `flow_path`, the node ids of the route
its assessment took through the figure. It is machine-only: the renderers
filter it out before facts become prose, so it never appears in a footnote.

`domain` must match `$domain_assessments$domain` exactly (`"Risk of bias"`,
`"Indirectness"`, `"Inconsistency"`, `"Imprecision"`, `"Publication bias"`); a
name outside that set aborts with the valid ones listed. `domain = NULL`
(the default) returns the whole named list. The same facts are also what
`sof_table()`, `grade_table()` and `evidence_profile()` render as the numbered
per-domain footnotes on the certainty cell, so a reader sees *why* a rating fell
without opening the notes.

---

## Worked example: CBT-I for depression response

Full runnable code in [sample.R](sample.R). Sample data is bundled in `inst/extdata/cbti_depression.csv`.

### Study

**Furukawa Y, et al. J Affect Disord. 2024.**
*Cognitive behavioral therapy for insomnia to treat major depressive disorder with comorbid insomnia.*

- **Question:** Is CBT-I effective for achieving depression response in patients with MDD and comorbid insomnia?
- **Effect measure:** Odds Ratio (OR), random-effects, k = 17 RCTs

> **Note on sample data:** `cbti_depression.csv` holds the real data extracted for this review. Study names, sample sizes, and event counts are the values each trial actually reported. `Lopez2019` has `d_r = NA` because that trial did not report this outcome, which makes it a genuine missing-results case for the publication-bias / ROB-ME workflow.

### Certainty assessment code (Core GRADE series)

`df` below is the study-level table `sample.R` §1 builds from
`cbti_depression.csv` — one row per trial, with `study`, `event_e`, `n_e`,
`event_c`, `n_c` and `rob_d`. `metabin()` comes from `library(meta)`.

```r
m_response <- metabin(
  event.e = event_e, n.e = n_e,
  event.c = event_c, n.c = n_c,
  data = df, studlab = study,
  sm = "OR", method.tau = "REML",
  prediction = TRUE              # compute 95% prediction interval
)

rob_map <- c(L = "Low risk of bias", S = "Some concerns",
             H = "High risk of bias", `*` = "Some concerns")

g_response <- grade_meta(
  meta_obj               = m_response,
  study_design           = "RCT",
  rob                    = unname(rob_map[df$rob_d]),
  rob_dominant_threshold = 0.55,
  small_values           = "undesirable",  # large OR = more response = desirable
  indirectness           = "not_serious",
  ## Core GRADE 2 entry gate (v0.5): threshold_type defaults to "mid", so a
  ## minimal important difference is mandatory. suggest_threshold(m_response)
  ## returns the conventional OR 1.25 for a binary outcome.
  threshold_type         = "mid",
  threshold              = 1.25,
  threshold_scale        = "ratio",
  ## Inconsistency: auto-detected (or override manually)
  ## inconsistency_ci_diff        = "yes"
  ## inconsistency_threshold_side = "majority_one_side"
  outcome_type           = "relative",
  ois_p0                 = 0.25, ois_p1 = 0.40,
  pubias_small_industry  = "no",
  outcome_name           = "Depression response"
)
```

### Domain-by-domain rationale

| Domain | Judgment | Rationale | Source |
|--------|----------|-----------|--------|
| **Risk of Bias** | not_serious | High-RoB weight ≈ 38% < 60% → NOT dominated | auto flowchart |
| **Indirectness** | not_serious | Directly applicable PICO | manual |
| **Inconsistency** | serious | I² ≈ 36% > 30%; all 17 estimates favour CBT-I, but no single zone around ±MID holds ≥ 80% → magnitude genuinely heterogeneous | auto |
| **Imprecision** | not_serious | OR 2.33, CI [1.66, 3.26] lies entirely beyond the MID; OIS met (1,222 / 97 events) | auto |
| **Publication Bias** | not_serious | Egger p ≈ 0.93; k = 17 ≥ 10 | auto |

Rating target: **important effect** (Core GRADE 2 Fig 2), derived automatically
because \|point estimate\| exceeds the MID.

**Final certainty: Moderate ⊕⊕⊕○**
(High − 1 for inconsistency = Moderate)

---

## Output functions

### `sof_table()` — single-outcome Summary of Findings

Columns: **Outcome | k | N | Control rate | Exp. rate | Effect (95% CI) | Certainty**

```r
sof_table(g)                           # pastel palette, per 1,000
sof_table(g, palette = "classic")      # saturated colours
sof_table(g, per = 100)               # per 100 patients
sof_table(g, prediction = TRUE)        # add 95% PI to Effect column
flextable::save_as_docx(sof_table(g), path = "sof.docx")
```

#### Continuous outcomes: which summary to present

Core GRADE 6 ranks the three ways of presenting a continuous outcome, and the
most familiar one comes last:

> We suggest presenting the mean difference and interpreting these differences
> in relation to the MID (option 1), as well as the binary outcome approach
> (option 2).

> Although the SMD (option 3) remains the most used summary statistic, for the
> reasons we have noted, **it is often the least satisfactory.**

So: **run the meta-analysis in natural units (`sm = "MD"`) and set the MID in
those units whenever an instrument with a credible MID is available.** Reach for
the SMD only "when the outcome is reported using multiple scales and no
instrument measuring the construct has a credible MID available". If options 1
and 2 agree, Core GRADE 6 says "review authors may make strong inferences about
the apparent magnitude of effect"; if they disagree, "inferences about magnitude
must be weaker".

`convert_smd_to_or = TRUE` gives you *a* binary presentation, but **not Core
GRADE 6's option 2** — see the footnote caveat under
[`style = "bmj"`](#style--bmj--bmj-core-grade-summary-of-findings-layout-v05).

### `grade_table()` — multi-outcome SoF table

```r
grade_table(
  outcomes   = list("Depression response" = g1, "Insomnia remission" = g2),
  primary    = "Depression response",   # → "Primary outcome" (singular)
  palette    = "pastel",
  per        = 1000,
  prediction = FALSE
)
# primary = c("A", "B")   → "Primary outcomes" (plural)
```

#### Outcomes no included study reported (v0.5.1)

Core GRADE 6 asks the summary of findings table to cover **every**
patient-important outcome the review set out to address, including the ones the
evidence base turns out to be silent on. Every other row is derived from
`x$meta`, so such an outcome could not be expressed at all — there is no
meta-analysis to derive it from. `not_reported_outcome()` builds the row
directly:

```r
nr <- not_reported_outcome(
  "Quality of life",
  follow_up = "12 months",
  reason    = "Prespecified in the protocol; no included trial measured it."
)
print(nr)
#> -- Outcome not reported by any included study ------------
#>  Outcome  : Quality of life
#>  Follow-up: 12 months
#>  Reason   : Prespecified in the protocol; no included trial measured it.
#>  No included study reported this outcome; no certainty rating.
#> ----------------------------------------------------------

# It sits in the outcomes list next to the rated objects, in either style.
grade_table(list("Depression response" = g1,
                 "Insomnia remission"  = g2,
                 "Quality of life"     = nr),
            primary = "Depression response", style = "bmj")
```

`label` (default `"Not reported"`) is the text put in every value cell of the
row — participants, effect, both arm-level cells and Difference. The certainty
cell reads **`"Not rated"`**, and in the GRADEpro layout the five domain cells
read an en dash. Neither is left blank on purpose: a blank cell cannot be told
apart from a cell somebody forgot to fill in, which is the whole argument for
showing the row. A supplied `reason` becomes a numbered footnote on the row,
sharing the `[n]` register with the risk-of-bias analysis-set notes, and one
table-level footnote explains the `"Not reported"` vocabulary once per table.

Inside a multi-outcome session, `add_not_reported()` puts the same thing
straight into a `pmatools_set`:

```r
set <- add_not_reported(
  set, "Quality of life",
  follow_up = "12 months",
  reason    = "Prespecified; no included trial measured it.",
  after     = "Depression response"    # NULL appends; 0 puts it first
)
```

`after` takes an outcome name already in the set, a non-negative integer
position, or `NULL` (append). Adding a name the set already holds is an error —
an outcome is either rated or not reported, not both.

**Where it is and is not accepted.**

| Function | Behaviour |
|---|---|
| `grade_table()`, `grade_report()`, `export_bundle()` | accepted, in both `"gradepro"` and `"bmj"` styles |
| `reorder_outcomes()`, `set_primary()` | treated exactly like a rated outcome — both key off names only, so it can be moved or marked primary |
| `print()` / `summary()` on the set | listed with `<not reported>` in place of certainty, and no rating target or analysis set |
| `sof_table()`, `evidence_profile()` | **refused**, with a message saying where the outcome belongs instead |

The refusal is deliberate. `sof_table()` summarises one analysis and there is
none; and all five columns of an evidence profile are judgments about a body of
evidence, which is undefined here rather than "not serious". The class is
`pmatools_not_reported` and deliberately does **not** inherit `"pmatools"`, so
every `inherits(x, "pmatools")` guard elsewhere fails loudly instead of quietly
producing a table of blank cells.

In a `pmatools_set` bundle the outcome keeps its numbered `outcomes/NN_name/`
directory, holding a `results.txt` that says it was not reported, and the
generated `analysis.R` re-issues the `add_not_reported()` call.

The Shiny app builds these without R: Step 4's **+ Add next outcome** asks
whether the next outcome is one to analyse or one to record as not reported,
and the second route collects the same three fields.

### `grade_report()` — Appendix report (docx / html / pdf / md)

```r
## Interactive preview in RStudio Viewer (no file saved)
out <- grade_report(
  outcomes    = list("Depression response" = g1, "Insomnia remission" = g2),
  primary     = "Depression response",
  format      = "html",
  output_dir  = tempdir(),
  output_file = "GRADE_preview",
  per         = 1000,
  prediction  = TRUE
)
rstudioapi::viewer(out)

## Manuscript export
grade_report(
  outcomes    = list("Depression response" = g1, "Insomnia remission" = g2),
  primary     = "Depression response",
  palette     = "pastel",
  format      = c("docx", "md"),
  output_dir  = "outputs/",
  output_file = "GRADE_appendix"
)
```

The Word report mixes page orientations (v0.5.2): the title and the Summary of
Findings sit on a landscape A4 page, the domain-by-domain rationale on portrait
pages, and every table is narrowed to the text width when it would otherwise
run past the margin. The stand-alone table files in a bundle are landscape A4.

### `evidence_profile()` — single-outcome Evidence Profile (Core GRADE series)

Evidence Profile layout of the BMJ 2025 Core GRADE series for one outcome:
**Outcome | No of studies (N) | Design | Risk of bias | Inconsistency |
Indirectness | Imprecision | Other considerations | Certainty**, with numbered
footnotes for every rated-down domain.

```r
evidence_profile(g)
evidence_profile(g, palette = "classic",
                 other_text = "Strong plausible confounding",
                 other_downgrade = -1L)   # extra downgrade on top of domains
flextable::save_as_docx(evidence_profile(g), path = "evidence_profile.docx")
```

### `style = "bmj"` — BMJ Core GRADE Summary of Findings layout (v0.5)

`sof_table()` and `grade_table()` take a `style` argument. **The GRADEpro layout
is the default and is unchanged** — existing calls keep producing exactly the
table they produced in v0.4. `style = "bmj"` switches to the Summary of Findings
layout used in the BMJ Core GRADE series.

```r
sof_table(g_response, style = "bmj", follow_up = "8-12 weeks")

# continuous outcome: name the unit of the absolute difference
sof_table(g_severity, style = "bmj", follow_up = "12 weeks", unit = "PHQ-9 points")

grade_table(list("Depression response" = g1, "Insomnia remission" = g2),
            primary = "Depression response", style = "bmj")
```

The BMJ layout differs from GRADEpro in what each column carries:

| Column | Example content |
|---|---|
| Outcome and follow-up | `Depression response` / `8-12 weeks` |
| No of participants (No of studies and type) | `4762 (17 randomised controlled trials)` — the design is spelled out |
| Relative effect (95% CI) | `Odds ratio 2.33 (1.66 to 3.26)` — the measure is spelled out, not just "OR" |
| **Absolute effects (95% CI)** | A spanning block over three columns: *With control* `250 per 1000`, *With intervention* `437 per 1000 (356 to 521)`, and a new **Difference** column `187 more per 1000 (106 more to 271 more)`. `unit` labels the difference for continuous outcomes |
| Certainty of evidence (quality of evidence) | `Moderate` / `Due to serious inconsistency` — the domains that pulled it down |
| Plain language summary | `Treatment probably results in an important increase in depression response` (see below) |

**Plain language summaries** are the statements from **Core GRADE 6, Box 1**
("Writing standardised GRADE plain language summaries in summary of findings
tables"). Box 1 supersedes the earlier Core GRADE 2 Table 1 guidance — it
"summarises this guidance as well as additional guidance related to the null
and MID thresholds that are the focus of Core GRADE", and unlike Table 1 it
names the **direction** of the effect on the outcome rather than fixing the
wording to "benefit". Which statement is used therefore follows from **four**
inputs: the certainty level, `threshold_type`, the derived `rating_target`, and
the **sign of the pooled point estimate** (`increases` vs `reduces`). pmatools
does not paraphrase them. Objects created before the Core GRADE 2 entry gate
(no `$rating_target`) simply omit the column rather than guessing, and so does
any object whose pooled estimate gives no usable direction — Box 1 has no
direction-free wording.

**One adverb, not two.** Box 1's qualifier list prints two adverbs per
certainty level — "Moderate certainty: probably (likely) reduces, increases, or
has little to no effect"; "Low certainty: may (possibly) reduce, increase, or
have little to no effect". Emitted literally that gives a double-barrelled
table cell ("Treatment probably (likely) results in …"), and **no summary of
findings table in Core GRADE 6 is written that way**: Table 1 has "may decrease
mortality", Table 3 has "possibly increases", and Box 1's own MID example has
"probably has little to no important effect". The parenthesis is an editorial
"either word will do", so pmatools emits the **first word of each pair** —
`probably` for Moderate, `may` for Low. High and Very low carry no qualifier
and are unaffected. This is a pmatools choice rather than a quotation: the
verbatim Box 1 transcription is kept in the source of `R/plain_language.R`, and
each statement frame there is tagged with its provenance (quoted from Box 1 or
Table 3, composed from the qualifier list, or quoted minus the parenthesised
alternative).

**Two further families, for a margin question, and neither is GRADE wording**
(v0.5.1). An equivalence or a non-inferiority rating is a claim about a
*boundary*, not about a direction, so the increase / reduce / little axis above
misfires on it. `plain_language_frame = "equivalence"` / `"non_inferiority"`
selects a family keyed by the threshold **zone** instead — `within` (the CI has
not reached the margin), `crosses` (the margin lies inside the CI), `beyond` (the
CI lies wholly past it) — read off the rated object's `$threshold_zone`. Core
GRADE 6 Box 1 writes only its two columns — the null and the minimal important
difference — and states no claim about *a margin having been respected*, so
every cell of both families is tagged
`[pmatools; no Box 1 counterpart]` in the source: they borrow Box 1's grammar —
actor, one certainty adverb, predicate, outcome — and nothing else of it, and
**must not be cited as GRADE wording**. A missing or unrecognised zone omits the
column rather than guessing, the same rule the direction-free case follows.
`SPEC.md` §5.5c has all eighteen cells.

**Chinn's formula is not Core GRADE 6's option 2.** When
`convert_smd_to_or = TRUE` dichotomises a continuous outcome, the footnote says
which method was used, because the two are genuinely different:

| | Core GRADE 6 option 2 | `chinn_smd_to_or()` |
|---|---|---|
| Latent distribution | normal | logistic |
| Needs an MID? | yes, per instrument | no |
| Applied | per study, **before** pooling, then the proportions are pooled | to the **pooled** SMD, after pooling |

Core GRADE 6 states option 2 verbatim as: "assume a normal distribution of
results, they can calculate the proportion of people who experience an
improvement larger than the MID within each arm ... They can then pool these
proportions across studies." Option 2 is **not implemented** in pmatools; the
two approaches will not in general give the same numbers.

**Arm-level columns for continuous outcomes** (v0.5.2). Core GRADE 6 calls it
the preferred approach "to provide information about the outcome in the
comparison group ..., the intervention group ..., and the difference between the
two". A continuous analysis routinely pools endpoint scores with
change-from-baseline scores, and an average over both kinds of control arm is
not a value any patient has, so by default the two arm cells of a continuous
row are empty. For a **mean difference** you can fill them by marking each
study's scores in an optional `score_type` column (`"endpoint"` / `"change"`):

```r
dat$score_type <- c("endpoint", "endpoint", "change", "change", ...)  # per row
ma <- run_ma(ingest_data(dat), "continuous", sm = "MD")   # read automatically
sof_table(grade_meta(ma, ...), style = "bmj", unit = "points")
```

"With control" is then the pooled mean of the control arms of the endpoint
studies only (inverse-variance weights `n / SD²`), "With intervention" is that
value plus the pooled MD with the MD's 95% CI, and a footnote says so. In the
BMJ layout the MD appears once, in the Difference cell; the Effect cell, which
repeated it, is left empty. In the GRADEpro layout the arm headers read "With
control" / "With intervention", because the rate wording and the `per`
denominator would misdescribe a mean.

**Absolute effects on the responder path** (v0.6). When
`convert_smd_to_or = TRUE` fills the arm columns with responder proportions,
the two cells beside them follow onto the same scale. The Difference column
reports the absolute risk difference between the proportions — "472 more per
1000 (393 more to 536 more)", in the same wording as every other absolute
difference in the table — instead of the pooled estimate in SD units, which sat
in a column headed "Absolute effects" without being one and did not subtract to
the two numbers beside it. The Effect column gains a second line, "Derived risk
ratio 2.57 (2.31 to 2.79)". Both are **derived**, not fitted: they carry
Chinn's logistic latent-variable assumption and move with the assumed control
proportion, and the footnote says so and names the proportion.

**Both presentations in one row** (v0.6). Core GRADE 6 recommends showing the
effect and the responder proportion together. `keep_effect_scale = TRUE`
alongside `convert_smd_to_or = TRUE` does that in **one row** — no extra rows,
no extra columns: each arm cell holds the mean-scale value on its first line(s)
and the responder proportion on the last, the Difference cell holds the SMD
first and the per-1000 risk difference second, and the arm headers become the
measure-neutral "With control" / "With intervention". When the mean-scale half
cannot be computed honestly (an SMD with no usable reference SD, say), the row
degrades to the responder-only presentation and a footnote names the reason.
In a multi-outcome table the choice is read per row off `"pmatools_display"`.

**Per-domain rate-down footnotes** (v0.5.1) come from `domain_facts()`: the
domains that pulled the rating down carry a numbered marker on the certainty
cell — after the symbol in the GRADEpro layouts, and beside the domain name
inside the BMJ "Due to serious risk of bias [1] ..." sentence — so a reader sees
*why* a rating fell without opening `$domain_assessments$notes`. **"Not
reported" rows** (v0.5.1) are described under
[`grade_table()`](#outcomes-no-included-study-reported-v051).

**What this layout still does not produce**, of the things Core GRADE 6 asks
for: a warning to analyse risk differences directly when the outcome is rare
("event rates <2% and most problematic <1%"). See
[Limitations](#limitations-and-future-work).

When the rated analysis is a low-risk-of-bias refit, the table carries a
footnote saying so; `grade_table()` numbers the marker per row, so a table
mixing analysis sets says which rows were restricted.

`grade_report()` accepts the same `style` argument (`"gradepro"` by default).
**Both `export_bundle()` methods take `style` and default to `"bmj"`** (v0.5.1;
before that the single-outcome bundle had no such argument and always wrote the
GRADEpro layout). The bundle forwards it to `sof_table()` / `grade_table()` and
to the certainty appendix, and renders it into the generated `analysis.R`, so
re-running the script reproduces the layout that was exported. The BMJ layout's
`follow_up` and `unit` are arguments of the single-outcome bundle too, each
defaulting to the field of the same name on the rated object; on a
`pmatools_set` they are read off the rated objects and need no argument.

Both methods also take `sof_notes`, a character vector of extra footnote lines
appended to the exported table by `sof_add_notes()` and rendered into
`analysis.R`. Use it for annotations pmatools cannot derive — a rare-event
alert, a scope caveat, a registration number — instead of writing the .docx
outside the bundler.

---

## Multi-outcome workflow (v0.5)

Calling `grade_meta()` by hand once per outcome stops scaling after two or three
outcomes. Give the long-format data an **`outcome` column** and the whole
pipeline runs once per outcome:

```
ingest_data()        long data with an `outcome` column
      |
run_ma_multi()       splits on `outcome`, one run_ma() per outcome
      |              -> named list of meta objects
grade_meta_multi()   one grade_meta() per outcome (common + per-outcome args)
      |              -> pmatools_set
reorder_outcomes()   row order of the summary table = export directory numbering
set_primary()        primary / secondary grouping
      |
grade_table()        one summary table for the whole set
export_bundle()      ZIP with outcomes/NN_name/ sub-directories
```

`run_ma()` itself is unchanged and still **aborts** on data holding more than one
outcome — `run_ma_multi()` is the only supported way to batch.

### Worked example

Runs end to end on the bundled sample data (see also `sample.R`, section 9).
`data`, `ma_list` and `set` are the ones built in
[Several outcomes in one session](#several-outcomes-in-one-session-v05) above —
run that block first, then continue here.

```r
names(ma_list)
#> [1] "Depression response" "Insomnia remission"  "Depression severity"

## Order and grouping ------------------------------------------------------
set <- reorder_outcomes(set, c("Depression severity", "Depression response",
                               "Insomnia remission", "Quality of life"))
set <- set_primary(set, "Depression response")

## Outputs -----------------------------------------------------------------
grade_table(set, style = "bmj")     # rows follow set$order
grade_report(set, format = "docx", output_dir = "outputs")
export_bundle(set, output_dir = "outputs", bundle_name = "cbti_multi")
```

`run_ma_multi()` passes its extra arguments (`method.tau`, `incr`, …) straight
through to `run_ma()`, where they apply to every outcome alike.

`sm` and `outcome_type` may be a single value (applied to every outcome) or a
list named by outcome, which is what lets **binary and continuous outcomes
share one session** — `"Depression severity"` above is pooled as an SMD while
the other two are odds ratios:

```r
run_ma_multi(data,
             sm           = list("Depression response" = "OR",
                                 "Depression severity" = "SMD"),
             outcome_type = list("Depression response" = "binary",
                                 "Depression severity" = "continuous"))
```

### The `pmatools_set` class

`grade_meta_multi()` returns a `pmatools_set`:

| Field | Contents |
|---|---|
| `$outcomes` | named list of `pmatools` objects (a failed outcome is `NULL`) |
| `$order` | display order; every outcome exactly once |
| `$primary` | primary outcomes (possibly empty) |
| `$data` | the long-format data the set was built from |

`print()` / `summary()` list each outcome's certainty, rating target and
analysis set — a low-risk-of-bias refit is called out per outcome, and a set
mixing analysis sets says so. `grade_table()`, `grade_report()` and
`export_bundle()` all accept the set directly; the named-list API is unchanged.

`reorder_outcomes(set, order)` requires `order` to list every outcome exactly
once. `set_primary(set, primary)` sets the primary group; `NULL` clears it.
Both drive the summary-table row order **and** the numbering of the export
sub-directories.

**Failure semantics.** An outcome that fails to fit or rate is recorded as
`NULL` with a warning, so the rest of the batch completes. The one exception is
the Core GRADE 2 entry gate (`threshold_type = "mid"` without a MID): that abort
carries condition class `"pmatools_threshold_gate"` and is re-raised unchanged,
so a batch run cannot be used to get around the gate.

### Export layout

`export_bundle()` on a `pmatools_set` writes the hierarchical layout — set-level
files at the top, one directory per outcome below:

```
cbti_multi.zip
├── summary_of_findings.docx      rows in set$order
├── summary_of_findings.csv       the same table as plain text
├── evidence_profile.docx         one profile per outcome, one per page
├── analysis.R                    multi-outcome reproducibility script
├── data_long.csv                 every outcome
├── README.txt                    outcome order and per-outcome analysis sets
└── outcomes/
    ├── 01_depression_severity/
    │   ├── forest_plot.pdf                 the analysis actually rated
    │   ├── forest_plot_full.pdf            only after a low-RoB refit
    │   ├── forest_plot_rob.pdf             only when RoB labels are known
    │   ├── funnel_plot.pdf
    │   ├── funnel_trimfill.pdf
    │   ├── pubias_missing_forest.pdf
    │   ├── results.txt
    │   ├── data_long.csv                   this outcome only
    │   ├── evidence_profile.docx
    │   └── indirectness_table.docx         only when subdomains were recorded
    └── 02_depression_response/
        └── ...
```

Directory names carry the set order as a zero-padded numeric prefix, so
`reorder_outcomes()` renumbers them. A non-ASCII outcome name falls back to
`outcome_NN` so the ZIP stays portable. The bundled `analysis.R` re-issues the
`run_ma_multi()` / `grade_meta_multi()` / `reorder_outcomes()` / `set_primary()`
calls with the arguments actually used, and is syntax-checked before it is
written.

The **single-outcome** bundle (`export_bundle(ma, g, ...)`) still writes the
original flat layout; only a `pmatools_set` triggers the hierarchical one.

---

## Event rate columns (Control rate / Experimental rate)

For binary outcomes the SoF table shows:
- **Control rate**: the baseline (control-arm) event rate per `per` patients
- **Experimental (Exp.) rate**: derived from the baseline + pooled relative effect, with 95% CI

### Three ways to specify `baseline_risk`

| Value | Behaviour |
|-------|-----------|
| `0.25` (numeric 0–1) | Used directly |
| `"simple"` | Pooled control-arm proportion: Σ events_c / Σ n_c |
| `"metaprop"` | GLMM-pooled via `meta::metaprop()` (logit back-transform); falls back to `"simple"` if convergence fails |
| `NULL` (default) | Inherits `threshold_baseline` or `ois_p0` if either was supplied; otherwise auto-computes via `"simple"` for `metabin` objects |

```r
grade_meta(m, baseline_risk = 0.25, ...)          # explicit
grade_meta(m, baseline_risk = "simple", ...)       # simple pooled
grade_meta(m, baseline_risk = "metaprop", ...)     # GLMM meta-analysis
```

### One control-arm risk, three arguments (v0.5.1)

`grade_meta()` has three arguments that all name the control-arm event rate,
because three different calculations need it:

| Argument | What it does with the number |
|---|---|
| `threshold_baseline` | converts an absolute (ARD) threshold to the analysis scale |
| `ois_p0` | the control rate the Optimal Information Size is powered from |
| `baseline_risk` | the control rate the Summary of Findings table prints |

**Give it once, to whichever you think of first.** The other two inherit it:

```r
# All three of these pass 0.25 to all three uses.
grade_meta(m, threshold = 0.05, threshold_scale = "ard",
           threshold_baseline = 0.25, ...)
grade_meta(m, threshold = 0.05, threshold_scale = "ard", ois_p0 = 0.25, ...)
grade_meta(m, threshold = 0.05, threshold_scale = "ard", baseline_risk = 0.25, ...)
```

The rules, in order:

1. **An argument you supplied keeps its own value.** Always — an explicit value
   is never displaced by an inherited one.
2. An argument left `NULL` takes the first value supplied to any of the others,
   in the order `threshold_baseline`, `ois_p0`, `baseline_risk`.
3. An argument still `NULL` falls back to the pooled control event rate of the
   analysis being rated, exactly as before.

Rule 1 exists because the three can legitimately differ. A Summary of Findings
table is often drawn against a named risk group — a high-risk stratum, a
registry rate for the population a guideline addresses — while the OIS is
powered from the trials' own control arms:

```r
# One shared value for the threshold conversion and the OIS; a different,
# explicit one for the table.
grade_meta(m, threshold = 0.05, threshold_scale = "ard",
           threshold_baseline = 0.25,   # trials' control arms
           baseline_risk      = 0.40,   # the high-risk group the table is for
           ...)
```

Only a number in `(0, 1)` is inherited, and a *character* `baseline_risk`
(`"simple"` / `"metaprop"`) names a computation rather than a value, so it does
not donate — each use computes its own pooled default instead.

**Whichever one won says so.** `g$control_risk` records `donor`, `inherited`
and the number each of the three uses ended up with, and the same sentence is
appended to the Imprecision domain notes, so it reaches `summary()`, the
Evidence Profile and the exported bundle:

```r
g <- grade_meta(m, threshold = 0.05, threshold_scale = "ard", ois_p0 = 0.25, ...)
g$control_risk$note
#> Control-group risk 0.2500 supplied as `ois_p0`; `threshold_baseline` (the
#> absolute-threshold conversion) and `baseline_risk` (the Summary of Findings
#> baseline) inherited it (one value reaches all three; a value passed
#> explicitly is never displaced).
```

Collapsing the three onto a single `baseline_risk` is the eventual
destination, but it is a breaking rename of three public arguments and v0.5.1
already carries one breaking rename; see `SPEC.md` §4.5.4.

### Experimental rate formula

| Effect measure | Experimental rate (p1) |
|----------------|------------------------|
| RR, HR, IRR | `p0 × RE` |
| OR | `p0 × OR / (1 + p0 × (OR − 1))` |

Display: `X per 1,000 (Y; Z)` where Y; Z are the CI bounds.

### `per` parameter

```r
sof_table(g, per = 1000)   # default: per 1,000 patients
sof_table(g, per = 100)    # per 100 patients
```

---

## Prediction intervals

When the meta object is created with `prediction = TRUE`, the 95% prediction interval can be shown in the Effect column:

```r
m <- metabin(..., prediction = TRUE)   # compute PI
g <- grade_meta(m, ...)
sof_table(g, prediction = TRUE)        # show PI in Effect column
```

Output format in Effect column:
```
OR 2.30 (1.64; 3.23)
PI (0.71; 7.43)
```

---

## Rare-event meta-analysis

For binary outcomes with very low event rates, inverse-variance pooling with
continuity corrections is biased. `rare_event_diagnostics()` flags when the
rare-event flow should apply; `run_rare_ma()` fits a suite of rare-event
methods (per Efthimiou 2018, Evid Based Ment Health; Tsujimoto 2024, Res
Synth Methods) and reports them side by side for sensitivity analysis.

```r
# A second sample dataset ships for this flow: 10 trials, single-digit events.
d    <- ingest_data(system.file("extdata/rare_events_mock.csv", package = "pmatools"),
                    format = "long")
diag <- rare_event_diagnostics(d)    # $rare_flow, event rates, zero-cell counts

rare <- run_rare_ma(d, effect_scale = "OR")
rare$primary                         # primary result as a regular meta object
rare$method_table                    # all methods: estimate, CI, zero-cell handling
plot_rare_sensitivity_forest(rare)   # method-comparison forest

g <- grade_meta(rare$primary, ...)                 # certainty rating proceeds as usual
export_bundle(rare$primary, g, rare = rare, ...)   # adds rare-event diagnostics to ZIP
```

The default primary on the OR scale is `BB_CR` (beta-binomial with correlated
responses, via {mmeta}), falling back to `MH_no_cc` (Mantel-Haenszel without
continuity correction) when {mmeta} is unavailable or fails to converge.
Prespecify a different primary with `primary_method = "MH_no_cc"` (or any
other method id in `method_table`).

---

## Colour palettes

### pastel (default)

| Certainty | Background | Text |
|-----------|-----------|------|
| High | `#d7e8d3` | `#238b21` (green) |
| Moderate | `#cccce9` | `#01008b` (navy) |
| Low | `#f8edd7` | `#daa521` (amber) |
| Very Low | `#e8d0d0` | `#8b0000` (dark red) |

### classic

| Certainty | Background | Text |
|-----------|-----------|------|
| High | `#1e8449` | white |
| Moderate | `#2471a3` | white |
| Low | `#e67e22` | white |
| Very Low | `#c0392b` | white |

---

## Helpers for callers building on pmatools

A normal pmatools pipeline never needs these: they are steps the pipeline
already takes internally, exported so that a caller assembling its own view of
the same analysis — an interactive data editor, a custom results panel, a plot
annotation — agrees with pmatools instead of re-deriving the same thing and
drifting out of step. `rob_strata()` is the third one; it is documented with
[Risk of Bias](#1-risk-of-bias-5-rule-mece-zone-based-decision-aligned-with-bmj-core-grade-4)
because its subject is the RoB label vocabulary.

### `combine_arms()` — collapse multi-arm trials

Collapses every group of rows sharing a study unit (`studlab`, `outcome` when
that column is present, and `treat`) into a single row, following Cochrane
Handbook 6.5.2.10. This is the step that turns a multi-arm trial — two active
dose groups against one shared control — into the two-arm shape a pairwise
meta-analysis needs, without counting the shared arm twice or treating the dose
groups as independent studies.

```r
# A three-arm trial: two CBT-I doses against one shared control.
df <- data.frame(
  studlab = c("Trial 1", "Trial 1", "Trial 1", "Trial 2", "Trial 2"),
  treat   = c("experimental", "experimental", "control",
              "experimental", "control"),
  n       = c(30, 28, 60, 50, 50),
  event   = c(12, 10, 15, 20, 18),
  stringsAsFactors = FALSE
)
combine_arms(df)
#>   studlab        treat  n event
#> 1 Trial 1 experimental 58    22
#> 2 Trial 1      control 60    15
#> 3 Trial 2 experimental 50    20
#> 4 Trial 2      control 50    18

# Continuous outcomes pool the mean and SD instead of summing.
cont <- data.frame(
  studlab = c("Trial 1", "Trial 1", "Trial 1"),
  treat   = c("experimental", "experimental", "control"),
  n       = c(30, 28, 60),
  mean    = c(-5.2, -4.4, -1.1),
  sd      = c(6.0, 6.4, 5.8),
  stringsAsFactors = FALSE
)
combine_arms(cont)
```

Sample sizes and events are summed; means and SDs are pooled by the Handbook's
iterative pairing formula, which preserves the between-subgroup variance. Any
other column (`rob`, `indirectness`, `subgroup`, user-supplied extras) is a
per-study property, so the first row's value is carried over. When no study
unit is duplicated, the input is returned unchanged.

`ingest_data()` calls this on the way to canonical long format, so the normal
pipeline never has to. It is exported for callers that assemble their own long
data frame — notably a data editor that wants to show the user what the merged
rows will look like before the analysis runs.

### `format_effect()` — the Effect-column string

Renders the pooled estimate of a `meta` object exactly the way `sof_table()`,
`grade_table()` and `grade_report()` put it in their Effect column: the effect
measure, the point estimate and its 95% CI, back-transformed out of the log
scale for ratio measures.

```r
format_effect(ma, outcome_type = "relative")
#> [1] "OR 2.33 (1.62; 3.34)"

# TRUE appends the prediction interval on a second line, when the object has one.
cat(format_effect(ma, outcome_type = "relative", prediction = TRUE), "\n")
#> OR 2.33 (1.62; 3.34)
#> PrI (0.91; 5.97)
```

`outcome_type` is `"relative"` for ratio measures (RR, OR, HR, IRR), whose
estimate and CI are exponentiated before printing, or `"absolute"` for measures
already on their natural scale (MD, SMD, RD) — the same argument
`grade_meta()` takes. Which model is read follows the object: the
random-effects pool when `meta_obj$random` is `TRUE`, otherwise the
common-effect pool, falling back to the other model when the preferred one was
not fitted. An object with no usable pooled estimate gives `"NR"`.

Use it instead of re-deriving the string, which is where the two drift apart:
choosing the wrong model when only one of random/common was fitted, or
forgetting to exponentiate.

---

## API reference

### `grade_meta()`

> Abridged — [SPEC.md §4.5](SPEC.md) is authoritative for the full signature and
> `?grade_meta` for every argument.

```r
grade_meta(
  meta_obj,
  study_design  = "RCT",           # "RCT" | "obs"

  ## Entry gate and rating target (Core GRADE 2, v0.5)
  threshold_type    = "mid",       # "mid" (requires a threshold) | "null"
  threshold         = NULL,        # minimal important difference
  threshold_scale   = "auto",      # "auto" | "ratio" | "ard" | "te_scale"
                                   #   "auto" reads the scale off meta_obj$sm:
                                   #   ratio for OR/RR/HR/RoM, raw units for MD,
                                   #   standardized units for SMD
  threshold_baseline = NULL,       # baseline risk when threshold_scale = "ard";
                                   #   shared with ois_p0 / baseline_risk (v0.5.1)
  require_threshold = TRUE,        # FALSE restores the pre-0.5 MID-free behaviour
  rating_target     = NULL,        # manual override; needs rating_target_rationale
  rating_target_rationale = NULL,
  threshold_sides   = "both",      # "both" | "worse_only" (one-sided; v0.5.1)
  plain_language_frame = NULL,     # "equivalence" | "non_inferiority" (v0.5.1);
                                   #   presentation only, reaches no judgment

  ## Risk of Bias
  rob           = NULL,            # scalar | vector length k | column name | NULL
  rob_rationale          = NULL,   # required when `rob` is a scalar override
  rob_some_concerns      = "low",  # fold "some concerns" into "low" (default, v0.6.0) | "high"
  rob_overrides          = NULL,   # named chr, keyed on studlab
  rob_override_rationale = NULL,   # named chr, same keys
  rob_dominant_threshold = 0.55,   # weight share at/above which evidence is "dominated"
  rob_refit              = TRUE,   # refit on low-RoB studies when Fig 7-2 says so
  rob_inflation_threshold = 0.20,  # relative change that is "substantially different"
  rob_direction_check    = FALSE,  # TRUE: legacy 0.5.x direction check (beyond Core GRADE)
  small_values  = NULL,            # REQUIRED: "undesirable" | "desirable"

  ## Indirectness
  indirectness  = NULL,            # scalar | vector | column name; NULL = no concern
  indirectness_dominant_threshold = 0.55,  # weight share for vector/column aggregation
  indirectness_rationale  = NULL,  # required for a scalar override
  indirectness_subdomains = NULL,  # PICO data.frame (Core GRADE Guide Fig 8-2 answers)

  ## Inconsistency
  inconsistency = NULL,            # scalar override (skips flowchart)
  inconsistency_rationale          = NULL,  # required for a scalar override
  inconsistency_ci_diff            = NULL,  # "yes" | "no" | NULL (auto-detect)
  inconsistency_threshold_side     = NULL,  # "majority_one_side" | "opposite_sides"
  inconsistency_subgroup_explained = NULL,  # "yes" | "no"

  ## Imprecision
  imprecision   = NULL,            # scalar override (bypasses the Fig 4 flowchart)
  imprecision_rationale = NULL,    # required for a scalar override
  outcome_type  = NULL,            # "relative" (OR/RR/HR) | "absolute" (MD/SMD);
                                   # NULL follows the effect measure
  ois_events    = NULL,            # binary: target events (direct)
  ois_n         = NULL,            # continuous: target N (direct)
  ois_alpha     = 0.05,            # type I error
  ois_beta      = 0.20,            # type II error (1 − power)
  ois_p0        = NULL,            # control event rate (binary); shared (v0.5.1)
  ois_p1        = NULL,            # experimental event rate (binary); wins over ois_rrr
  ois_rrr       = 0.20,            # binary: modest RRR the OIS is powered for (Core GRADE 2)
  ois_delta     = NULL,            # Threshold (continuous)
  ois_sd        = NULL,            # pooled SD (MD), 1 (SMD), SD / mean (RoM)

  ## Event rate columns
  baseline_risk = NULL,            # numeric | "simple" | "metaprop" | NULL;
                                   #   shared (v0.5.1)

  ## Publication Bias
  pubias_important_effect = NULL,  # Q0 override "yes" | "no" (v0.6.0; "no" needs pubias_rationale)
  pubias_small_industry   = NULL,  # "yes" | "no"
  pubias_funnel_asymmetry = NULL,  # "yes" | "no" | NULL (auto Egger, k ≥ 10)
  pubias_unpublished      = NULL,  # "yes" | "no" | NULL (k < 10)
  pubias_registry_complete = NULL, # "yes": user-asserted rule-out, applied after Q1
  pubias_rationale         = NULL, # required for a scalar override

  ## Labels
  outcome_name  = NULL,            # outcome label for SoF table

  ## Rule set (v0.8.0)
  rule_set      = c("core_grade_guide", "core_grade_bmj_2025")  # 0.5.x rules
)
```

**Returns** an S3 object of class `pmatools`:

| Slot | Content |
|------|---------|
| `$domain_assessments` | tibble: domain, judgment, downgrade, auto, notes |
| `$certainty` | "High" / "Moderate" / "Low" / "Very Low" |
| `$certainty_score` | integer 1–4 |
| `$starting_quality` | starting certainty |
| `$study_design` | "RCT" or "obs" |
| `$outcome_name` | outcome label |
| `$outcome_type` | "relative" or "absolute" |
| `$baseline_risk` | resolved baseline risk (numeric or NULL) |
| `$control_risk` | how the one control-arm risk was shared: `donor`, `inherited`, `note`, and `used` per argument (v0.5.1) |
| `$meta` | the analysis every domain was assessed on — the **refitted** one after a low-RoB refit |
| `$meta_full` | the all-studies analysis (v0.5) |
| `$rob_analysis_set` | `"all"` or `"low_only"` (v0.5) |
| `$rob_refit` | whether the refit actually happened (v0.5) |
| `$rating_target` | `"important_effect"` / `"little_to_no_difference"` / `"non_null_effect"` (v0.5) |
| `$rating_target_note`, `$rating_target_auto`, `$threshold_type` | how the target was arrived at (v0.5) |
| `$threshold_sides` | `"both"` or `"worse_only"` — which sides of the threshold Imprecision tested (v0.5.1) |
| `$threshold_zone` | `"within"` / `"crosses"` / `"beyond"`, lifted from the Imprecision facts; `NULL` when no threshold zone applied (v0.5.1) |
| `$plain_language_frame` | `NULL`, `"equivalence"` or `"non_inferiority"` — which plain-language family the SoF sentence is drawn from (v0.5.1) |
| `$indirectness_subdomains` | normalized PICO subdomain table, when supplied (v0.5) |

### `sof_table(x, style, palette, per, prediction, follow_up, unit, ...)`

Generates a single-outcome flextable. `auto = TRUE` rows are computed by `pmatools`.
`style = "bmj"` switches to the BMJ Core GRADE layout; `follow_up` / `unit` feed it.

### `grade_table(outcomes, primary, style, palette, show_domains, per, prediction, follow_up, unit, ...)`

Generates a multi-outcome flextable with optional primary/secondary grouping.
`outcomes` is a named list of `pmatools` objects **or** a `pmatools_set`.

### `grade_report(outcomes, primary, palette, style, format, output_dir, output_file, title, show_domains, per, prediction, ...)`

Exports a full certainty appendix (Core GRADE series) in docx / html / pdf / md
format. `outcomes` accepts a `pmatools_set` too.

### Exported functions at a glance

All 33 exports of `NAMESPACE`, one line each. Details are in `?function_name`
and in [SPEC.md §4](SPEC.md).

| Function | What it does |
|---|---|
| `ingest_data()` | Read long or wide study data (file, data frame or clipboard), auto-detect the format, apply column-name mapping, return the canonical long tibble |
| `detect_column_roles()` | Report which column fills each of `ingest_data()`'s long-format roles, and by which alias — without ingesting anything |
| `combine_arms()` | Collapse the rows sharing a study unit into one, pooling multi-arm trials per Cochrane Handbook 6.5.2.10 (`ingest_data()` applies it automatically) |
| `run_ma()` | Fit one pairwise meta-analysis via `{meta}` (binary or continuous); aborts on data holding more than one outcome |
| `run_ma_multi()` | Split long data on its `outcome` column and run one `run_ma()` per outcome |
| `run_rare_ma()` | Fit a suite of rare-event methods side by side (beta-binomial is the default primary on the OR scale) |
| `rare_event_diagnostics()` | Report event rates, zero cells and whether the rare-event flow should be used |
| `grade_meta()` | Rate certainty for one outcome across the five Core GRADE domains; returns a `pmatools` object |
| `grade_meta_multi()` | Run `grade_meta()` per outcome from `common` + `per_outcome` arguments; returns a `pmatools_set` |
| `reorder_outcomes()` | Set the display order of a `pmatools_set` (table rows and export directory numbers) |
| `set_primary()` | Set (or clear) the primary outcomes of a `pmatools_set` |
| `not_reported_outcome()` | Build a `pmatools_not_reported` row for an outcome the review prespecified but no included study reported |
| `add_not_reported()` | Append such an outcome to a `pmatools_set`, at a chosen position in its order |
| `domain_facts()` | The structured numbers behind a domain judgment (`key` / `label` / `value` / `numeric`), the machine-readable companion to `$domain_assessments$notes` |
| `sof_table()` | Single-outcome Summary of Findings flextable (GRADEpro or BMJ style) |
| `grade_table()` | Multi-outcome Summary of Findings flextable, with primary/secondary grouping |
| `sof_add_notes()` | Append caller footnote lines to a SoF flextable, styled like its own footnotes |
| `evidence_profile()` | Single-outcome Evidence Profile flextable with per-domain footnotes |
| `indirectness_table()` | Per-PICO subdomain judgment table as a flextable (pmatools layout implementing Core GRADE 5's reasoning; not a Core GRADE 5 publication table) |
| `grade_report()` | Full certainty appendix in docx / html / pdf / md |
| `export_bundle()` | Reproducible ZIP: data, `analysis.R`, results, plots and tables (S3 generic; flat layout for one outcome, `outcomes/NN_name/` for a `pmatools_set`) |
| `plot_forest()` | Forest plot with automatic layout and log/linear axis selection |
| `plot_forest_rob()` | Forest plot stratified by risk-of-bias level |
| `plot_forest_indirectness()` | Forest plot stratified by indirectness level |
| `plot_forest_pubias_subgroup()` | Two-subgroup forest plot of studies with available vs missing results (reference diagnostic; does not drive the judgment) |
| `plot_trimfill_forest()` | Forest plot of the trim-and-fill imputed analysis |
| `plot_rare_sensitivity_forest()` | Method-comparison forest for a `run_rare_ma()` result |
| `plot_funnel()` | Contour-enhanced funnel plot, annotated with Egger's test when k ≥ 10 |
| `suggest_threshold()` | Placeholder MID for the effect measure in hand, with a `source` field saying whether it is a pmatools convention or a Core GRADE value (absolute candidate first for binary outcomes) |
| `chinn_smd_to_or()` | Chinn's conversion of an SMD (and its CI) to an odds ratio |
| `compute_pooled_sd()` | Sample-size-weighted pooled within-study SD across a `metacont` analysis, for deriving a continuous OIS or converting an MD threshold |
| `rob_strata()` | Normalise free-text risk-of-bias labels onto the four strata pmatools groups studies by (`low` / `some` / `high` / `unknown`) |
| `format_effect()` | Render a pooled estimate as the exact Effect-column string the SoF tables print |

---

## File structure

```
pmatools/
├── pmatools.Rproj             ← open in RStudio (gitignored)
├── .gitignore
├── DESCRIPTION
├── NAMESPACE
├── LICENSE                  ← CC BY 4.0
├── PLAN.md                  ← implementation status + roadmap
├── SPEC.md                  ← authoritative specification
├── NEWS.md                  ← per-release change list
├── README.md
├── sample.R                 ← worked example; run line-by-line in RStudio
├── R/
│   ├── grade_vocabulary.R      # judgment levels, aliases, certainty labels
│   ├── house_style.R           # certainty glyphs/colours, table font, citations
│   ├── domain_row.R            # make_domain_row(), override notes, facts
│   ├── meta_quantities.R       # control-arm risk + pooled SD off a meta object
│   ├── effect_scales.R         # Chinn, suggest_threshold(), scale conversion
│   ├── data_ingest.R           # long/wide ingestion, aliases, `outcome` column
│   ├── combine_arms.R          # multi-arm collapse (Cochrane Handbook 6.5.2.10)
│   ├── run_ma.R                # {meta} wrapper
│   ├── multi_outcome.R         # run_ma_multi / grade_meta_multi / pmatools_set
│   ├── rare_events.R           # rare-event method suite + diagnostics
│   ├── domain_rob.R            # Risk of Bias Guide Fig 7-2 + low-RoB refit
│   ├── domain_indirectness.R   # domain judgment + PICO subdomains
│   ├── domain_inconsistency.R  # auto-detect + manual flowchart
│   ├── domain_imprecision.R    # Fig 4 flowchart + OIS
│   ├── domain_pubias.R         # Egger's test + Guide Fig 9-1 flowchart
│   ├── domain_facts.R          # domain_facts() accessor over $domain_facts
│   ├── rating_target.R         # Core GRADE 2 entry gate + rating target
│   ├── grade_meta.R            # main function + print/summary
│   ├── not_reported.R          # pmatools_not_reported + add_not_reported()
│   ├── sof_table.R             # single-outcome flextable (GRADEpro layout)
│   ├── sof_bmj.R               # BMJ Core GRADE SoF layout
│   ├── plain_language.R        # Core GRADE 6 Box 1 statements
│   ├── grade_table.R           # multi-outcome flextable
│   ├── evidence_profile.R      # evidence-profile flextable
│   ├── indirectness_table.R    # Core GRADE 5 subdomain table
│   ├── grade_report.R          # Appendix report
│   ├── plot_*.R                # forest / funnel / stratified / trim-fill plots
│   ├── export_bundle.R         # single-outcome ZIP
│   ├── export_bundle_multi.R   # pmatools_set ZIP (outcomes/NN_name/)
│   └── data.R                  # cbti_depression dataset documentation
├── inst/
│   ├── extdata/cbti_depression.csv       # bundled sample data (real extraction)
│   └── templates/                        # analysis.R templates (single + multi)
├── data-raw/
│   └── cbti_depression.R    # script to generate data/*.rda
├── tests/testthat/          # 30 test files
└── outputs/                 # generated output (gitignored)
```

---

## Dependencies

`DESCRIPTION` is authoritative; this table is the short version.

| Package | Role |
|---------|------|
| meta | meta object; `metabias()` for Egger's test |
| flextable | SoF table rendering and Word export |
| officer | Word (docx) report generation |
| tibble, dplyr | Data manipulation |
| rlang | Error/warning handling |
| glue | `analysis.R` template rendering |
| zip | Export bundle archives |
| rmarkdown | html/pdf report generation (Suggests) |
| BiasedUrn, metafor, mmeta | Rare-event methods (Suggests) |
| readxl, DT | Excel / clipboard ingestion and Shiny consumers (Suggests) |

---

## Reporting a problem

Use the [problem form](https://github.com/ykfrkw/pmatools/issues/new?template=problem.yml),
also linked at the bottom of the app. The form is public: do not post patient-level or
unpublished data. A small made-up CSV file that shows the same problem is the best report.

## Limitations and future work

### Parts of Core GRADE that are in scope but not implemented

1. **Rating up non-randomised evidence.** Core GRADE 1: Core GRADE users
   > can rate up certainty in non-randomised studies (but not randomised controlled trials) for large effects and for evidence of a dose-response gradient

   Neither criterion is implemented. Certainty can only be rated **down** here;
   record an upgrade by hand with
   `evidence_profile(other_text =, other_downgrade =)`.
   Rating up for **plausible confounding** is correctly absent — Core GRADE 1
   drops it deliberately, saying it "has proved too difficult to apply and too
   rarely applicable to be part of Core GRADE" — so non-support there is
   faithfulness, not a gap.

2. **`extremely serious` (−3) is never reached automatically.** The level
   exists and you can record it by hand — `rob = "extremely_serious"` with a
   rationale, or the app's override menu — but no assessor produces it. Core
   GRADE 1 characterises domain limitations as "not serious; serious; very
   serious; or, **rarely**, extremely serious", and none of the flowcharts in
   the series describes a three-level downgrade, so there is no rule to
   implement. The deepest any automated path goes is −2.

3. **The cross-domain gestalt step is not modelled.** Core GRADE 1 asks for
   > stepping back and taking an overall view of the threats to certainty of evidence

   after the individual domains, precisely so that several *borderline* domains
   do not compound into an unduly low rating (its worked example: inconsistency
   and imprecision both near the not-serious/serious boundary, rated down once
   rather than twice). pmatools sums the per-domain downgrades arithmetically,
   so a result with two or three near-threshold domains can land **lower** than
   a Core GRADE panel would put it. Read `$domain_assessments$notes` and
   override the domains you judge borderline.

4. **Summary of findings features Core GRADE 6 asks for, but pmatools does not
   produce:**
   - ~~**Arm-level columns for continuous outcomes.**~~ Delivered in v0.5.1 —
     both SoF layouts now fill the comparison-group and intervention-group
     cells for a `metacont` analysis, not just the difference.
     *(Residual)* An analysis carrying no arm-level means — a generic
     inverse-variance analysis — or using a ratio-of-means measure still
     leaves both arm columns empty; only the difference is reported.
   - ~~**"Not reported" rows**~~ Delivered in v0.5.1 —
     `not_reported_outcome()` / `add_not_reported()`.
   - ~~**Per-domain rate-down footnotes**~~ Delivered in v0.5.1 — the numbered
     markers are generated from `domain_facts()`; `$domain_assessments$notes`
     remains the authoritative prose record.
     *(Residual)* Only risk of bias, inconsistency and imprecision record the
     numbers behind a downgrade. A rated-down indirectness or publication bias
     domain is named in the certainty cell and nowhere else in the table; its
     reasoning stays in the evidence profile and in that domain's notes.
   - **A rare-event warning.** Core GRADE 6: applying relative effects to
     baseline risks misleads "when the outcome is rare (event rates <2% and
     most problematic <1%)", and in that case "review authors should generally
     conduct meta-analyses of risk differences". `run_rare_ma()` exists but
     nothing warns you that you should be using it.

5. **The Core GRADE 6 option 2 dichotomisation is not implemented.**
   `convert_smd_to_or = TRUE` uses **Chinn's formula**, a different method —
   see the SoF section above.

### Other limitations

6. **GRADEpro GDT integration** (JSON import/export) planned.
7. **No internationalization.** Every table, report and label is English only; there is no language argument anywhere in the API.
8. **Pairwise only.** Network meta-analysis is out of scope — which also means
   Core GRADE 5's *other* kind of indirectness, indirect comparison, is out of
   scope. Only PICO indirectness is rated.

See [PLAN.md](PLAN.md) for the roadmap and [SPEC.md](SPEC.md) §11 for the full
out-of-scope list.

---

## License

[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) — Yuki Furukawa, 2025.

---

## References

- Core GRADE 1. Guyatt G, et al. BMJ. 2025.
- Core GRADE 2. Guyatt G, et al. BMJ. 2025.
- Core GRADE 3. Guyatt G, et al. BMJ. 2025.
- Core GRADE 4. Guyatt G, et al. BMJ. 2025.
- Core GRADE 5. Guyatt G, et al. BMJ. 2025.
- Furukawa Y, et al. J Affect Disord. 2024.
- Higgins JPT, et al. BMJ. 2003.
- Sterne JAC, et al. BMJ. 2011.
