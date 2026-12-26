# pmatools — Package Specification

> Authoritative specification for the pmatools R package. Implementation MUST conform to this document. UI-side concerns (Shiny wizard, educational copy, accordion layout) are specified separately in [`shiny/SPEC.md`](shiny/SPEC.md), which governs the app in this repository's `shiny/` directory.

**Version target:** 0.14.0
**Document history:** this file was written for v0.2.0 and has been updated in place for v0.5.0, v0.5.1, v0.5.2 and v0.6.0; section numbering is preserved so the diff stays readable. Sections that still describe v0.2 behaviour verbatim are marked **[v0.2 — superseded]** with a pointer to the section that governs.

**Backward compatibility:** v0.2 introduced no breaking changes. v0.4.0 and v0.5.0 did — see `NEWS.md`, which is authoritative for the change list. The three that most affect callers:

1. `grade_meta()` requires a rationale for every manual domain-judgment override (v0.4.0).
2. `grade_meta()` requires a clinical decision Threshold (MID) unless `threshold_type = "null"` or `require_threshold = FALSE` (v0.5.0, Core GRADE 2 entry gate).
3. `export_bundle()` is an S3 generic whose first argument is `x`, not `ma` (v0.5.0). Legacy `ma =` named calls still work with a deprecation warning; see §4.8.

---

## 1. Scope

pmatools is the **single source of truth** for:

1. Pairwise meta-analysis pipeline (data ingestion → `{meta}` MA → forest/funnel)
2. GRADE certainty assessment (5 downgrade domains, BMJ 2025 Core GRADE series)
3. Summary of Findings (SoF) flextable + Appendix report
4. Reproducible export bundle (CSV + R script + plots + tables → ZIP)

It is **Shiny-agnostic**. All functions return plain R objects (tibbles, base graphics, flextables, file paths). The Shiny wizard under `shiny/` is a consumer like any other: it calls pmatools functions and nothing here may depend on it.

---

## 2. Installation

```r
# CRAN は対象外。GitHub のみ。
remotes::install_github("ykfrkw/pmatools")
library(pmatools)
```

Dependencies (declared in `DESCRIPTION`):

```
Depends: R (>= 4.1.0)
Imports:
  meta (>= 6.0),
  flextable (>= 0.9.0),
  officer (>= 0.6.0),
  tibble,
  dplyr,
  rlang,
  glue,
  zip
Suggests:
  BiasedUrn,
  metafor,
  mmeta,
  rmarkdown,
  testthat (>= 3.0.0),
  readxl,
  DT,
  here
```

`DT` and `readxl` are Suggests because they are used only by `ingest_data()` for Excel/clipboard paths and by Shiny consumers. `BiasedUrn`, `metafor` and `mmeta` are used only by the rare-event methods (§4.12).

No new hard dependency may be added without updating this section.

---

## 3. Data formats

### 3.1 Long format (canonical)

One row per **study × arm**. Required columns:

| Column | Type | Description |
|---|---|---|
| `studlab` | chr | Study label (must appear exactly twice per study, once per arm) |
| `treat` | chr | Arm label. By convention: experimental rows have `treat == experimental_label`, control rows have `treat == control_label` |
| `n` | int | Sample size in arm |

**Binary outcomes (additional):**

| Column | Type | Description |
|---|---|---|
| `event` | int | Number of events in arm |

**Continuous outcomes (additional):**

| Column | Type | Description |
|---|---|---|
| `mean` | num | Arithmetic mean of outcome in arm |
| `sd` | num | Standard deviation of outcome in arm |

**Optional columns (at study or arm granularity):**

| Column | Type | Description |
|---|---|---|
| `outcome` | chr | Outcome label. Per study × outcome. When present, the unit of a row is **study × outcome × arm** and `studlab` must appear twice *per outcome*. Required by `run_ma_multi()` (§4.10). |
| `rob` | chr | Risk of bias label (Cochrane RoB 2, ROBINS-I or GRADE level; §4.11 `rob_strata()`). Per-study. |
| `indirectness` | chr | Indirectness label (`low` / `some` / `high`; read through the same `rob_strata()` table). Per-study. |
| `subgroup` | chr / fct | Subgroup variable. Per-study. |
| `score_type` | chr | `"endpoint"` or `"change"` (change from baseline), case-insensitive; blank / `NA` = not stated. Per-study, continuous outcomes only [0.5.2]. Read by `run_ma()` without being named, attached to the fit as `attr(, "pmatools_score_type")` (named by `studlab`, carried through the low-RoB refit), and used only by the Summary of Findings (§4.6). Any other word aborts; arms of one study that disagree abort. |

**`outcome` column semantics.** `ingest_data()` recognises `outcome` and validates arm pairing within each (`studlab`, `outcome`) pair rather than within `studlab` alone; its diagnostics name the unit accordingly. `run_ma()` still **aborts** on data holding more than one outcome — `run_ma_multi()` splits on this column and is the only supported way to batch (§4.10). Data without an `outcome` column behaves exactly as before.

### 3.2 Wide format

One row per **study**. Required columns:

| Column | Type | Description |
|---|---|---|
| `studlab` | chr | Study label (unique per row) |
| `n_e`, `n_c` | int | Sample sizes (experimental, control) |

**Binary outcomes (additional):**

| Column | Type | Description |
|---|---|---|
| `event_e`, `event_c` | int | Events in experimental and control arms |

**Continuous outcomes (additional):**

| Column | Type | Description |
|---|---|---|
| `mean_e`, `mean_c` | num | Means |
| `sd_e`, `sd_c` | num | Standard deviations |

Optional columns (`rob`, `indirectness`, `subgroup`, `score_type`) are per-study (single column). An `outcome` column is accepted here too, but the multi-outcome workflow (§4.10) consumes the canonical **long** tibble that `ingest_data()` returns.

### 3.3 Format auto-detection

`ingest_data(format = "auto")` chooses based on column presence:

```r
if (all(c("event_e", "event_c") %in% names(df)) ||
    all(c("mean_e", "mean_c") %in% names(df))) {
  format <- "wide"
} else if ("studlab" %in% names(df) &&
           any(duplicated(df$studlab))) {
  format <- "long"
} else {
  abort("Could not detect format; specify format = 'long' or 'wide' explicitly.")
}
```

### 3.4 Column-name mapping

Users with non-standard column names supply `mapping`:

```r
ingest_data(df, format = "long", mapping = list(
  studlab = "study_id",
  treat   = "arm",
  n       = "sample_size",
  event   = "responders",
  rob     = "rob_overall"
))
```

After mapping, the data is normalized to canonical column names.

---

## 4. Public API

### 4.1 `ingest_data()` [new]

```r
ingest_data(
  data,
  format  = c("auto", "long", "wide"),
  mapping = NULL,
  experimental_label = NULL,    # if NULL, inferred from first non-control treat
  control_label      = NULL     # if NULL, inferred
) -> tibble
```

**Behavior:**

- Accepts: `data.frame`, `tibble`, character path to `.csv`/`.xlsx`/`.tsv`, multi-line character string (clipboard paste).
- Detects delimiter (tab, comma, semicolon) for character input.
- For `.xlsx` requires `readxl` (Suggests). Errors with informative message if missing.
- Returns canonical long-format tibble.
- Validates: each `studlab` appears exactly twice in long output; required columns present; `n` and `event` are non-negative integers; `sd` non-negative.
- Warnings (not errors): missing `rob` / `indirectness` / `subgroup` columns.

**Errors:**

- Unrecognized file extension
- Required columns missing after mapping
- Non-numeric values where numeric expected
- A `studlab` that appears !=2 times in long output (after wide→long conversion)

#### 4.1a `detect_column_roles()` [v0.5.1]

```r
detect_column_roles(data) -> data.frame   # data: a data.frame, or column names
```

Reports which column filled each of `ingest_data()`'s long-format roles,
without ingesting anything. One row per role, in role order, with columns
`role`, `column` (the source column, `NA` when unfilled), `matched_by`
(`"canonical"` / `"alias"` / `NA`), `found` and `required`.

The roles, and the aliases accepted for each, are `PMA_INGEST_ROLE_ALIASES` —
the **single** definition. `.resolve_role_names()` renames by it during ingest
and `detect_column_roles()` reports by it, so a role reported as filled is a
role `ingest_data()` fills. Resolution order matters and is shared: a canonical
name beats an alias, the first alias listed wins among several present, and a
column claimed by one role is invisible to later ones (`group` is an alias of
both `treat` and `subgroup`; `treat` claims it).

| role | required | aliases |
|---|---|---|
| `studlab` | yes | `study`, `id`, `study_name`, `study_id`, `trial`, `trial_id` |
| `treat` | yes | `treatment`, `arm`, `t`, `intervention`, `group`, `condition` |
| `n` | yes | `n_randomized`, `n_total`, `sample_size`, `N` |
| `event` | no | `events`, `d_r`, `responders`, `n_events` |
| `mean` | no | `means` |
| `sd` | no | `stdev`, `stddev` |
| `outcome` | no | — (recognised, never renamed into) |
| `rob` | no | `risk_of_bias`, `rob_d`, `rob_overall`, `rob_judgment`, `rob_judgement` |
| `indirectness` | no | `indir` |
| `subgroup` | no | `group`, `stratum` |
| `score_type` | no | `endpoint_or_change`, `measure_type` |

`required` is what `.validate_long()` aborts without. Long format only: wide
input has fixed canonical pair names and no alias mechanism to report on.

Exists for host applications: the Shiny app's Step 1 states which column was
recognised as what (`shiny/SPEC.md` §3.2.3), which is the check an upload most
often fails.

### 4.2 `run_ma()` [new]

```r
run_ma(
  data,                                          # output of ingest_data()
  outcome_type = c("binary", "continuous"),
  sm           = NULL,                            # NULL → "OR" if binary, "SMD" if continuous
  method       = NULL,                            # NULL → "Inverse" if binary, irrelevant if continuous
  method.tau   = c("REML", "PM", "DL", "SJ", "ML", "EB"),
  random       = TRUE,
  common       = FALSE,
  hakn         = NULL,                            # NULL → TRUE if k>=3
  prediction   = NULL,                            # NULL → TRUE if k>=3
  incr         = 0.5,
  subgroup     = NULL,                            # column name in `data` or NULL
  experimental_label = NULL,
  control_label      = NULL
) -> meta object (class "meta", as returned by metabin/metacont)
```

**Allowed `sm` values:**

| outcome_type | sm |
|---|---|
| binary | "OR", "RR" |
| continuous | "SMD", "MD", "RoM" |

**Allowed `method` (binary only):**

| sm | method |
|---|---|
| OR | "Inverse", "MH", "Peto" |
| RR | "Inverse", "MH" |

**`hakn` — the random-effects confidence interval:**

`hakn` is translated to `{meta}`'s `method.random.ci`: `TRUE` → `"HK"`, `FALSE` → `"classic"`.

| `hakn` | behaviour |
|---|---|
| `NULL` (default) | `TRUE` when `k >= 3` **and** `random`, else `FALSE` |
| `TRUE` | Hartung-Knapp, whatever `k` is. Below `k = 3` it warns — the interval is very wide there — and applies it anyway |
| `FALSE` | classic (Wald), whatever `k` is |

`prediction` keeps its own independent `k >= 3 && random` rule; the two are not coupled.

**One outcome per study:**

An `outcome` column is descriptive, not an analysis partition key. Several outcome labels across the data set are fine — a continuous review where each study used its own instrument (PHQ-9 / HAMD / BDI) is exactly what `sm = "SMD"` is for, and all of those studies pool together. `run_ma()` aborts only when a single `studlab` carries more than one distinct outcome, which would count that study twice; the message names the offending study labels (first five, then "and N more"). `.long_to_wide()`'s "exactly one intervention and one control arm" check remains the last line of defence.

**Implementation:**

- Pivot canonical long → wide internally for `metabin/metacont` (which take wide input via `event.e/event.c/n.e/n.c` etc.).
- If `subgroup` not NULL, pass `subgroup = data[[subgroup]]` to `{meta}`.

**Returns:** the raw `meta` object so existing pmatools functions (`grade_meta`, `sof_table`) work unchanged.

### 4.3 `plot_forest()` [new]

```r
plot_forest(
  meta_obj,
  title       = NULL,
  label_e     = NULL,                  # NULL → meta_obj$label.e
  label_c     = NULL,                  # NULL → meta_obj$label.c
  xlim        = NULL,                  # NULL → auto
  prediction  = TRUE,
  auto_layout = TRUE,
  ...                                   # passed to meta::forest()
) -> invisible(NULL)
# Side effect: draws on the active graphics device.
```

**`auto_layout = TRUE` behavior:**

- `par(mar = c(4, 4, 2 + ceiling(k/8), 4))` for top margin growing with k.
- For ratio `sm` (OR/RR/HR/RoM/IRR): log-scale x-axis; `xlim` from `quantile(exp(c(meta_obj$lower, meta_obj$upper)), c(0.05, 0.95))`, snapped outward to the nearest standard log ticks by `.snap_log_xlim()`, with `at` the standard ticks inside it (`.nice_log_ticks()`).
- For continuous `sm` (MD/SMD): linear-scale x-axis, built by `.auto_xlim()` in three steps.
  1. **Candidate range** — `quantile(c(meta_obj$lower, meta_obj$upper), c(0.05, 0.95))`, widened at each end by 10% of its width.
  2. **±3 standardised-unit clamp** — the candidate is bounded to ±3 in *standardised* (SMD) units. The scale factor is `1` for `sm = "SMD"`, where the values already are standardised, and `compute_pooled_sd(meta_obj)` (§4.7b) for `sm = "MD"`, so a mean-difference axis stops at ±3 × pooled SD and the bound follows the instrument rather than the units it happens to be printed in. The quantile rule of step 1 is scale-equivariant — double every mean difference and the range doubles with it — so this clamp is the only part that knows a 40-point scale from a 4-point one. **The clamp is skipped, not enforced, when it cannot be computed**: a NULL, non-finite or non-positive scale factor (a `metacont` with no usable SDs, a `metagen` carrying only TE/seTE, any other continuous `sm`) leaves the candidate range as it stands, and a clamp that would leave an empty range is discarded. `plot_forest()` never fails over a missing pooled SD.
  3. **Pooled-CI guard, then nice-number ends** — the range is first widened, if needed, to contain the pooled random-effects CI (falling back to the common/fixed-effect CI, then to the point estimate alone), because a display bound that crops the diamond is worse than no bound. Both ends are then rounded outward to multiples of a step chosen from `{1, 2, 2.5, 5} × 10^k` so the axis holds 4–8 intervals (target 6).

  `at` is every multiple of that step inside `xlim` (`.nice_lin_ticks()`), so on an auto range the extreme ticks fall exactly on the two ends, and 0 — the null line — always carries a tick when it is in range. Limits `.auto_xlim()` did not choose still get interior ticks, never fewer than three, and a degenerate range falls back to `grDevices::axisTicks()`.

- A **caller-supplied `xlim`** (including the Shiny app's x-min / x-max fields) reaches `meta::forest()` without the clamping or snapping above on the linear scale, with one exception (v0.12.1): it is widened, if it has to be, to keep the pooled diamonds on the axis (below). `.forest_xlim_note(meta_obj, xlim)` returns the sentence the app shows when that happened, NULL otherwise.
- **Pooled diamonds stay on the axis, within reason (v0.12.1).** `{meta}` draws a study CI that leaves the axis with an arrow but clips a summary diamond flat at the axis end with no mark, which reads as a shorter CI. `.forest_resolve_xlim()` therefore widens whatever range the steps above (or the caller) produced with `.cover_summary_xlim()`: the **overall** pooled CI of each model the object draws (random effects, common effect, or both) is always covered; a **subgroup** pooled CI is covered only if the result stays within `PMA_FOREST_MAX_SUBGROUP_WIDENING` (3) times the width after the overall cover, measured on the log scale for a ratio measure. Past that bound the subgroup diamond is left clipped, as `{meta}` draws it: a two-study stratum under Hartung-Knapp can have a CI from 1e-8 to 2e8, and covering it collapsed every study to a dot. Prediction intervals are not covered. A linear range that had to widen is re-snapped to round ends; a log range is snapped as always, and `.snap_log_xlim()` first clamps both ends into its 0.001-1000 ladder so an out-of-ladder limit cannot produce an empty selection. On a ratio scale the 1-2-5 tick ladder is thinned past six ticks (2-multiples first, then 5-multiples), keeping 1 and both ends. The ratio measures are the single list `PMA_FOREST_RATIO_SM` (`.forest_is_ratio()`), read by every forest file.
- Long study labels (>30 chars) draw the study rows at 0.85 of the forest font size; otherwise default.

**Type sizes and row geometry (v0.12.1, `R/forest_layout.R`).** Every forest the package draws — `plot_forest()` and its delegates, `plot_forest_pubias_subgroup()`, `plot_trimfill_forest()` and `plot_rare_sensitivity_forest()` — takes its fonts and row height from `.forest_style_args()`: one 10 pt size for study, heading and pooled rows (pooled rows stay bold, but are no longer set larger than the rows they summarise), axis, "Favors" labels and xlab; 9 pt for the heterogeneity / test lines. `spacing` is set so that one forest row is exactly one line of the 10 pt label font on the current device (`spacing = 10 / device fontsize`). `{meta}` sizes rows in `spacing` device lines but places the Favors labels a fixed 2.5 lines *of fs.lr* below the lowest row; any mismatch between the two moves the labels relative to the axis by that difference times the number of rows under the forest, which is what put the Favors row onto the tick labels before 0.12.1 (spacing 0.9 on a 12 pt device against a 12 pt fs.lr). A pass-through argument of the same name replaces the default rather than being added beside it.

**`addrow_below` is floor-clamped (v0.12.1).** The heterogeneity / test block is drawn `addrows.below.overall` rows below the lowest pooled row, in the same band as the axis. `.auto_addrow_below()` computes the fewest rows that keep its first line clear of the tick labels (1.5 lines under the axis), the Favors row (2.5 lines) and an xlab (3.5 lines): **2** without Favors labels, **3** with, **4** with an xlab as well. `addrow_below` is a request for *more* rows: a smaller value — `0` included — draws with that minimum, a larger one adds white space, and `NULL` / `NA` / an invalid value means the minimum. Before 0.12.1 a caller's value was honoured literally, and the Shiny panel's default of 0 printed the heterogeneity p-value on top of the tick labels.

`auto_layout = FALSE` behaves like a thin wrapper around `meta::forest()` with no overrides.

Since v0.4 the signature also carries display arguments used by the export bundle: `threshold_lines`, `show_n`, `show_events`, `favors_left`, `favors_right`, `addrow_above`, `addrow_below`. `addrow_below` is floor-clamped at the spacing the x-axis band needs (see above), so the heterogeneity text cannot overlap it whatever the caller passes.

**`digits_mean` / `digits_sd` (v0.5.1).** The decimal places printed in the
per-arm `Mean` and `SD` columns of a continuous outcome, passed to
`meta::forest()` as `digits.mean` / `digits.sd`. **Both default to `1`**, which
is deliberately not `{meta}`'s own pair (`digits.mean = 2`, `digits.sd = 4`):
those print an SD to twice the precision of the mean it belongs to, and a
four-decimal SD column is wide enough to squeeze the forest itself. Neither is
a precision any trial reports. The defaults therefore **change the rendered
output of every continuous forest plot** — no argument changes meaning, and no
call has to be updated.

`NA`, a negative value, or anything that is not a length-1 finite number falls
back to `1` rather than reaching `meta::forest()`, for the reason the
`addrow_*` arguments are sanitised the same way: `meta::forest()` rejects the
value, and the retry that answers an error by stripping `leftcols`/`leftlabs`
would then delete the very columns these digits describe. A caller may still
pass `digits.mean` / `digits.sd` through `...`; the explicit pass-through wins,
and does not collide with the argument. Both are ignored for an outcome that
draws no mean/SD columns.

**`title` placement (v0.5.1).** The title is drawn on its own line(s) above the
column headers, word-wrapped to the device width. It is **not** passed to
`meta::forest()` as `smlab`: `{meta}` draws `smlab` inside the header row,
centred over the forest column, so a title wider than that column overruns the
neighbouring header cells and renders as `EvenDepression response…GR (95% CI)`.
Titles are outcome names chosen by the caller, so no length bound holds;
`{meta}` also refuses an `smlab` of more than two lines, so wrapping it in
place does not generalise either.

`plot_forest()` therefore passes `smlab = ""` and draws the title **after**
`meta::forest()` returns, anchored to the top of the block that call reports as
`figheight$total_height`. `{meta}` sizes its block to the device and centres it
vertically, so reserving a band up front instead would shrink the region it
centres in without shrinking the block, stranding the title above a large gap
on a tall canvas. Failing to measure degrades to the device top rather than
dropping the title.

This covers `plot_forest_rob()` and `plot_forest_indirectness()` too — both
delegate — so the suffix a stratified plot appends needs no length budget.

**A newline in `title` is an explicit line break.** The wrap tokenises on
`[[:space:]]+`, which counts `\n` as ordinary white space, so a break the
caller typed used to be eaten and the title came back on one line. It is split
on `[\r\n]+` **first** and each resulting segment is word-wrapped on its own;
empty segments (a leading, trailing or doubled break) contribute no line, so a
title never opens with a blank line and `"a\n\nb"` reads as two lines. A title
without breaks wraps exactly as it did before. The drawn block is anchored by
its bottom, so extra lines grow upward into the margin and the last line keeps
its distance above the column headers.

### 4.3a `plot_forest_rob()` — stratified by risk of bias

```r
plot_forest_rob(meta_obj, rob, some_concerns_as = NULL, ...)
```

Re-runs the analysis with a risk-of-bias subgroup and draws the per-stratum pooled estimates beside the overall one. `rob` accepts the whole `grade_meta()` vocabulary, normalised by the exported `rob_strata()` — the single place that vocabulary is defined. `...` goes to `plot_forest()`.

**`some_concerns_as` (v0.5.1) selects the grouping:**

| value | strata | `subgroup.name` |
|---|---|---|
| `NULL` (default) | `low` / `some` / `high` / `unknown` — the four descriptive strata | `"Risk of bias"` |
| `"low"` / `"high"` | `Low risk of bias` / `High risk of bias` — **two** groups | `"Risk of bias (as analysed)"` |

The two-group fold is not a second implementation: `.rob_analysis_strata()` maps the plot strata back to the internal levels and asks **`.rob_high_levels()`**, the same internal `assess_rob()` consults for `rob_some_concerns`. The argument is named after `grade_meta(rob_some_concerns =)` for that reason, and a study on the high side of the plot is by construction a study on the high side of the rating. Unrated studies follow whichever side "some concerns" takes, matching `grade_meta()`, where an unrated study arrives as `"*"` and normalises to `serious`.

Both levels are always present in the factor, even when one is empty, so the subgroup rows do not reorder as the boundary moves.

**Why this exists.** With the four descriptive strata the plot splits studies four ways beside a judgment made on two, so under the default `rob_some_concerns = "high"` setting the figure and the evaluation printed next to it disagree. Any caller that shows the plot alongside a rating should pass the same value it passed to `grade_meta()`. `NULL` keeps the pre-0.5.1 behaviour exactly, so this is an additive change.

Folding at the call site (handing pre-collapsed labels to `rob`) is **not** supported: `rob_strata()` warns on any label outside its vocabulary and buckets it to `"unknown"`.

The stratified object is built by the internal `.rob_subgroup_meta(meta_obj, rob, some_concerns_as)` (v0.12.1), which `plot_forest_rob()` calls and which returns `NULL` when the refit fails; a caller that needs to describe the plot (the Shiny app's alt text and study table, §4.3b) uses the same helper rather than re-deriving the strata.

### 4.3b Forest plots in words — alt text and study table (v0.12.1)

`R/forest_accessibility.R` holds two internal, pure helpers that render what a forest shows as text, for a screen reader or a reader who needs the numbers:

- `.forest_alt_text(meta_obj, title = NULL)` → one string: the title, the study count, the measure spelled out (`"odds ratio (OR)"`), the model, the pooled estimate with its 95% CI, I-squared / tau-squared / the Q-test p, the 95% prediction interval when the object carries one, and — for an object with a subgroup — each subgroup's study count and pooled estimate and the test for subgroup differences. Ratio measures are back-transformed; numbers are printed to two decimals as on the forest.
- `.forest_study_table(meta_obj)` → a character data.frame, one row per study: `Study`, the subgroup (column named after `subgroup.name`) when present, per arm `"<arm> events/N"` (binary) or `"<arm> mean (SD), N"` (continuous) with arm names from `.resolve_arm_labels()`, `"<sm> (95% CI)"`, and `Weight (%)` in the pooled model (random effects unless the object draws only the common-effect model).
- `.rare_sensitivity_alt_text(rare)` → the same for `plot_rare_sensitivity_forest()`: one clause per method row.

Neither builds HTML; the app wraps them (shiny/SPEC.md).

### 4.4 `plot_funnel()` [new]

```r
plot_funnel(
  meta_obj,
  contour     = c(0.9, 0.95, 0.99),
  show_egger  = TRUE,
  auto_layout = TRUE,
  ...                                   # passed to meta::funnel()
) -> invisible(NULL)
```

**`show_egger = TRUE` behavior** (v0.13.0: `.egger_test()` runs it on the pooled studies with inverse-variance weights whatever the fitted method, so a Mantel-Haenszel, Peto or common-effect fit is tested too; a non-estimable study no longer stops it):

```r
k <- meta_obj$k
if (k >= 10) {
  res <- tryCatch(
    meta::metabias(meta_obj, method.bias = "linreg"),
    error = function(e) NULL
  )
  if (!is.null(res)) {
    mtext(sprintf("Egger's test: t = %.2f, df = %d, p = %.3f",
                  res$statistic, res$parameter, res$p.value),
          side = 3, line = 0.3, cex = 0.85)
  } else {
    mtext("Egger's test failed to run", side = 3, line = 0.3,
          cex = 0.85, col = "grey40")
  }
} else {
  mtext("Egger's test not run (k < 10)", side = 3, line = 0.3,
        cex = 0.85, col = "grey40")
}
```

`auto_layout = TRUE` sets `par(mar = c(4, 4, 3, 4))` to make room for the Egger annotation in the top margin.

### 4.5 `grade_meta()`

**Full signature as of v0.5.0** (this is the authoritative list; every argument below exists):

```r
grade_meta(
  meta_obj,
  study_design                     = c("RCT", "obs"),

  # --- Risk of bias (Core GRADE Guide Fig 7-2; §5.1) ---
  rob                              = NULL,   # per-study vector, or scalar override
  rob_rationale                    = NULL,   # REQUIRED with a scalar `rob`
  rob_some_concerns                = c("low", "high"), # which side "some concerns" folds into (default "low", v0.6.0)
  rob_overrides                    = NULL,   # named chr vector keyed on studlab
  rob_override_rationale           = NULL,   # named chr vector, one per override (REQUIRED)
  rob_dominant_threshold           = 0.55,   # weight share for the Fig 7-2 dominance gate (`>=`)
  rob_refit                        = TRUE,   # refit on the low-RoB subset when Fig 7-2 says so
  rob_inflation_threshold          = 0.20,   # relative change that is "substantially different"
  rob_direction_check              = FALSE,  # TRUE: legacy 0.5.x direction check (beyond Core GRADE; §5.1)
  rob_subgroup_alpha               = 0.05,   # test for subgroup differences the "substantial" node requires (v0.12.0)
  rob_dominated                    = NULL,   # TRUE/FALSE: reviewer's answer to the dominance node (v0.12.0)
  rob_substantial_difference       = NULL,   # TRUE/FALSE: reviewer's answer to the substantial-differences node
  rob_flowchart_rationale          = NULL,   # REQUIRED with either manual answer

  small_values                     = NULL,   # REQUIRED: "desirable" / "undesirable" (§4.5.1a)

  # --- Indirectness (Core GRADE 5; §4.5.3) ---
  indirectness                     = NULL,   # scalar judgment, or override of the subdomain table
  indirectness_dominant_threshold  = 0.55,   # weight share for per-study aggregation (pmatools convention)
  indirectness_rationale           = NULL,   # REQUIRED with a scalar override other than "no"
  indirectness_subdomains          = NULL,   # PICO data.frame, Fig 8-2 answer codes

  # --- Inconsistency (Core GRADE 3; §5.2) ---
  inconsistency                    = NULL,
  inconsistency_rationale          = NULL,   # REQUIRED with a scalar `inconsistency`
  inconsistency_ci_diff            = NULL,
  inconsistency_threshold_side     = NULL,
  inconsistency_subgroup_explained = NULL,

  # --- Imprecision (Core GRADE 2 Fig 4; §5.5) ---
  imprecision                      = NULL,
  imprecision_rationale            = NULL,   # REQUIRED with a scalar `imprecision`

  # --- Threshold / rating target (Core GRADE 2; §4.5.1, §4.5.2) ---
  threshold_type                   = c("mid", "null"),
  threshold                        = NULL,
  threshold_scale                  = "auto",
  threshold_baseline               = NULL,
  rating_target                    = NULL,
  rating_target_rationale          = NULL,   # REQUIRED with a manual `rating_target`
  require_threshold                = TRUE,
  threshold_sides                  = c("both", "worse_only"),  # §4.5.1b
  plain_language_frame             = NULL,   # "equivalence" / "non_inferiority"; §5.5c

  outcome_name                     = NULL,
  outcome_type                     = NULL,   # "relative" / "absolute"; NULL follows the measure

  # --- Optimal Information Size ---
  ois_events = NULL, ois_n = NULL, ois_alpha = 0.05, ois_beta = 0.20,
  ois_p0 = NULL, ois_p1 = NULL, ois_rrr = 0.20, ois_delta = NULL, ois_sd = NULL,

  baseline_risk                    = NULL,

  # --- Publication bias (Core GRADE Guide Fig 9-1; §5.5d) ---
  pubias_important_effect          = NULL,   # Q0 override, "yes" / "no" ("no" needs pubias_rationale)
  pubias_small_industry            = NULL,
  pubias_funnel_asymmetry          = NULL,
  pubias_rationale                 = NULL,   # REQUIRED with a scalar pubias_funnel_asymmetry or pubias_important_effect = "no"
  pubias_unpublished               = NULL,
  pubias_registry_complete         = NULL,

  # --- Rare events (shiny/SPEC.md §3.4.14) ---
  rare_flow                        = FALSE,
  rare_one_arm_total_zero          = FALSE,
  rare_method                      = NULL,   # recorded, never rated on

  # --- Rule set (v0.8.0; §5.0a) ---
  rule_set                         = c("core_grade_guide", "core_grade_bmj_2025")
) -> S3 "pmatools" object
```

**Rare events change three computations and no decision rule.** The two logical
arguments are `rare_event_diagnostics()` fields, passed explicitly rather than
re-detected here — a rating must not change because a detector's default
threshold moved. Under `rare_flow`:

| Domain | What changes | What does not |
|---|---|---|
| Imprecision | the OIS is computed and compared on **total events** rather than participants (`.calc_ois(event_basis = TRUE)`); the `ois_basis` fact names the basis on every path | Fig 4's rule. Whether the CI crosses the chosen threshold is still the question |
| Inconsistency | the automated path reports **not assessable** and records **no I², τ² or Q**: τ² is badly estimated on sparse binary data and I² inherits it | the scalar override and the manual flowchart, which run first and are untouched |
| Publication bias | Fig 5's Q2 answers "not feasible" at **any k**, so the assessment takes the branch k < 10 takes (`assess_pubias(rare_flow =)`) | Fig 5 itself. No node is added; Q1 and the registry short-circuit are unchanged |

`rare_one_arm_total_zero` makes **Imprecision not assessable**: with no events
in one arm anywhere there is no finite effect and no interval to compare with a
threshold. **None of the four rates anything down.** Withdrawing an invalid
computation cannot be grounds for a downgrade, and Core GRADE has no sixth
domain for sparse data.

`rare_method` is a `run_rare_ma()` method id. It is read by nothing that rates:
it is recorded as `$rare` on the returned object (with the method label, the
naming sentence, and what `.rare_cc_note()` says about the continuity
correction of that method: `PMA_RARE_NO_CC_NOTE` for a correction-free one,
otherwise that a correction WAS applied and which [v0.13.0]), so the app can name the method where the
rating is set up and `export_bundle()` can print it in `results.txt`.

`threshold_scale` values:

| Value | Meaning |
|---|---|
| `"auto"` | infer from `meta_obj$sm` (recommended) |
| `"te_scale"` | already on the `meta_obj$TE` scale (log for OR/RR/HR/RoM, raw for MD/SMD) |
| `"ratio"` | user gave an OR/RR ratio (e.g. 1.25); internally `log(threshold)`. A ratio below 1 (e.g. 0.8) is taken as its reciprocal (1.25) and `threshold_note` says so; a non-positive ratio aborts (0.7.1) |
| `"ard"` | absolute risk difference; converted to the ratio scale at `threshold_baseline` (or the pooled baseline risk) for OR/RR/HR/IRR/RoM, **separately for each direction** (below) |

**An absolute threshold has two sides (v0.13.0).** At baseline risk `p0`, an increase of `ARD` and a decrease of `ARD` are not reciprocal ratios: at `p0 = 0.06`, `ARD = 0.05` they are RR 1.83 and RR 0.17, and `1 / 1.83 = 0.55` is a decrease of only 0.027. `threshold_to_te_scale()` therefore converts `p0 + ARD` and `p0 - ARD` separately and returns both as `threshold_bounds = c(lower, upper)` on the TE scale. `lower` is `-Inf` when `p0 <= ARD`: no risk lies that far below the baseline, so no decrease can reach the threshold. `threshold_internal` stays the increase side, `log(T)`. Every rule that compares an estimate or an interval with the threshold (rating target, risk of bias zones, inconsistency zones, imprecision, publication bias Q0 and the missing-results tipping point, forest-plot lines, rare-event crossing) reads the side it is asking about through `.thr_upper()` / `.thr_lower()` (`R/rating_target.R`). For every other `threshold_scale` the bounds are `c(-threshold_internal, threshold_internal)`. A negative threshold on a non-ratio scale aborts. When the low-RoB refit replaces the analysis and no baseline risk was supplied, the conversion is redone at the refit's own pooled control risk.

**`outcome_type` follows the effect measure (v0.13.0).** `NULL`, the default, gives `"relative"` for OR / RR / HR / IRR and `"absolute"` for MD / SMD / RoM / RD. A supplied value that contradicts the measure is **replaced**, with a warning of class `pmatools_outcome_type_mismatch`: an SMD rated as `"relative"` asked the binary OIS for event rates the analysis does not have. Only for a measure the package does not know does the supplied value (or `"relative"`) stand.

**Mandatory rationales (v0.4.0, breaking).** Supplying a scalar `rob`, an `indirectness` other than `"not_serious"`, an `inconsistency`, an `imprecision`, a `pubias_funnel_asymmetry`, a manual `rating_target`, or any `rob_overrides` **without** the matching `*_rationale` argument is an error. Rationales are stored in the domain notes and surfaced by `sof_table()`, `grade_report()` and `export_bundle()`.

**Return value additions (v0.5.0).** Beyond the v0.2 fields, the `pmatools` object carries:

| Field | Contents |
|---|---|
| `$meta` | the analysis every domain was assessed on — **the low-RoB refit when one happened** |
| `$meta_full` | the all-studies analysis |
| `$rob_analysis_set` | `"all"` or `"low_only"` |
| `$rob_refit` | logical; whether a refit actually took place |
| `$threshold_bounds` (v0.13.0) | the two sides of the threshold on the TE scale, `c(lower, upper)` |
| `$rob_refit_skipped` (v0.13.0) | why a low-RoB restriction that was asked for could not be carried out (printed as the footnote), else `NULL` |
| `$supplied_args` (v0.13.0) | the arguments the caller passed; `export_bundle()` replays them when no `grade_args` are given (§4.8.1) |
| `$rob_sensitivity` (v0.12.0) | after a refit only (else `NULL`): the all-studies result as a sensitivity analysis — `label` ("Sensitivity analysis including high risk of bias studies"), `sm`, `estimate`, `lower`, `upper` (display scale), `k`, `model`, `effect` (`format_effect()`) and `text`, the footnote line. §5.1 Step 2d |
| `$rob_flowchart` (v0.12.0) | the Fig 7-2 node record: `computed_dominated`, `computed_substantial` (`NA` when not reached), `manual_dominated`, `manual_substantial` (`NULL` when not answered), `rationale`, the `dominated` / `substantial` answers applied, the `subgroup_test` list and `subgroup_alpha`. `export_bundle()` falls back to it |
| `$rob_some_concerns` (v0.6.0) | `"low"` or `"high"`, the fold the rating used (§5.1 Step 0). `export_bundle()` falls back to it |
| `$rob_direction_check` (v0.6.0) | logical; whether the legacy direction check (§5.1 Step 2c) was requested. `export_bundle()` reads it |
| `$rule_set` (v0.8.0) | `"core_grade_guide"` or `"core_grade_bmj_2025"`, the rule set the rating was made under (§5.0a). `export_bundle()` falls back to it |
| `$threshold_type` | `"mid"` or `"null"` |
| `$rating_target` | `"important_effect"` / `"little_to_no_difference"` / `"non_null_effect"` |
| `$rating_target_note`, `$rating_target_auto` | derivation note and whether it was derived rather than supplied |
| `$indirectness_subdomains` | the normalised PICO table, or NULL |
| `$small_values` (v0.5.1) | the outcome direction the rating was made under, `"desirable"` or `"undesirable"`. Always present, because §4.5.1a makes it required; `export_bundle()` reads it to write the bundled `analysis.R` |
| `$control_risk` (v0.5.1) | how the one control-arm risk was shared across `threshold_baseline` / `ois_p0` / `baseline_risk`: `value`, `donor`, `inherited`, `note`, and `used` (the number each of the three ended up with). See §4.5.4 |
| `$threshold_sides` (v0.5.1) | `"both"` or `"worse_only"` — which sides of the threshold Imprecision tested. See §4.5.1b |
| `$threshold_zone` (v0.5.1) | `"within"` / `"crosses"` / `"beyond"`, **lifted from the Imprecision `threshold_zone` fact rather than recomputed** — a second derivation is a second chance to disagree. `NULL` when the domain recorded no facts (the scalar `imprecision` override) or when no threshold zone applied. See §5.5, §5.5c |
| `$plain_language_frame` (v0.5.1) | `NULL`, `"equivalence"` or `"non_inferiority"` — which plain-language family the Summary of Findings sentence is drawn from. Presentation only: nothing here reaches a judgment. See §5.5c |

Downstream consumers MUST read pooled numbers from `$meta`, not `$meta_full`, so a refit propagates.

#### 4.5.1 Entry gate: `threshold_type` (Core GRADE 2, v0.5.0 — breaking)

`threshold_type` decides what the certainty rating is *about*, and it is checked before any domain is assessed:

- `threshold_type = "mid"` (default) — certainty in whether the effect crosses a **minimal important difference**. A `threshold` is then **mandatory**: a call without one aborts, and the error message quotes the value `suggest_threshold()` recommends for that `sm`. The abort carries condition class `"pmatools_threshold_gate"`.
- `threshold_type = "null"` — certainty in a **non-null effect**. No MID needed.
- `require_threshold = FALSE` — escape hatch restoring the pre-v0.5.0 MID-free behaviour.

`grade_meta_multi()` re-raises the gate abort unchanged rather than recording the outcome as failed, so a batch run cannot be used to get around the gate.

**`threshold_sides` [v0.5.1].** A second, independent choice about the same threshold: which of its two sides the Imprecision test asks about. `"both"` (default) is the two-sided question every release up to 0.5.1 asked, and a call that omits the argument is byte-for-byte unchanged. `"worse_only"` asks the one-sided question a non-inferiority claim needs, and **requires a threshold**: `.check_threshold_sides()` aborts with condition class `"pmatools_threshold_gate"` when `worse_only` is combined with a rating whose threshold is the null, whether because none was supplied or because the rating target put the rating against the null. There is **no escape hatch** — the same reasoning as §4.5.1a rather than §4.5.1's: a margin *is* the question, so `require_threshold = FALSE` has nothing to mean here. The abort **offers no number**, and neither does `.resolve_rating_target()`'s, because a margin is a protocol design value and not a convention pmatools can suggest (§5.4). The enum is checked before any domain runs; the threshold requirement is checked once the rating target has resolved the threshold, so both the automated Imprecision path and the scalar `imprecision` override are gated. Full specification in §4.5.1b.

**Vocabulary: "MID" is internal, "threshold" is what users read [v0.5.1].** The argument value stays `threshold_type = "mid"`, and so do the internal names built on it (`has_mid`, `mid_zone`, `mid_suffix`, `ois_delta`) — renaming them would break callers for a word. But every string a user *reads* says **threshold**: the five `Rating target: …` notes from `.resolve_auto_target()`, the `.check_threshold_type_gate()` abort and its `suggest_threshold()` hint, and the Imprecision Fig 4 labels (`the +/-Threshold band`, `BOTH Thresholds (+/-Threshold)`, `no Threshold was supplied`, `an RRR rather than the threshold`). The strings `threshold_sides = "worse_only"` adds keep the rule: `the Threshold on the worse side (+Threshold)`, `crosses the Threshold on the worse side`, `stays inside the Threshold on the worse side`, `entirely beyond the Threshold on the worse side`, `.check_threshold_sides()`'s two aborts, and — in the two plain-language families of §5.5c — `the equivalence threshold` and `the non-inferiority threshold`. **No cell of `PLAIN_LANGUAGE_FRAMES` may contain the word, and no string literal anywhere in `R/` may either; `test-plain_language.R` holds a standing guard on each.** The second guard is a source scan rather than a call to every builder, because a string literal cannot be reached by a test that does not know which argument combination renders it, and a rule about a forbidden word has to fail where the word is typed. It found the one that had escaped: the Chinn/responder footnote in `.chinn_note()` described Core GRADE 6's option 2 as computing "the proportion in each arm improving by more than the MID" two sentences after its own *"Threshold definition:"* clause — in the same footer, on the same table. Comments and roxygen are excluded from the scan on purpose: the internals keep the name, and the roxygen occurrences that remain are the verbatim quotations the exception below covers. The two words name one thing, the app's Configuration tab calls it a threshold, and a reviewer meeting both in one notes string had to work out that they were not two. The one exception is text quoted **verbatim** from Core GRADE, which keeps the source's own word — e.g. the gate hint's *"MIDs associated with mortality of 1%…"*.

#### 4.5.1a Entry gate: `small_values` (v0.5.1 — breaking)

`small_values` states which way benefit runs for this outcome — `"desirable"` (a small value is good: mortality, symptom severity) or `"undesirable"` (a small value is bad: response rate, remission) — and it is **required**. A call that omits it, or passes anything other than those two strings, aborts before any domain is assessed with condition class `"pmatools_direction_gate"`.

It was optional up to v0.5.0, and two domains guessed in its absence:

- **Risk of bias (§5.1).** The direction-of-bias gate fell back to `|TE_all| > |TE_low|` — "further from the null" — and then *warned that the assumption had determined the downgrade*. A package that has to say "this guess decided your rating" is saying the argument should never have been optional. (v0.6.0: the direction check now runs only under `rob_direction_check = TRUE`, and `assess_rob()` requires `small_values` only then; `grade_meta()` still requires it, for Imprecision.)
- **Imprecision (§5.5).** The OIS used Core GRADE 2's relative risk *reduction* as written, so for an outcome whose events are the desirable thing the alternative event rate landed on the wrong side of the modest RRR and the OIS was powered against the wrong tail.

**There is no escape hatch, and that is the difference from `require_threshold`.** Rating without a MID is a legitimate methodological choice — Core GRADE 7 asks users to read the CI first and pin down a MID only where the verdict depends on it — so `require_threshold = FALSE` exists. Rating without a direction is not a choice: every outcome a review rates has one, and "unknown direction" only ever means the question has not been finished. The gate errors loudly, which is the opposite failure mode from the one the guessing had: a missing required argument stops the call instead of quietly changing a number.

`grade_meta_multi()` re-raises this abort unchanged too, for the same reason as the threshold gate: it is an argument error affecting every outcome in the batch, not a per-outcome data failure.

`assess_rob()` and `assess_imprecision()` require it as well. They are internal, but a lenient assessor would re-open the same guessing hole one call deeper.

#### 4.5.1b `threshold_sides` and the one-sided question [v0.5.1]

`threshold_type` says *which* threshold the rating is anchored to. `threshold_sides` says **which sides of it the Imprecision test asks about**, and it exists because an equivalence claim and a non-inferiority claim are two different questions about one interval and one margin:

- **equivalence** — is the difference small enough to be unimportant *in either direction*? Two-sided: `threshold_sides = "both"`.
- **non-inferiority** — is the intervention no worse than the comparator *by more than the margin*? One-sided: `threshold_sides = "worse_only"`. A confidence interval that runs far past the **better**-side threshold is not evidence against non-inferiority, and must not rate the claim down.

The argument is named in the **plural**. `inconsistency_threshold_side` already exists in the same signature meaning something else entirely (which side of the threshold the study *point estimates* fall on, Core GRADE 3 Fig 2 Step 2), and a singular `threshold_side` one word away from it is a trap.

**Which side is worse comes from `small_values`, and from nothing else.** `.threshold_worse_sign()` in `R/domain_imprecision.R` reads the same argument `.ois_target_increase()` reads, written once so that an optimal information size powered for the benefit direction and a threshold tested on the worse side cannot end up being two different questions about one analysis. There is no second direction input to keep in step.

| `small_values` | reading | worse side `W` | sign |
|---|---|---|---|
| `"desirable"` | a small value of the outcome is good ⇒ **larger is worse** | `+Threshold` | `+1` |
| `"undesirable"` | a small value of the outcome is bad ⇒ **larger is better** | `−Threshold` | `−1` |

**The boolean table.** `T` is the threshold on the TE scale (always positive); `W = sign · T`. The two-sided column is the pre-0.5.1 source, unchanged character for character, so `threshold_sides = "both"` is byte-for-byte what it was. Boundary conventions are shared: a limit sitting exactly on `W` does **not** cross it, and the interval is then `beyond`.

| boolean | two-sided (`"both"`) | one-sided (`"worse_only"`) |
|---|---|---|
| `crosses_threshold` | `T` or `−T` lies inside the CI | **`W` lies inside the CI** |
| `crosses_both_thresholds` | `−T` and `+T` both lie inside the CI | **unchanged — still two-sided** |
| `within_thresholds` | `−T ≤ lower` ∧ `upper ≤ T` | the worse-side limit has not reached `W` |
| `beyond_thresholds` | the CI lies wholly outside the band on one side | the CI lies wholly beyond `W` on the worse side |
| `crosses_lower_threshold` / `crosses_upper_threshold` / `crosses_one_threshold` | as before | as before — informational only |

**The `−2` branch stays two-sided, and that is the load-bearing decision of the whole feature.**

It is tempting to restate `crosses_both_thresholds` one-sidedly for a non-inferiority question — to make its two thresholds the null and the worse-side margin — and it is **wrong**. Take a CI of `(−0.5T, +1.5T)` with the worse side positive. The two-sided definition gives `serious` (`−1`): only `+T` is crossed. The one-sided restatement would give `very_serious` (`−2`): both `0` and `+T` lie inside the interval. But **non-inferiority is a strictly weaker claim about the same interval than equivalence is**, so switching the question from equivalence to non-inferiority must never *increase* the downgrade — and that interval shape, a CI straddling the null with its upper limit past the margin, is the single most common real non-inferiority result.

So in `worse_only` mode **only `crosses_threshold` becomes one-sided**. The set of intervals earning `−2` *by crossing both thresholds* is then **unchanged** — `crosses_both_thresholds` is computed identically on both settings — and the monotonicity the comparison between the questions needs holds on Fig 4's "Yes" branch: **wherever `worse_only` still crosses the threshold, `downgrade(worse_only) ≥ downgrade(both)`.** `test-imprecision.R` proves that over a grid of CI bounds × `sm` × `small_values` rather than by inspection, because it is the test that would have caught the rejected restatement.

**The inequality is not global, and the exception is Fig 4's, not `threshold_sides`'.** Ceasing to cross the threshold moves the interval onto Fig 4's "No" branch, which has two-level rules of its own (a binary CI ratio at or above the cut-off; a continuous `N < 30%` of the OIS) that the crossing branch never consults. A large, imprecise effect sitting wholly on the *better* side of the margin can therefore rate `−2` under `worse_only` where it rated `−1` under `both` — for instance a CI of `(−1.5, −0.2)` on the log-RR scale with `T = 0.5` and `small_values = "desirable"`: `worse_only` records zone `within`, finds a 57% relative effect, and meets the risk-ratio CI-ratio cut-off of 3 at 3.67. That is Fig 4 answering its own question correctly about an interval it was never asked about before, not a sidedness bug, and `test-imprecision.R` pins both instances by name so that the next reader knows the behaviour is known. Nothing here weakens the reductio above: the rejected restatement deepened the downgrade **on the crossing branch**, where Fig 4 offers no such escape.

The null-to-margin region that the rejected restatement was reaching for is not left silent: it is surfaced by the existing `two_level_manual` prompt, which fires on exactly `crosses_threshold && !crosses_both_thresholds` and carries a `worse_only` arm saying that the CI is consistent with the intervention being better *and* with it being worse by more than the Threshold. That is Core GRADE 2 Fig 4's own second two-level condition — a judgment about wording — surfaced for the reviewer, not a rule Core GRADE 2 does not state, automated.

**`.classify_imprecision()` is not modified.** Its nine branches are Fig 4 and they stay Fig 4. All relabelling travels through the `threshold_label` and `two_level_label` parameters it already has, set at the call site: under `worse_only` `threshold_label` becomes `"the Threshold on the worse side (+Threshold)"` (with the sign the worse side actually has) and `two_level_label` gains a third arm naming the asymmetry while stating that the branch is deliberately still two-sided.

**No new flowchart node id.** The route through `inst/figures/impre.svg` is unchanged: what differs under `worse_only` is the *definition* of the threshold at the `node-crosses` box, which is caption-level, not a new branch. `.IMPRE_FIG4_NODE_IDS` therefore gains nothing, and it must not: `test-flowchart-nodes.R` asserts the vocabulary is a subset of the `id="pma-…"` attributes actually drawn in the SVG, so a new id needs a new SVG element. That test carries a `worse_only` case whose whole assertion is that it emits only existing ids.

#### 4.5.2 Rating target (Core GRADE 2 Fig 2)

`grade_meta()` derives the target of the rating from the pooled point estimate and `threshold_type`:

| Derived target | Threshold Imprecision evaluates the CI against |
|---|---|
| `"important_effect"` | ±MID |
| `"little_to_no_difference"` | ±MID |
| `"non_null_effect"` | null (0 on the TE scale) |

Supplying `rating_target` manually overrides the derivation and requires `rating_target_rationale`. `print()` shows the target. Objects created before v0.5.0 have no `$rating_target`; consumers must tolerate its absence (the plain language column is simply omitted).

**A margin question pins the target through this existing path [v0.5.1].** An equivalence or a non-inferiority rating is a rating in `"little_to_no_difference"` whatever the point estimate happens to be, so it is expressed as a **manual `rating_target`** with its mandatory rationale — not as a new derivation branch. Nothing had to be added for it: `.resolve_rating_target()` already writes `"Auto-derived target would have been: important_effect"` into `rating_target_note`, so a point estimate lying beyond the margin is **already recorded as a mismatch** between the question asked and the evidence found, and that note already propagates into the Imprecision domain notes, `evidence_profile()`, `grade_report()` and the exported bundle.

Because the target is pinned, `print()` reports it as `manual`, and the pinned-target abort in `.resolve_rating_target()` (`"rating_target = '…' requires a threshold (MID)"`) is the second of the two no-number gates that refuse a margin question with no margin — the first being `.check_threshold_sides()` (§4.5.1b). Neither offers a value. `.check_threshold_type_gate()`, which *does* offer one, is therefore **not called** when `rating_target` is pinned or when `threshold_sides = "worse_only"`: the copyable hint it builds from `suggest_threshold()` is right for a threshold of clinical importance and wrong for a margin (§4.7a).

#### 4.5.3 Indirectness subdomains (per-PICO; Core GRADE Guide Fig 8-2) [0.7.0]

`indirectness_subdomains` is a data.frame with columns `subdomain`, `target`, `evidence`, `judgment` and (v0.9.0) `rationale`, one row per PICO element. Asking the question per element is Core GRADE 5's; **the questions and answers are the living Core GRADE Guide's Fig 8-2** ("Decision-algorithm for assessing indirectness in core GRADE", chapter 8, online 2025-2026), and one `judgment` code per row encodes that row's whole route through the figure. The subdomain label picks the branch (case-insensitive): `Population`, `Intervention`, `Comparison` or `Comparator`, `Outcome`. Any other label is accepted with the Population / Intervention / Comparison codes and is not drawn on the figure.

| Branch | `judgment` | Fig 8-2 route | Levels down |
|---|---|---|---|
| Population / Intervention / Comparison | `"no_difference"` | differences versus the target? No | 0 |
| | `"similar"` | Yes, and the biological or social factors are sufficiently similar | 0 |
| | `"dissimilar"` | Yes; factors not similar - dissimilar | 1 |
| | `"very_dissimilar"` | Yes; factors not similar - very dissimilar | 2 |
| Outcome | `"similar_definition"` | not a surrogate; criteria and time frames similar to the target | 0 |
| | `"different_definition"` | not a surrogate; they differ | 1 |
| | `"surrogate_very_close"` | surrogate, very close in the causal pathway (the Guide's footnote: some surrogates always represent a patient-important outcome). **Requires `rationale`** (v0.9.0, below) | 0 |
| | `"surrogate_close"` | surrogate, close | 1 |
| | `"surrogate_far"` | surrogate, far | 2 |

An Outcome code on another row, or a Population / Intervention / Comparison code on the Outcome row, **aborts** (`.check_indirectness_answer_element()`): it names a route the figure does not have. Case and separator variants (`"Very dissimilar"`, `"surrogate-far"`) are normalised.

**`rationale` and the "very close" rule [v0.9.0, breaking].** `rationale` is optional on every row, accepted in the data.frame and both list forms, and normalised like `target` / `evidence` (blank or whitespace-only → `NA`). A row answered `"surrogate_very_close"` **must** carry a non-empty `rationale`, or `.check_indirectness_rationale()` aborts with an `rlang` error naming the row. This is a **pmatools convention stricter than Fig 8-2**: neither the Guide nor Core GRADE 5 gives a worked example of a surrogate close enough not to rate down - the figure offers only its footnote definition - while every surrogate the sources do name (bone density, coronary calcification, mitral valve area, calcium and phosphate measures) is rated down once or twice. Not rating down therefore rests on the reviewer's word alone, and the word must be on record; the error names `"surrogate_close"` (rate down once) as the alternative. The code → level mapping is unchanged (`not_serious` with a reason), and legacy-scale answers need no rationale. A given rationale is quoted in the domain notes after its row's route (`"Outcome: surrogate, very close to patient-important outcome (do not rate down) - reason: <text>"`, with any `" | "` in the text turned into `" / "` so `.first_sentence()` keeps the note whole), printed under the answer in `indirectness_table()`, and written into the bundled `analysis.R` by `.indirectness_subdomains_lit()` (the column is left out when no row has one). The normalised tibble's columns are `subdomain`, `target`, `evidence`, `judgment`, `rationale`, `grade_level`.

**Legacy scale (not breaking).** pmatools' pre-Fig-8-2 answers to "Is the evidence sufficiently direct?" - a **pmatools convention** that appears nowhere in Core GRADE - are still accepted on any row with unchanged levels: `"yes"` and `"probably_yes"` 0, `"probably_no"` 1, `"no"` 2 (aliases such as `"Probably No"` normalised). On a Population / Intervention / Comparison row they are drawn on the routes `no_difference` / `similar` / `dissimilar` / `very_dissimilar` (`INDIRECTNESS_LEGACY_TO_PIC`); on the Outcome row the legacy scale never said whether the outcome was a surrogate, so the answer determines no route and the domain notes say so.

The domain judgment defaults to the **worst case across subdomains**. That fold is pmatools': Fig 8-2 draws four parallel branches and does not say how they combine. It is symmetric across the four elements and therefore does not reproduce Core GRADE 5 Table 2's asymmetric likelihood gradient (Population lowest, Outcome highest); the rendered footer says so. A scalar `indirectness` still overrides the fold, and then requires `indirectness_rationale`. The normalised table is returned as `$indirectness_subdomains`; `domain_assessments` keeps its one-row-per-domain schema; the domain notes name each row's route in plain words. `indirectness_table()` (§4.13) renders the table, and the route is recorded as the `flow_path` fact (§5.6, §5.7) - including under an override, because the answers still walked the figure. The scalar, per-study and column-name shapes record no `flow_path`.

#### 4.5.4 One control-arm risk, three arguments [v0.5.1]

`threshold_baseline`, `ois_p0` and `baseline_risk` are three names for the same quantity — the control-arm event rate — consumed by three different calculations:

| Argument | What it does with the number | §|
|---|---|---|
| `threshold_baseline` | converts an absolute (ARD) threshold to the analysis scale | §4.5 |
| `ois_p0` | the control rate the Optimal Information Size is powered from | §5.5 |
| `baseline_risk` | the control rate the Summary of Findings table prints | §4.6 |

**The number is supplied once.** `grade_meta()` resolves the three before any domain runs, in this order:

1. **An argument that was supplied keeps its own value.** Always. An explicitly passed value is never displaced by an inherited one.
2. **An argument left `NULL` takes the first value supplied to any of the others**, in the order `threshold_baseline`, `ois_p0`, `baseline_risk`.
3. **An argument still `NULL` falls back to the pooled control event rate** of the analysis being rated — its own pre-existing default, computed on the low-RoB refit when one happened.

The donation order is not arbitrary. `threshold_baseline` is the risk of the population the decision threshold is about, and the app makes the reviewer confirm it or justify a replacement in writing (`shiny/SPEC.md`, "Control-group risk is a whole number of events"); `ois_p0` is Core GRADE 2's "control group event rate (chosen from the context)"; `baseline_risk` is presentational. So the most deliberate value donates first and the most presentational last.

**The three can legitimately differ, and rule 1 is what protects that.** A Summary of Findings table is routinely drawn against a named risk group — a high-risk stratum, a registry rate for the population the guideline addresses — while the OIS is powered from the trials' own control arms, and an ARD threshold is converted at whichever rate makes the threshold interpretable. Rule 1 means any of the three can be pinned to its own number while the rest share one.

**Only a number in (0, 1) is inherited.** `baseline_risk` accepts the closed interval `[0, 1]`; `threshold_baseline` rejects `0` and `1` outright. Donating an edge value would turn a working call into an abort somewhere else, so it stays where it was put. A **character** `baseline_risk` (`"simple"` / `"metaprop"`) names a computation rather than a value and does not donate at all: each use already performs that computation on the analysis *it* is judging.

**Which one won is recorded, in two places.** `$control_risk` carries `value`, `donor`, `inherited`, `note` and `used` — the number each of the three uses ended up with, after its own pooled default has run, and `NULL` for a use that never needed one (a threshold that was not on the absolute scale, or a continuous outcome); and the sentence in `note` is appended to the **Imprecision** domain notes, so it reaches `summary()`, the Evidence Profile, `grade_report()` and the exported bundle without the reader having to see the call. Nothing is appended when nothing was inherited.

**`export_bundle()` pins all three.** The bundled `analysis.R` emits `threshold_baseline`, `ois_p0` and `baseline_risk` as literals taken from `$control_risk$used`, so the re-run reproduces the rating instead of re-deriving a baseline of its own. Emitting only two of them would let the third inherit on the re-run — visible whenever `baseline_risk` was a pooling method or a named risk group.

**Why three arguments and not one.** Consolidating onto a single `baseline_risk`, with the two calculations that need a *different* number taking an explicit override, remains the destination. It is a breaking rename of three public arguments, and v0.5.1 already carries the breaking rename of the domain judgment vocabulary (`NEWS.md`). Stacking a second migration on one release would cost callers two passes over their scripts for one release's benefit, and the complaint that prompted this — having to pass the same number twice — is a call-site complaint that the mutual fallback answers on its own. The consolidation is deferred, not abandoned; `.resolve_control_risk()` in `R/meta_quantities.R` is where it will land.

**`threshold` and `threshold_scale` interaction (auto-detection table):**

When `threshold_scale = "auto"`:

| `meta_obj$sm` | User input convention | Internal storage |
|---|---|---|
| `"OR"`, `"RR"`, `"HR"`, `"RoM"` | ratio scale (e.g., 1.25, 1.10; below 1 is taken as its reciprocal) | `log(threshold)` (matches `meta_obj$TE`) |
| `"MD"` | raw outcome units (e.g., 3 PHQ-9 points) | `threshold` as-is |
| `"SMD"` | standardized units (e.g., 0.20) | `threshold` as-is |
| `"ARD"` | proportion (e.g., 0.05 = 5%) | `threshold` as-is |

`threshold_scale = "te_scale"` is the escape hatch for power users who want to specify directly on the log scale.

When `threshold` is supplied but auto-detection fails (unrecognized `sm`), the function aborts with a clear error.

**`rob_inflation_threshold` semantics:** the relative inflation

```r
inflation_ratio <- (abs(TE_all) - abs(TE_low)) / abs(TE_low)
```

is not a judgment on its own. By default (v0.6.0) it is read **symmetrically**, as `|inflation_ratio| > rob_inflation_threshold`, and only on the non-dominated branch of Core GRADE Guide Fig 7-2, where it is one way an estimate can shift; since v0.12.0 a shift is "substantially different" only when the test for subgroup differences also has `p < rob_subgroup_alpha` (§5.1 Step 2b). Under the legacy `rob_direction_check = TRUE` it is an input to the zone-based direction check, evaluated only when the shift runs in the bias-favouring direction, on both branches. **§5.1 is authoritative for the whole domain.**

The default lives in one place, `PMA_ROB_INFLATION_THRESHOLD` in `R/domain_rob.R`, which `assess_rob()`, `.flowchart_rob()`, `.assess_bias_direction()` and `export_bundle()`'s fallback all read. It is **0.20** as of v0.5.1 (0.10 up to v0.5.0). Neither Core GRADE 4 nor the Core GRADE Guide quantifies the node this feeds, so the number is a pmatools convention; 0.10 was low enough that the ordinary gap between `TE_all` (usually random-effects) and `TE_low` (always fixed-effect) could clear it on its own.

**`threshold` semantics — Inconsistency (BMJ Core GRADE 3 flowchart):**

> v0.2 keeps the existing BMJ-faithful flowchart from v0.1.0. The only change is that **Step 2's clinical decision boundary uses Threshold** when it is supplied (instead of always using null = 0). Point estimates are classified into zones around ±Threshold; "majority on one side of the clinical Threshold" is interpreted accordingly. I², τ², and Q-test statistics remain supplementary context — they do not drive the judgment. PI is **not** used in the decision logic.

**The flowchart (BMJ Core GRADE 3, Fig 2):**

```
Step 1: Are there important differences in point estimates AND limited CI overlap?
  NO  → judgment = "not_serious"  (do not rate down)
  YES → continue to Step 2

Step 2: Where do the point estimates fall relative to the clinical decision Threshold?
  Majority on one side of Threshold → judgment = "not_serious"  (do not rate down)
  Substantial proportion on opposite sides → continue to Step 3

Step 3: Is the opposite-sided inconsistency explained by a credible subgroup analysis?
  YES → judgment = "not_serious" + note "present subgroups separately"
  NO  → judgment = "very_serious"
```

The "clinical decision Threshold" in Step 2 is **null = 0 by default**, but **±Threshold** when `threshold` is supplied. This is the v0.2 enhancement.

**Three input paths (preserved from v0.1.0):**

**Path A — Scalar override:**

```r
grade_meta(m, inconsistency = "very_serious",
           inconsistency_rationale = "Panel judgment")
# → judgment = "very_serious", auto = FALSE
```

**Path B — Manual flowchart (full BMJ-faithful):**

```r
grade_meta(m,
  inconsistency_ci_diff            = "yes",
  inconsistency_threshold_side     = "majority_one_side"
)
# → judgment = "not_serious"  (Step 2: majority on one side → do not rate down)

grade_meta(m,
  inconsistency_ci_diff            = "yes",
  inconsistency_threshold_side     = "opposite_sides",
  inconsistency_subgroup_explained = "no"
)
# → judgment = "very_serious"

grade_meta(m,
  inconsistency_ci_diff            = "yes",
  inconsistency_threshold_side     = "opposite_sides",
  inconsistency_subgroup_explained = "yes"
)
# → judgment = "not_serious" + note "present subgroups separately"
```

These paths are **unchanged from v0.1.0**.

**Path C — Auto (no flowchart params supplied):**

The algorithm proxies each step from data. **This section was rewritten in v0.5.0 to match `R/domain_inconsistency.R`;** the previous text described a `≥ 0.75` cut-off and a `pct_one_side = (n_above + n_trivial)/k` formula that the code has not used since v0.5.0.

```
Step 1 surrogate:
  ci_diff_yes <- (I² > 30%)          # INCONSISTENCY_I2_CUT
  Core GRADE 3 gives 30% as its only number ("one will seldom see serious
  inconsistency with I2 values <30%") while warning that "the limitations of
  the statistic make such rules problematic". Its actual Step 1 is visual
  ("Core GRADE relies on the visual inspection of forest plots"), so this is
  an automation surrogate; every auto note says so.
  (v0.5.0: raised from 25%, which had no source.)

Step 2 surrogate (3-zone tally, identical shape with and without a threshold):

  M <- threshold_chosen if finite and > 0, else 0
       (threshold_chosen is the SAME value Imprecision rates against:
        ±MID for important-effect / little-to-no-difference targets,
        the null for a non-null-effect target)

  n_above   <- sum(TE > +M)
  n_below   <- sum(TE < -M)
  n_trivial <- k - n_above - n_below          # collapses to 0 when M == 0

  pct_max_zone  <- max(n_above, n_trivial, n_below) / k
  pct_each_side <- min(n_above, n_below) / k

  if (pct_max_zone  >= ZONE_MAJORITY)  → "majority_one_side"    → "not_serious"
  else if (pct_each_side >= OPPOSITE_EACH) → "opposite_substantial" → "very_serious"
  else                                  → "heterogeneous"       → "serious"

  ZONE_MAJORITY = 0.80   # pmatools operationalization; Core GRADE 3 Fig 2
                         # says only "Majority are on one side of threshold"
  OPPOSITE_EACH = 0.20   # pmatools convention; Core GRADE 3's phrase is
                         # "substantial proportion", with no number

Step 3:
  Subgroup credibility cannot be auto-checked. Core GRADE 3 keys it to the
  interaction P value, within-study vs between-study comparison, and a small
  number of direction-specifying a priori hypotheses, assessed with ICEMAN
  (Schandelmaier S, et al. CMAJ. 2020). Supply
  inconsistency_subgroup_explained = "yes" to take the credible-subgroup
  branch. NOTE: Core GRADE 3 says "a conclusion of moderate or high
  credibility warrants the creation of separate PICO questions for each
  subgroup", so the faithful response is to split the analysis, not to keep
  reporting the pooled estimate that this branch lets through.
```

**Auto judgment outputs:**

| Auto path outcome | Auto judgment | Manual flowchart equivalent |
|---|---|---|
| ci_diff_yes = FALSE | `"not_serious"` | `"not_serious"` (same) |
| ci_diff_yes & majority_one_side | `"not_serious"` | `"not_serious"` (same) |
| ci_diff_yes & opposite_substantial | `"very_serious"` | `"very_serious"` (same, modulo Step 3) |
| ci_diff_yes & heterogeneous | `"serious"` | — (no manual counterpart) |

**The opposite-sided branch rates down two levels, and this departs from the source.** Core GRADE 3 (p5–6) says a compelling reason to rate down twice for inconsistency is "sufficiently unusual that it need not concern users of Core GRADE", and v0.5.0 read that as a cap. pmatools no longer does. The branch is not "studies disagree by more than the eye likes"; it is the narrow case where a substantial share of estimates sits **above** the chosen threshold and a substantial share sits **below** it, and no credible subgroup explains the split — the reviewer cannot say which direction the intervention works in. One level would leave a body of evidence at Moderate while the sign of the effect is unresolved, which overstates it. Core GRADE 3 calls the case unusual rather than impossible, and pmatools' 20%-each-side gate is exactly what makes it unusual: the ordinary disagreements land on `heterogeneous`, which still rates down one.

`"heterogeneous"` (a scattered tally with no substantial opposite mass) stays at `"serious"` (−1), and so does every risk-of-bias path — the cap that was removed here was never a general rule.

**Notes content (all signals shown for transparency):**

```
{{#if path_C}}
AUTO Step 1: {{"I2 > 30% → important heterogeneity detected" | "No important heterogeneity (I2 <= 30%) → do not rate down"}}
  + the I² surrogate caveat (visual inspection; "hard and fast rules ... problematic")
AUTO Step 2 ({{threshold_label}}): zone counts (k = {{k}}): above_threshold = {{n_above}},
  trivial = {{n_trivial}}, below_threshold = {{n_below}}. {{decision_note}}
  + the zone-cut-off caveat (80% and 20% = pmatools operationalization)
{{#if opposite_substantial}}
  + "Supply inconsistency_subgroup_explained = 'yes' to override" + the ICEMAN caveat
  + the two-level departure note (.INCONSISTENCY_TWO_LEVEL_NOTE)
{{/if}}
{{/if}}
| I2 = {{i2_pct}}%, tau2 = {{tau2}}, Q p = {{q_p}} (supplementary; not the primary criterion)
```

`{{threshold_label}}` is `"vs ±Threshold = ±{{threshold_internal}}"` when Threshold is supplied, otherwise `"vs null = 0"`.

**`threshold` semantics — Imprecision:**

> **[v0.2 — superseded]** As of v0.5.0 Imprecision follows the Core GRADE 2 Fig 4 flowchart, in which the Optimal Information Size is consulted **only** when the CI does not cross the chosen threshold *and* the effect is implausibly large. **§5.5 is authoritative.** What follows describes only how `threshold` seeds the OIS inputs when that branch is reached.

In `assess_imprecision()`, when no explicit `ois_*` is provided:

- **Binary (v0.5.0): `ois_p1 = ois_p0 * (1 ∓ ois_rrr)`, default `ois_rrr = 0.20`.** The MID is *not* used. (v0.5.1: the sign follows the outcome direction and the observed effect — §5.5, "OIS inputs".) Core GRADE 2 (p6): "For binary outcomes, these involve specifying the acceptable error rates: α (typically 0.05) and β (typically 0.20), the control group event rate (chosen from the context), and **a modest relative risk reduction, typically 20% or 25%**." `ois_p0` is resolved before any domain runs: an explicit value, else whatever `threshold_baseline` or `baseline_risk` supplied, else the pooled control-arm rate (§4.5.4).
- Continuous (MD): `ois_delta = threshold_internal` (raw outcome units) — the same paragraph writes the continuous case out separately and *does* send it to the MID ("by specifying the smallest difference between intervention and control that one would want to avoid missing (ie, the MID)").
- Continuous (SMD): `ois_delta = threshold_internal` as well — the SMD threshold is *already* in standardized units, so it goes into the formula unchanged and the SD that accompanies it is 1 (below). Multiplying delta by the pooled SD and taking `ois_sd = 1` would give the same `n`; the implemented formulation is delta-unchanged, sigma-one.
- Continuous (v0.5.1): `ois_sd = compute_pooled_sd(meta_obj)` when the caller supplies none — **except for SMD, where `ois_sd = 1`, and for RoM (v0.13.0), where it is the coefficient of variation** *(see §5.4 for pooled_SD computation)*. An explicitly supplied `ois_sd` always wins.

**Comparison unit (v0.5.0): participants, not events.** Core GRADE 2 Fig 4 caption: "N=number of participants; OIS=optimal information size"; body: "If the total sample size of all the studies included in a meta-analysis exceeds the OIS, one does not rate down". The auto-computed binary OIS is therefore a target **N** compared against `sum(n.e) + sum(n.c)`; the implied event count is reported in the notes for information. Supplying `ois_events` explicitly still selects an event-based comparison (backward compatible).

If both `threshold` and `ois_*` supplied, `ois_*` wins (`ois_p1` also wins over `ois_rrr`). Notes string indicates source. Since v0.11.0 `ois_rrr = "threshold"` sends the binary case to the threshold after all, by explicit request (§5.5, "OIS inputs").

`threshold` and `threshold_scale` are the **single source of truth** — RoB, Inconsistency, and Imprecision derive their boundary from them. Inconsistency and Imprecision additionally share the *chosen* threshold resolved by the rating target (Core GRADE 3 Fig 2: "Evaluate point estimates of studies **in relation to chosen threshold**"), so a `non_null_effect` target puts both domains on the null.

### 4.6 `sof_table()`

**Full signature as of v0.5.0:**

```r
sof_table(
  x,                                     # pmatools object
  style   = c("gradepro", "bmj"),         # v0.5.0
  palette = c("pastel", "classic"),
  per        = 1000,
  prediction = FALSE,
  follow_up  = NULL,                      # v0.5.0: time frame, BMJ style
  unit       = NULL,                      # v0.5.0: unit of a continuous difference
  convert_smd_to_or = FALSE,
  keep_effect_scale = FALSE,              # v0.6: both presentations in one row
  baseline_risk     = NULL,
  threshold_label   = NULL,
  chinn_invert      = FALSE,              # v0.4: flip SMD sign before Chinn
  label_intervention = "intervention",
  label_control      = "control",
  ...
) -> flextable
```

**`style = "gradepro"` (default).** The v0.1–v0.4 layout. Column headers were renamed in v0.4.0 (breaking for string matching): "Risk with &lt;control&gt;" / "Risk with &lt;intervention&gt;" replaced "Control rate" / "Exp. rate", and the certainty header reads "Certainty of the evidence (Core GRADE series)".

**`style = "bmj"` (v0.5.0).** The BMJ Core GRADE Summary of Findings layout: outcome and follow-up; participants with the study design spelled out; the relative effect with its measure spelled out; a spanning "Absolute effects (95% CI)" block holding control arm, intervention arm and a **Difference** column (e.g. "88 fewer per 1000 (129 fewer to 42 fewer)"); certainty annotated with the domains that pulled it down; and a plain language summary.

**Two-row header [v0.5.1].** The layout has two header rows, but only the three absolute-effect columns actually use both. Every other column — outcome, participants, relative effect, certainty, and the plain language summary when present — is **merged vertically across both rows**, with its label in the top row (a flextable span renders its top-left cell, so a blank top cell would erase the label). Before this the top row left those five cells empty; the header background is one solid navy, so the blanks read as a full-width band with "Absolute effects (95% CI)" floating on it rather than as a heading over three columns. The header is bottom-aligned so the seven column labels share a baseline. The merge survives into the `.docx` as `w:vMerge`, and the spanning row as `w:gridSpan`.

**Plain language summaries** are the **Core GRADE 6 Box 1** statements ("Writing standardised GRADE plain language summaries in summary of findings tables"), carried verbatim. Box 1 supersedes the earlier Core GRADE 2 Table 1 guidance, which it "summarises ... as well as additional guidance related to the null and MID thresholds that are the focus of Core GRADE"; unlike Table 1 it names the direction of the effect on the outcome instead of fixing the wording to "benefit". The statement is selected from **four** inputs: certainty level, `threshold_type`, `rating_target`, and the **sign of the pooled point estimate** (`increases` / `reduces`). An object without `$rating_target` (created before v0.5.0) omits the column rather than guessing, as does an object with no usable direction — Box 1 has no direction-free wording.

**Two further families [v0.5.1], for a margin question.** An equivalence or a non-inferiority rating is not a claim about a direction but a claim about a boundary, and Core GRADE 6 Box 1 has no wording for either. `$plain_language_frame` (or `$threshold_sides == "worse_only"`) selects one of two **pmatools** families whose axis is the threshold zone rather than the direction, and whose every cell is tagged as having no Box 1 counterpart so that it cannot be cited as GRADE wording. §5.5c is the specification: the eighteen cells verbatim, the zone axis, the resolution order, and the rule that a missing zone drops the column.

**Analysis-set footnote.** When the rated analysis is a low-RoB refit (§5.1), the table carries a footnote saying so. `grade_table()` numbers the marker per row, so a table mixing analysis sets says which rows were restricted.

**Arm-level columns for continuous outcomes: removed [v0.6].** A continuous meta-analysis routinely pools endpoint scores together with change-from-baseline scores. The pooled *contrast* survives that; a pooled *control-arm mean* does not, and neither does anything built on one. So a continuous outcome now shows **nothing** in "With control" and "With intervention" unless the Chinn conversion is active, in which case those cells hold the responder rates and only those. The Difference column follows the same rule: for `sm = "SMD"` the standard-deviation string is gone (it restated the Effect column and rested on the same arm means), while for `sm = "MD"` the difference in the outcome's own units **stays**, because that is the pooled contrast itself and mixing endpoint with change scores does not invalidate it.

**Mean difference against the endpoint control arms [0.5.2].** One exception to the paragraph above. When the data carry a `score_type` column (§3.1) and at least one study is marked `"endpoint"`, a **mean difference** row fills the two arm cells again: "With control" is the pooled mean of the control arms of the **endpoint** studies only (inverse-variance weights `n / SD²`, fixed whatever model produced the effect; sample-size weights when a control SD is unusable; studies in `meta_obj$exclude` held out), and "With intervention" is that value plus the pooled MD, its 95% CI the MD's CI shifted by the same value — the control value is treated as fixed. Change-score studies still count in the MD and take no part in the control value, so the objection above does not arise: the reference is one kind of score. Two decimals, no unit (the unit rides on the Difference cell). A footnote states the derivation in both layouts and, in `grade_table()`, names the outcomes it applies to. Without the column, with no endpoint study, and for an SMD (whose difference cannot be added to a mean on the outcome's scale) the cells stay empty as above. Built by `.control_endpoint_reference()` and `.sof_arm_cells()` in `R/sof_table.R`.

**The BMJ Effect cell of a mean-difference row is empty [0.5.2].** In the BMJ layout the Effect column and the Difference column both printed the pooled MD with its CI. The Difference cell keeps it — it sits beside the control and intervention values it is the gap between — and the Effect cell is left blank. The column itself stays, because other rows of the table may need it. Two exceptions keep the Effect cell: a row whose Difference cell is `"-"` (no usable estimate), and a Chinn-converted single-row presentation, whose Effect cell carries the derived odds ratio under the pooled estimate it was derived from. The GRADEpro layout has no Difference column and keeps the MD in Effect.

This also retired a mislabel. `pma_sof_unit()` returns `"standard deviation units"` for an SMD, which is right for the Difference column it was written for; the same value reached the arm cells, where a control mean already re-expressed on the outcome's own scale by the reference SD printed as *"13.89 standard deviation units"*.

The rest of this note describes what those cells held **before v0.6** and is kept because the derivation still governs nothing else in the table. The control cell was the **inverse-variance weighted mean of the control arms** (weights `n / SD²`, the reciprocal of the variance of each control mean) and the intervention cell is that value plus the pooled difference, its interval coming from the pooled difference alone. The control mean is pooled with fixed weights whatever model produced the effect estimate: honouring the parent model's `random` setting would need a τ² for the between-study distribution of arm-level means, a different quantity from the contrast-level τ² that model estimated. An **SMD** is multiplied by the pooled within-arm SD of the control arms (Cochrane Handbook 15.5.3.2) before being added, since SD units cannot be added to a mean on the original scale; on this path — the outcome presented as its effect, `convert_smd_to_or = FALSE` — the Difference column keeps the SMD in SD units and does **not** borrow the outcome's `unit` there. Both derivations are footnoted. In the GRADEpro layout the arm headers fall back to "With control" / "With intervention" when the cells hold means, because the rate wording and the `per` denominator would misdescribe them; **binary tables are byte-for-byte unchanged**. The Chinn dichotomisation keeps its own cells and its own footnote, and takes the Difference column with it (below).

**Per-domain rate-down footnotes [v0.5.1].** `sof_table()`, `grade_table()` (both layouts) and `evidence_profile()` render the structured domain facts of §4.15 as numbered footnotes for the domains that pulled the rating down, with the marker on the certainty cell — after the symbol in the GRADEpro layouts, and beside the domain name inside the BMJ "Due to serious risk of bias [1] …" sentence. In `grade_table()` these continue the same `[n]` register as the per-outcome analysis-set notes and name the outcome they belong to, so one footer never shows two different `[1]`s; the analysis-set and publication-bias sentences keep their existing numbering and wording.

**An overridden domain's footnote states the reviewer's reason [0.5.1].** The footnotes above are built from `domain_facts`, which record what the ALGORITHM found and are not rewritten when a reviewer overrides a judgment — they cannot be. So an override moved the certainty cell and the "Due to …" sentence while the footnote under them went on reciting the automatic reasoning, reading as the justification for a rating it had not produced. `.domain_fact_note()` now leads with the override: *"Publication bias. Rated serious by the reviewer, not by the algorithm: `<rationale>`. The automatic assessment recorded: `<facts>`."* Three rules govern it:

- **The signal is the `"Manual override (<judgment>): <rationale>"` head** that `make_domain_row()` writes, parsed back by `.parse_override_note()` in `R/domain_row.R`, **not** `auto == FALSE`. `auto == FALSE` also means "the reviewer supplied an input the algorithm cannot compute" — an answered `pubias_small_industry`, say — where the flowchart still decided the judgment and the facts still explain it. `auto` is checked as a corroborating guard, so a domain note that merely quotes the phrase does not trigger it.
- **Only the override clause travels**, up to the first `" | "`. Behind that separator is the automatic note, which is flowchart prose written for a reader following the figure and is far too long for a table footer; its numbers are already in the facts.
- **It is not keyed on a domain name.** Every domain can be overridden. `.rated_down_fact_domains()` therefore admits a rated-down domain that carries an override even when it emits no facts at all, which is how **Indirectness** — the one domain with no readable facts, its only fact being the machine-only Fig 8-2 `flow_path` — stopped being able to rate the evidence down and explain nothing.

**Not-reported outcomes.** `sof_table()` **aborts** on a `pmatools_not_reported` (§4.14) with a message pointing at `grade_table()`.

**Citation style [v0.5.1].** Every bibliographic reference pmatools renders — flextable footnotes, the `.docx` header paragraphs of `grade_report()` and `export_bundle()`, and the caveat strings that reach `notes` — is written in one house style: **first author, `et al.`, journal abbreviation, year**. No volume, no pages, no DOI, no URL. The six BMJ 2025 Core GRADE papers defeat the bare form (all Guyatt, all BMJ, all 2025), so a specific paper carries its series number as a prefix — `Core GRADE 4. Guyatt G, et al. BMJ. 2025` — and the series as a whole is `Core GRADE series. Guyatt G, et al. BMJ. 2025`. Both shapes come from the internal `.core_grade_ref()` in `R/house_style.R`, and the disclaimer that follows the series citation on every table is the single constant `.PMA_CORE_GRADE_FOOTNOTE` (`"Reference: … . Not an official GRADE Working Group assessment."`), which replaced eight literals wording it four ways. Short parentheticals that point at a figure rather than a paper — "(Core GRADE 4 Fig 2)", "(Core GRADE 5 Table 2)" — are pointers, not citations, and are unchanged.

**Table typography [v0.5.1].** Every flextable pmatools builds — `sof_table()` (both layouts), `grade_table()` (both layouts), `evidence_profile()`, `indirectness_table()` and the domain-detail table inside `grade_report()` — is set in one family, the internal constant `.PMA_TABLE_FONT` (`"Arial"`). Arial is chosen for the **document**: these tables are built to be dropped into a .docx, where a named face beats a stack the word processor cannot resolve. The Shiny app restyles the *screen* copy to the page font in CSS instead (`shiny/SPEC.md` §4.1); the exported document is unaffected.

**No absolute effect from a control risk of zero (v0.13.0).** With no events in the control arms a ratio cannot be turned into a risk: the absolute cells print `-` and a footnote says so and asks for `baseline_risk`. They used to print "0 per 1,000 (0; 0)" beside treatment arms that had events.

**Studies set aside with {meta}'s `exclude =` are not counted (v0.13.0)** in the number of participants, the optimal information size or the domain weights.

Footer notes are 8pt `#555555`, applied through `.style_table_footer()`. That helper re-applies the family as well as the size and colour, because `add_footer_lines()` creates its rows *after* `font(part = "all")` has run and a new row falls back to flextable's own default (Helvetica) rather than inheriting the table's — so a footer set before v0.5.1 rendered in a different face from the body it annotated. Host applications appending their own notes (`sof_add_notes()`, §4.8) go through the same helper and inherit the same guarantee.

When `convert_smd_to_or = TRUE`:

- Requires `x$outcome_type == "absolute"` and `x$meta$sm %in% c("SMD", "MD")`.
- **An MD is standardized first (v0.13.0).** Chinn's factor applies to an SMD, so the pooled MD and its interval are divided by `compute_pooled_sd(meta_obj)`, and the footnote states the SD used. Fed in raw, a difference of 4 points on a scale with an SD of 8 was read as an SMD of 4. Without usable SDs `sof_table()` aborts (class `pmatools_no_pooled_sd`); `grade_table()` falls back to the unconverted row with the reason footnoted.
- Requires `baseline_risk` numeric in `(0, 1)`.
- Computes:
  ```r
  factor      <- pi / sqrt(3)
  # x$meta is an SMD here; for an MD, TE and bounds are divided by the pooled SD
  log_or      <- x$meta$TE.random       * factor
  log_or_lo   <- x$meta$lower.random    * factor
  log_or_hi   <- x$meta$upper.random    * factor
  or          <- exp(log_or)
  or_lo       <- exp(log_or_lo)
  or_hi       <- exp(log_or_hi)
  p_e         <- baseline_risk * or / (1 + baseline_risk * (or - 1))
  p_e_lo      <- baseline_risk * or_lo / (1 + baseline_risk * (or_lo - 1))
  p_e_hi      <- baseline_risk * or_hi / (1 + baseline_risk * (or_hi - 1))
  ```
- SoF table shows: Outcome, k, N, Risk with &lt;control&gt; (X per `per`), Risk with &lt;intervention&gt; (Y per `per`, [Y_lo; Y_hi]), Effect (SMD ...), Certainty.
- `chinn_invert = TRUE` flips the SMD sign before applying Chinn's formula, so a negative-is-better SMD yields OR > 1 in the dichotomised rate columns. The CI bounds are swapped with the sign, so `or_lower ≤ or_upper` and the reported interval is never backwards.
- Adds a footer note row: *"Continuous outcome dichotomized via Chinn's formula (log OR = SMD × π/√3). &lt;Control&gt; event rate user-specified{{; threshold: <threshold_label>}}."*

**Where the arm labels go (0.5.1).** `label_intervention` / `label_control` are
not only column headers. They are substituted into every footnote sentence that
names an arm: the base note's *"&lt;Intervention&gt; rate (Risk with
&lt;intervention&gt;) = &lt;intervention&gt;-arm event rate…"*, the BMJ base note's
*"…computed from the &lt;control&gt;-arm (baseline) risk…"*, and the Chinn
footnotes' *"&lt;Control&gt; event rate user-specified"*, *"assumed &lt;control&gt;
responder proportion"* and *"OR > 1 = &lt;intervention&gt; better"*. Up to 0.5.1
they stopped at the headers, so one table could name the arms two ways — *Risk
with placebo* over a column and *intervention-arm event rate* in the sentence
describing that column.

Two rules keep free text readable inside a sentence, both in `R/sof_table.R`
and both shared rather than inlined:

- `.arm_label_cap()` raises **only the first character**, because labels are
  what a reviewer typed. `"placebo"` becomes `"Placebo"`; `"CBT-I"` stays
  `"CBT-I"`, which `toupper()` would not have.
- `.arm_subject()` supplies the **subject of a sentence**, which is a different
  job from labelling a column. The package default `"intervention"` is a column
  label — *"OR > 1 = intervention better"* is not a sentence anyone writes — so
  the default falls back to the generic word these footnotes have always used
  (`"treatment"`, or Box 1's `"Treatment"`), and a caller-supplied label
  replaces it. `.sof_row_bmj()` had this rule inline for the Box 1 subject and
  now shares it, so the subject of one sentence cannot drift from another's.

Both rules are no-ops at the defaults, so **a caller that passes no labels gets
byte-identical output to every release before this one** — which is why the
existing default-wording tests are unchanged.

**The three proportions are computed once [v0.6].** `.chinn_rates(meta_obj, baseline_risk, invert)` returns `p1` / `p1_lo` / `p1_hi` and the odds-ratio triple they came from, or `NULL` when any ingredient is missing. Three cells of the row are functions of exactly those numbers — both arm cells and the Difference — and the derived odds ratio comes from the same call, so each of them re-deriving the conversion is how they end up disagreeing after one is edited. `.format_ier_chinn()` is a formatter over it and its output is unchanged.

**The Difference column is an absolute risk difference [v0.6].** On the converted path it reports what the two arm cells differ by, per `per` patients, in the same wording as every other absolute difference in the table: *"472 more per 1000 (393 more to 536 more)"*. It is built from `.difference_string()` with the same arguments the binary branch uses, so the direction words ("fewer" / "more", chosen per value from its own sign), the low-to-high CI ordering and the `per` label are identical for a converted row and a binary one.

Before v0.6 this column kept the pooled estimate in standard deviation units, on the reasoning that the implied risk difference is not the pooled continuous difference. It is not — but the column is headed "Absolute effects (95% CI) — Difference" and sits between two cells reading "300 per 1000" and "772 per 1000", so an SD-unit string there was not an absolute effect and did not subtract to the two numbers beside it. That the difference is derived rather than fitted is a footnote's job, not a reason to print a different quantity.

**The Effect column gains the derived odds ratio [v0.6].** A second line under the pooled estimate: *"Derived odds ratio 1.41 (0.85 to 2.35)"* — `exp(SMD × π/√3)` straight from `.chinn_rates()`, with bounds from the same triple. A second line and not a second column: it is the same pooled estimate read on another scale, and a column would present it as an independent result. Rendered in both layouts, with the layout's own CI separator.

**Why the odds ratio and not the risk ratio.** A risk ratio is `p1 / p0`, which exists only after the assumed control proportion has been laid on top of the formula's output; the odds ratio *is* the formula's output and moves with nothing but the pooled estimate. Printing it puts one fewer assumption between the estimate and the number on the page. The footnote draws the line explicitly: the odds ratio does not depend on the assumed proportion, while the two arm rates and the Difference column's risk difference do.

**It rides UNDER the pooled estimate, never in place of it.** The Effect column's header is built from `meta_obj$sm`, so a cell holding only the derived odds ratio would sit beneath a heading reading "Standardized mean difference (95% CI)" — and the estimate every domain was rated on would be missing from the table that reports the certainty. The single-row and two-row presentations therefore differ in **layout only**: `"responder"` stacks the two lines in one cell, `"both"` puts them on two rows. The content is identical.

**Everything here is DERIVED, and the footnote says so.** `.chinn_note()` states that the derived quantities come from the pooled estimate through Chinn's formula rather than from a fit and carry its logistic latent-variable assumption, and it separates the two kinds: the derived **odds ratio** comes from the formula alone and does **not** move with the assumed control responder proportion, whereas the two arm rates and the Difference column's absolute risk difference do — and it names that proportion. In a combined table the proportion can differ per row, so it is named in the per-row note (§4.9) instead.

**`keep_effect_scale = TRUE` splits the outcome across two table rows [v0.6].** Read only when `convert_smd_to_or = TRUE`. This is the presentation Core GRADE 6 recommends. One outcome stays **one logical row**, rendered as **two table rows** so the two readings can be told apart at a glance:

- the **top** row is the effect on its own scale: the pooled estimate in the Effect cell, the three absolute-effect cells empty (an MD keeps its own-units difference here);
- the **bottom** row is the dichotomised reading: the derived odds ratio, the two responder rates and the per-`per` absolute risk difference;
- the columns that do not split — "Outcome and follow-up", "No of participants", "Certainty of evidence" and "Plain language summary" — are **`vmerge`d** across the pair, so the outcome still reads as one row and its certainty cell is coloured once;
- a rule is drawn between the two rows, in the weight the table already uses for its body borders;
- `"effect"` and `"responder"` stay single-row: the top row alone and the bottom row alone, except that the single-row `"responder"` cell stacks the pooled estimate and the derived odds ratio together (see above — the odds ratio never replaces the estimate).

This must survive `grade_table()`, where a `"both"` outcome sits beside single-row `"effect"` and `"responder"` outcomes and the certainty colouring, the footnote markers and the row striping are all indexed by row. That mix is tested explicitly.

When `convert_smd_to_or = FALSE` (default), behavior is identical to v0.1.0.

**The conversion is a presentation, not a rating input.** `convert_smd_to_or` and `keep_effect_scale` reach `sof_table()` and `grade_table()` and nothing else — `grade_meta()` never sees them, and Imprecision is rated on the SMD/MD against `threshold_cont` whichever way they are set. Both package defaults are and stay `FALSE`; as of the Shiny app's `input$sof_presentation` radio the app default matches them, where the app previously defaulted the conversion on.

**Per-row, in a combined table [v0.5.1, five fields as of v0.6].** `sof_table()` takes the arguments above, which is right for a table of one row. `grade_table()` — the only Summary of Findings a multi-outcome bundle carries — reads the same five **per row** off each rated object's `"pmatools_display"` attribute (§4.8, `PMATOOLS_RESPONDER_FIELDS`), so one continuous outcome can be shown as responders, another as both that and its own scale, a third as its effect alone, and a binary one is untouched. A `keep_effect_scale` row and an unconverted row share the same columns without either changing what the other prints. They ride on the attribute rather than in `grade_meta_multi()`'s `common` / `per_outcome` because `grade_meta()` takes none of them and its own `baseline_risk` means the control-arm event rate, not the proportion of control patients who respond. Details in §4.9.

### 4.7 `chinn_smd_to_or()` [new helper, exported]

```r
chinn_smd_to_or(
  smd,
  ci_lower = NULL,
  ci_upper = NULL
) -> list(or, or_lower, or_upper, factor)
```

`factor = pi / sqrt(3)`. NA propagation: any NA input yields NA output for that position.

### 4.7a `suggest_threshold()` [new helper, exported]

```r
suggest_threshold(meta_obj) -> list(threshold_user, threshold_scale, source,
                                    [threshold_absolute], [threshold_ratio]) | NULL
```

Returns a conventional default Threshold for the given `{meta}` object based on `meta_obj$sm`. See §5.4 for the table. Returns `NULL` when `sm` is unrecognized.

For `sm = "MD"`, calls `compute_pooled_sd()` internally and returns `0.20 * sd_pooled`.

**It offers nothing for an equivalence or a non-inferiority margin, and is unchanged by `threshold_sides` [v0.5.1].** The signature still takes only a `{meta}` object, and deliberately: teaching it the four clinical questions of §4.5.1b would put those questions inside the package, and it has a second caller — `.check_threshold_type_gate()` builds its copyable hint from it — that must keep working exactly as it does. What a margin needs is not a value derived from the analysis but a value taken from the protocol, so the package offers **no placeholder for either margin question** and both gates that refuse one (`.check_threshold_sides()`, `.resolve_rating_target()`) abort **with no number in the message**. `PMA_NO_MARGIN_PLACEHOLDER` in `R/domain_imprecision.R` holds that sentence once, cited by both gates, so a host application can print the same reason it does.

### 4.7b `compute_pooled_sd()` [new helper, exported]

```r
compute_pooled_sd(meta_obj) -> numeric
```

Returns the sample-size-weighted pooled standard deviation across studies. Required input: `meta_obj` from `metacont()` with `sd.e` and `sd.c` available. Falls back to `weighted.mean(seTE * sqrt(n_total / 4), n_total)` (exact for a mean difference with equal arms; v0.13.0) when arm-level SDs are missing.

### 4.7c `format_effect()` [helper, exported]

```r
format_effect(
  meta_obj,                  # meta object (run_ma(), metabin(), metacont(), ...)
  outcome_type,              # "relative" (ratio measures) | "absolute"
  prediction = FALSE
) -> chr(1)
```

The **exact** string `sof_table()`, `grade_table()` and `grade_report()` put in their Effect column: `sprintf("%s %.2f (%.2f; %.2f)", sm, est, lo, hi)`, e.g. `"RR 0.55 (0.38; 0.79)"`. Exported so a caller building its own view of the same analysis renders the effect to the same wording and precision instead of re-deriving it.

- `outcome_type == "relative"` **and** `sm %in% c("RR", "OR", "HR", "IRR")` → estimate and CI are exponentiated. Any other combination is printed as-is, with `"Effect"` substituted for a `NULL` `sm`.
- Model selection follows the object: random-effects pool when `meta_obj$random` is `TRUE`, else the common-effect pool, with a fallback to the other model when the preferred one was not fitted (a finite scalar `est` is the test).
- `prediction = TRUE` appends `"\nPrI (lo; hi)"` when the object carries a prediction interval, exponentiated under the same rule.
- No usable pooled estimate → `"NR"`.

`.format_effect()` remains as an internal alias so existing call sites in `sof_table.R`, `grade_table.R` and `grade_report.R` did not move. `sof_bmj.R` has its own `.format_effect_bmj()`, which spells the measure out ("Odds ratio 2.33 (1.66 to 3.26)") and is **not** this function.

### 4.8 `export_bundle()` — S3 generic

As of v0.5.0 `export_bundle()` is an **S3 generic** dispatching on its first argument, which is named `x`:

```r
export_bundle(x, ...)

# methods
export_bundle.meta(x, grade, ...)          # single-outcome flat layout  (§4.8.2)
export_bundle.pmatools(x, ...)             # convenience: x$meta + x     (§4.8.2)
export_bundle.pmatools_set(x, ...)         # multi-outcome layout        (§4.8.3)
export_bundle.default(x, ...)              # abort "must be a meta object"
```

`export_bundle.pmatools(g)` is the unambiguous single-argument form: the `pmatools` object knows which meta object it rated (the low-RoB refit, when one happened), so it passes `x$meta` on.

#### 4.8.1a Legacy `ma =` calls

Before v0.5.0 the first formal was named `ma`. Positional calls are unaffected. A **named** legacy call is intercepted by the generic itself, which reassigns `ma` to `x` and re-dispatches:

```r
export_bundle(ma = m, grade = g, output_dir = d)   # works; warns
```

The deprecation warning is raised with `rlang::warn(.frequency = "once", .frequency_id = "export_bundle_ma_arg")`, so it appears once per session. **Do not rely on this path in new code**; it will be removed. Callers outside this repository (notably the Shiny app) are the reason it exists.

#### 4.8.2 Single-outcome layout (`meta` / `pmatools` methods)

```r
export_bundle(
  x,                                      # meta object (from run_ma)
  grade,                                  # pmatools S3 object (from grade_meta)
  output_dir   = ".",
  bundle_name  = "pmatools_results",
  include      = c("data", "script", "results",
                   "forest", "forest_full", "forest_rob", "funnel",
                   "funnel_trimfill", "pubias_missing_forest", "grade_table"),
  style        = c("bmj", "gradepro"),     # v0.5.1; same default as the set method
  per          = 1000,
  prediction   = FALSE,
  follow_up    = NULL,                     # v0.5.1: time frame, BMJ style
  unit         = NULL,                     # v0.5.1: unit of a continuous difference
  sof_notes    = NULL,                     # v0.5.1: extra footnotes for sof_table.docx
  convert_smd_to_or = FALSE,
  baseline_risk     = NULL,
  threshold_label   = NULL,
  chinn_invert      = FALSE,
  other_text        = NULL,               # "Other considerations" for evidence_profile()
  other_downgrade   = 0L,
  data              = NULL,               # canonical long tibble; else reconstructed
  grade_args        = NULL,               # origin-tracked specs (§4.8.1)
  ma_args           = NULL,
  forest_display    = NULL,               # named list passed to plot_forest()
  rob               = NULL,               # per-study labels; required for "forest_rob"
  forest_display_rob = NULL,
  rare               = NULL,              # pma_rare_meta from run_rare_ma()
  rare_forest_display = NULL,
  pubias_missing_df  = NULL,              # studies with unavailable results
  ...
) -> chr (path to .zip)
```

Note the shape change from v0.2: display arguments are passed as the named lists `forest_display` / `forest_display_rob`, not as `forest_args` / `funnel_args`.

**`sof_notes` (v0.5.1).** Extra footnote lines for the bundled Summary of Findings table, appended by the exported `sof_add_notes(x, notes)` after the table's own footnotes and in the same 8pt grey styling, then rendered into `analysis.R` as a `sof_add_notes()` call so the script reproduces the annotated table. `NULL`, `NA` and empty entries are dropped, and a bundle with no usable note renders no call at all. The `pmatools_set` method takes the same argument for `summary_of_findings.docx`. Neither applies it to the certainty appendix (`grade_report()` has no notes hook). Its purpose is annotations pmatools cannot derive — a host application's rare-event alert, a scope caveat, a registration number — which previously forced such callers to write the .docx themselves outside the bundler.

**`style` (v0.5.1).** Forwarded to `sof_table()` for `sof_table.docx` and to `grade_report()` for the certainty appendix — one layout per ZIP — and rendered into the generated `analysis.R`, so re-running the script reproduces the layout that was exported rather than the `sof_table()` default. `follow_up` / `unit` are the BMJ layout's presentation arguments (§4.6); each falls back to the field of the same name on the rated object, which is where `grade_meta_multi()` stores it. The default is `"bmj"`, matching §4.8.3: **both bundle methods** default to the Core GRADE layout, while `sof_table()` and `grade_table()` themselves keep `"gradepro"`. Before v0.5.1 this method had no `style` and always wrote GRADEpro.

**ZIP contents — flat, no sub-directories** (only the requested `include` items appear):

```
{bundle_name}.zip
├── data_long.csv
├── analysis.R
├── results.txt
├── forest_plot.pdf                     (width = max(7, 3 + 0.3*k)); the rated analysis, the refit after one (v0.12.0)
├── forest_plot_full.pdf                "forest_full"; after a low-RoB refit only, titled as the sensitivity analysis (v0.12.0)
├── forest_plot_rob.pdf                 "forest_rob"; needs `rob`
├── funnel_plot.pdf
├── funnel_trimfill.pdf                 "funnel_trimfill"
├── pubias_missing_forest.pdf           "pubias_missing_forest"; rendered only when k >= 10
├── grade_table.docx                    SoF table (single outcome → 1 row)
├── indirectness_table.docx             when subdomain judgments were recorded
├── rare_event_diagnostics.csv          when `rare` is supplied
├── rare_event_method_table.csv         when `rare` is supplied
└── rare_event_method_forest.pdf        when `rare` is supplied
```

**Plots are PDF only (v0.5.1).** Every plot used to ship twice, as a PDF and as a
raster PNG of the same figure. The PNG was the lower-fidelity copy of the two and
nothing in the bundle referenced it, so it doubled the plot count for no reader who
could not open the PDF. The generated `analysis.R` writes PDF only for the same
reason.

A renderer that fails warns and is skipped rather than aborting the whole bundle.

**After a low-RoB refit the bundle presents the refit (v0.12.0).** `forest_plot.pdf`, the funnel plots and the missing-results forest draw `grade$meta` whatever `x` the caller passed (the Shiny app passes the all-studies analysis); the all-studies analysis appears only as `forest_plot_full.pdf`, titled "<outcome> (all studies) - Sensitivity analysis including high risk of bias studies", in `results.txt` when `x` is the all-studies analysis (its first block, whose heading then carries the same label, followed by the rated analysis as the second block; with `x` the refit there is no all-studies block), and in `forest_plot_rob.pdf`, which is the RoB judgment's own evidence and needs every study. The bundled `analysis.R` plots the same way. Before v0.12.0 every plot drew `x`.

#### 4.8.3 Multi-outcome layout (`pmatools_set` method)

```r
export_bundle(
  x,                                      # pmatools_set from grade_meta_multi()
  output_dir  = ".",
  bundle_name = "pmatools_results",
  include     = c("data", "script", "results", "forest", "forest_full",
                  "forest_rob", "funnel", "funnel_trimfill",
                  "pubias_missing_forest", "sof", "evidence_profile",
                  "indirectness", "readme"),
  style       = c("bmj", "gradepro"),      # as of v0.5.1 the meta method matches this default
  per         = 1000,
  prediction  = FALSE,
  rob         = NULL,                      # named list by outcome, or one vector for all
  forest_display      = NULL,
  forest_display_rob  = NULL,
  rare                = NULL,              # pma_rare_meta from run_rare_ma()
  rare_forest_display = NULL,
  pubias_missing_df   = NULL,
  other_text      = NULL,
  other_downgrade = 0L,
  label_intervention = "intervention",
  label_control      = "control",
  ...
) -> chr (path to .zip)
```

**ZIP contents — hierarchical:**

```
{bundle_name}.zip
├── summary_of_findings.docx      rows in set$order
├── summary_of_findings.csv       the same table as plain text
├── evidence_profile.docx         one profile per outcome, one per page
├── analysis.R                    multi-outcome reproducibility script
├── data_long.csv                 every outcome
├── README.txt                    outcome order and per-outcome analysis sets
└── outcomes/
    ├── 01_<slug>/
    │   ├── forest_plot.pdf                 the analysis actually rated
    │   ├── forest_plot_full.pdf            only when a low-RoB refit happened
    │   ├── forest_plot_rob.pdf             only when RoB labels are known
    │   ├── funnel_plot.pdf
    │   ├── funnel_trimfill.pdf             "funnel_trimfill"; only when k >= 10
    │   ├── pubias_missing_forest.pdf       "pubias_missing_forest"; only when k >= 10
    │   ├── results.txt
    │   ├── data_long.csv                   this outcome only
    │   ├── evidence_profile.docx
    │   ├── indirectness_table.docx         only when subdomains were recorded
    │   ├── rare_event_diagnostics.csv      when this outcome carries a `rare` fit
    │   ├── rare_event_method_table.csv     "
    │   └── rare_event_method_forest.pdf    "
    └── 02_<slug>/ ...
```

Directory names carry the set order as a zero-padded numeric prefix. A non-ASCII outcome name falls back to `outcome_NN`, so the ZIP stays portable.

**A one-outcome set gets the same tree**, with a single `outcomes/01_<slug>/`. There is no flat fallback: the layout a reader learns from one bundle is the layout of the next.

**Per-outcome display arguments [v0.5.1].** `rob`, `forest_display`, `forest_display_rob`, `rare`, `rare_forest_display` and `pubias_missing_df` describe **one analysis**. A set built by `grade_meta_multi()` in one call can answer for all of them at once; a set assembled outcome by outcome (which is what the Shiny app does) cannot. Such a caller attaches them to each rated object as the `"pmatools_display"` attribute — a named list holding any of `forest_display`, `forest_display_rob`, `rare`, `rare_forest_display`, `pubias_missing_df` — and this method reads them per outcome, falling back to the argument of the same name for an outcome that carries none. The same arrangement already lets `follow_up` / `unit` differ per row (§4.6, `.display_arg_from_outcomes()`).

The same attribute also carries **how a continuous outcome is presented** in `summary_of_findings.docx` / `.csv`: `convert_smd_to_or`, `keep_effect_scale`, `baseline_risk`, `threshold_label` and `chinn_invert`, each the `sof_table()` argument of the same name (`PMATOOLS_RESPONDER_FIELDS`). `grade_table()` reads them per row (§4.9). They are not `grade_meta_multi()` arguments: `grade_meta()` takes none of them, and its own `baseline_risk` is a different quantity.

An unrecognised name in the attribute **aborts**, and so does an attribute that is not a fully named list. A misspelt field is read by nothing, so the artifact it was meant to shape would be written as if it had never been supplied — the same silent-drop failure `grade_args` name checking exists to prevent (§4.8.1).

Because the presentation rides on an attribute and `grade_meta_multi()` cannot restore it, the generated multi-outcome `analysis.R` carries an explicit re-stamp block — one `attr(set$outcomes[[…]], "pmatools_display") <- list(convert_smd_to_or = TRUE, …)` per converted outcome, emitted after `set_primary()` and before `grade_table()`. Without it the script would reproduce every number of the exported table except how its continuous rows are presented. The block is absent from a set with no converted outcome, so an ordinary bundle's script is byte-for-byte what it was.

`other_text` / `other_downgrade` follow the same rule without an attribute: an outcome carrying its own `$other_text` (a non-blank single string) or `$other_downgrade` uses it for its own evidence profile, in the per-outcome directory and in the combined `evidence_profile.docx`, and the set-wide argument applies only to the outcomes that carry none.

**Arm labels reach the script too.** `label_intervention` / `label_control` name the review's own arms in `summary_of_findings.docx` — the `With <control>` / `With <intervention>` column headers, the plain-language subject, and, as of 0.5.1, the footnotes below the table (§4.6) — so the generated `analysis.R` renders them onto its `grade_table()` call. Without them the script rebuilt every number of the shipped table and printed the three generic strings instead. A label left at its `grade_table()` default (`"intervention"` / `"control"`) is omitted from the generated call, so an ordinary bundle's script is byte-for-byte what it was; a non-default label is rendered with `deparse()`, which survives the apostrophe in free text such as `"clinicians' usual care"`. The single-outcome method has no such arguments — it calls `sof_table()` with the defaults — so its script and its table cannot disagree, and `inst/templates/analysis_script.R.tpl` therefore carries no label placeholder.

**Rare-event artifacts are gated on the outcome having a `rare` fit, not on `include`** — the same rule as the flat layout. `include` cannot answer "were this outcome's events rare enough to have been re-analysed?".

The generated `analysis.R` gains a `# ----- 2b. Rare-events outcomes -----` block for each such outcome: it re-runs `run_rare_ma()` on that outcome's rows and substitutes the primary fit into `ma_list` before anything is rated. `run_ma_multi()` pools with `run_ma()`, which drops a double-zero study, so without the block the script would silently rate a different analysis than the one in the bundle. The block is absent from a set with no rare outcome, so an ordinary bundle's script is byte-for-byte what it was.

**`analysis.R` template** (rendered via `glue` from `inst/templates/analysis_script.R.tpl`; the multi-outcome bundle uses `inst/templates/analysis_script_multi.R.tpl`, which re-issues the `run_ma_multi()` / `grade_meta_multi()` / `reorder_outcomes()` / `set_primary()` calls with the arguments actually used).

Both rendered scripts are **syntax-checked with `parse()` before they are written**. If the check fails the script is omitted with a warning and the rest of the bundle still ships.

> **[v0.2 — superseded]** The skeleton below shows the shape only. The real template renders every v0.4/v0.5 argument as well: the domain rationales, the rating-target override and its rationale, `threshold_type`, `require_threshold`, the risk-of-bias settings (`rob_some_concerns`, `rob_overrides`, `rob_override_rationale`, `rob_dominant_threshold`, `rob_refit`), and the full `indirectness_subdomains` table. The template file is authoritative, not this listing.

```r
# pmatools auto-generated reproducibility script
# Generated: {{timestamp}}
# pmatools version: {{pmatools_version}}

library(pmatools)

data <- ingest_data("data_long.csv", format = "long")

ma <- run_ma(
  data,
  outcome_type = "{{outcome_type}}",
  sm           = "{{sm}}",
  method       = "{{method}}",
  method.tau   = "{{method_tau}}",
  random       = {{random}},
  common       = {{common}},
  hakn         = {{hakn}},
  prediction   = {{prediction}},
  incr         = {{incr}}{{subgroup_arg}}
)

g <- grade_meta(
  ma,
  study_design            = "{{study_design}}",
  rob                     = {{rob_expr}},
  rob_dominant_threshold  = {{rob_dom_threshold}},
  indirectness_dominant_threshold = {{indirectness_dom_threshold}},
  rob_inflation_threshold = {{rob_inf_threshold}},
  small_values            = {{small_values_expr}},
  indirectness            = "{{indirectness}}",
  outcome_type            = "{{ois_outcome_type}}",
  threshold               = {{threshold_expr}},
  ois_p0                  = {{ois_p0_expr}},
  ois_p1                  = {{ois_p1_expr}},
  ois_rrr                 = {{ois_rrr_arg}},
  ois_delta               = {{ois_delta_expr}},
  ois_sd                  = {{ois_sd_expr}},
  pubias_small_industry   = "{{pubias_small_industry}}",
  pubias_funnel_asymmetry = {{pubias_funnel_expr}},
  pubias_unpublished      = {{pubias_unpub_expr}},
  rare_flow               = {{rare_flow_arg}},
  rare_one_arm_total_zero = {{rare_one_arm_zero_arg}},
  rare_method             = {{rare_method_arg}},
  outcome_name            = "{{outcome_name}}"
)

print(g)
plot_forest(ma, title = "{{outcome_name}}")
plot_funnel(ma)

ft <- sof_table(g, per = {{per}}, prediction = {{prediction_sof}}{{convert_args}})
print(ft)

grade_report(
  outcomes    = list("{{outcome_name}}" = g),
  primary     = "{{outcome_name}}",
  format      = "docx",
  output_dir  = ".",
  output_file = "grade_appendix"
)
```

`{{...}}` placeholders are substituted by `glue::glue()` from a list constructed in `export_bundle()`. NULL-valued slots become `NULL` literal in the rendered script. `subgroup_arg` is `""` if no subgroup, otherwise `,\n  subgroup = "<col>"`.

#### 4.8.1 Argument origin tracking (for analysis.R faithfulness)

To produce an `analysis.R` that faithfully reflects what the user did in Shiny, every `grade_meta()` argument must be expressible as one of **four** "origin types":

| Origin | Source | analysis.R rendering |
|---|---|---|
| `"null"` | unset | literal `NULL` |
| `"scalar"` | typed value (string or number) | quoted/unquoted literal (`"some"`, `0.10`) |
| `"column"` | per-study vector from data | column reference (`data$rob`) |
| `"vector"` | literal vector typed or built in the UI | deparsed `c(...)` literal |

**Any other value aborts.** An unrecognised origin used to fall through and render the argument as `NULL`, which silently produced a reproducibility script that did not reproduce the analysis. Since v0.5.0 `export_bundle()` aborts with a message naming the bad origin and listing the accepted ones. Callers that build `grade_args` programmatically must therefore keep the origin vocabulary in sync with this table.

Named vectors are a special case: the `"vector"` rendering drops names, which would silently break `rob_overrides` / `rob_override_rationale` (both keyed on `studlab`). Those arguments are rendered with their names preserved.

The Shiny app stores each argument in its `state` as a list with origin metadata:

```r
state$grade_args <- list(
  rob          = list(value = rob_vec,  origin = "column", col = "rob"),
  indirectness = list(value = "no",      origin = "scalar"),
  threshold       = list(value = 0.20,      origin = "scalar"),
  threshold_scale = list(value = "auto",    origin = "scalar"),
  ois_p0       = list(value = 0.25,      origin = "scalar"),
  ois_events   = list(value = NULL,      origin = "null"),
  small_values = list(value = "undesirable", origin = "scalar"),
  ...
)
```

`export_bundle()` accepts this richer structure (or falls back to inferring origin if a plain meta/grade object is passed) and renders via:

```r
ARG_LIT_ORIGINS <- c("null", "column", "scalar", "vector")

.arg_lit <- function(spec) {
  if (is.list(spec) && !is.null(spec$origin)) {
    origin <- spec$origin
    if (length(origin) != 1L || !is.character(origin) ||
        !origin %in% ARG_LIT_ORIGINS) {
      rlang::abort(...)                      # names the bad origin; see §4.8.1
    }
    if (origin == "null")   return("NULL")
    if (origin == "column") return(paste0("data$", spec$col))
    if (origin == "scalar") { ... }          # quoted/unquoted literal
    if (origin == "vector") { ... }          # deparsed c(...)
  }
  # Plain value (CLI callers who never set grade_args): best-effort literal.
}
```

CLI users (who never set `grade_args` explicitly) get a best-effort fallback from the arguments recorded on the object (`$supplied_args`, v0.13.0): scalars are quoted, vectors are deparsed as literal `c(...)`, and an argument that was not supplied is written as `NULL`, never as the string `"NULL"`. After a low-RoB refit the bundle ships all studies, because the script redoes the refit; a study set aside with {meta}'s `exclude =` is left out. The Shiny path always gets the cleanest output via origin tracking.

**`results.txt`** contains:

```
================================================================
pmatools analysis - generated {{timestamp}}
Outcome: {{outcome_name}}
================================================================

[ Meta-analysis summary{{ - <analysis set>}} ]
{{summary(ma) text}}

{{[ Meta-analysis summary - low risk of bias studies only (K of N studies; rated below) ]
{{summary(grade$meta) text}}}}

================================================================
[ Certainty assessment (Core GRADE series) ]
================================================================

{{print(g) text}}

[ Domain notes ]
- [{{domain}}] {{note}}          # one line per domain with a note
```

**Analysis-set heading [v0.5.1].** Without a low-RoB refit (§5.1) the heading is the bare `[ Meta-analysis summary ]`, unchanged. When `grade$rob_refit` is `TRUE` the heading **names the analysis set**, because an unqualified heading let a reader take a pooled estimate from the top of the file that the certainty assessment below it was not computed on:

| `ma` is | Heading suffix |
|---|---|
| the rated (refitted) analysis | `- low risk of bias studies only (K of N studies; rated below)` |
| the all-studies analysis (`grade$meta_full`) | `- all studies (N studies; NOT the analysis rated below) - Sensitivity analysis including high risk of bias studies` (the last clause v0.12.0) |
| neither | `- analysis as supplied (NOT the analysis rated below)` |

and when `ma` is **not** the rated analysis, the rated one is printed below it as a **second, separately headed block**, so the file always contains the analysis the certainty rating was made on. Two meta objects count as the same analysis set when their `k` and `studlab` match (`.same_analysis_set()`); the refit rebuilds the object, so `identical()` is too strict.

### 4.9 `grade_table()` and `grade_report()`

```r
grade_table(
  outcomes,                               # named list of pmatools objects, OR a pmatools_set
  primary      = NULL,
  style        = c("gradepro", "bmj"),
  palette      = c("pastel", "classic"),
  show_domains = TRUE,
  per          = 1000,
  prediction   = FALSE,
  follow_up    = NULL,
  unit         = NULL,
  label_intervention = "intervention",
  label_control      = "control"
) -> flextable

grade_report(
  outcomes,                               # named list, OR a pmatools_set
  primary      = NULL,
  palette      = c("pastel", "classic"),
  style        = c("gradepro", "bmj"),
  format       = "docx",                  # any of "docx", "html", "pdf", "md"
  output_dir   = getwd(),
  output_file  = "grade_report",
  title        = "Certainty of Evidence Assessment (Core GRADE series)",
  show_domains = TRUE,
  per          = 1000,
  prediction   = FALSE,
  label_intervention = "intervention",
  label_control      = "control"
) -> chr (paths to written files)
```

**`grade_report()` threads the arm labels into BOTH output branches [0.5.1].** It has accepted `label_intervention` / `label_control` since they existed and passed them into `grade_table()` for `format = "docx"`, but the markdown branch never received them: `.md_sof_table()` built its arm headers from literals, so `format = "md"` printed *"Control rate (per 1,000)"* and *"Intervention rate (per 1,000)"* over the numbers of a review that had named its arms. It now builds them from the labels, capitalised by `.arm_label_cap()` (§4.6). Output at the defaults is unchanged.

Passing a `pmatools_set` uses the set's `order` for the row order and its `primary` for grouping; the named-list API is unchanged. In the BMJ style, per-outcome `follow_up` / `unit` recorded by `grade_meta_multi()` are picked up automatically, and a table mixing effect measures keeps a generic Effect header plus a footnote pointing at the per-cell measure names.

**Presenting a continuous outcome as a proportion of responders, per row [v0.5.1].** `grade_table()` has no `convert_smd_to_or` argument, because the answer is not one per table. It reads `convert_smd_to_or`, `keep_effect_scale`, `baseline_risk`, `threshold_label` and `chinn_invert` off each rated object's `"pmatools_display"` attribute (§4.6, §4.8) and applies them **row by row**, in both layouts. A converted row's two arm columns hold the dichotomised rates with the same `.format_cer()` / `.format_ier_chinn()` numbers `sof_table()` produces, marked `*`; its Difference column holds the per-`per` risk difference between them and its Effect column the pooled estimate with the derived odds ratio under it, again identical to `sof_table()`'s. A row asking for `keep_effect_scale` takes two table rows, with everything that does not split merged over the pair. In the GRADEpro layout a responder-only row counts as a *rate* row for the arm-header vote, since its cells hold event rates again.

A `keep_effect_scale` row behaves exactly as it does in `sof_table()`: two lines per arm cell, two lines in the Difference cell, the measure-neutral arm headers, the arm-derivation footnote written for it after all, and the responder-only degradation with its own reason keyed to the row. Rows presented differently share the columns without either changing what the other prints — a `keep_effect_scale` row next to an unconverted row leaves the unconverted row's Effect, Difference and arm cells byte-for-byte what a table of that row alone would print.

The `*` footnote explaining Chinn's formula is written **once when at least one row used the conversion, and not at all when none did**. It omits the direction, the assumed responder proportion and the threshold that `sof_table()`'s single-row version weaves in, because a combined table can hold rows converted in opposite directions, against different proportions and different thresholds; each converted row states its own on a following line keyed by outcome name (`[Depression] Responder presentation: OR direction inverted (OR > 1 = treatment better). Assumed control responder proportion: 0.3. Threshold definition: …`), the same shape as the per-outcome publication-bias sentences of the same footer. A `keep_effect_scale` row adds that its arm columns hold two scales.

**A row that cannot be converted falls back; it does not take the table down.** `sof_table()` **aborts** when `convert_smd_to_or = TRUE` and the summary measure is not SMD/MD or `baseline_risk` is not in (0, 1) — its table *is* that row, so with the conversion refused there is nothing left to render, and that behaviour is unchanged. In `grade_table()` the same conditions (plus a missing pooled estimate) leave the row in its **unconverted** presentation and add the reason to the numbered per-row register, so the marker sits on the outcome name: *"The responder presentation was asked for but could not be applied: …. This row shows the unconverted presentation instead."* One outcome must not cost the reviewer the whole document. A row can therefore carry more than one `[n]` marker — the analysis-set note and this one — and `disp()` renders them as `Mortality [1][2]`.

An unrecognised name in the attribute **aborts**, in `grade_table()` as in `export_bundle()`, so the on-screen preview and the exported table agree about what is legal.

`summary_of_findings.csv` resolves the presentation through the same helper as the `.docx`, so the two cannot disagree, and the generated `analysis.R` re-stamps the attribute onto the set it rebuilds (§4.8).

`print.pmatools()` / `summary.pmatools()` are unchanged apart from also reporting `$rating_target` and any low-RoB refit.

### 4.10 Multi-outcome workflow [v0.5.0]

```r
run_ma_multi(
  data,                     # canonical long tibble with an `outcome` column
  outcomes     = NULL,      # NULL -> every outcome present, in first-seen order
  sm           = NULL,      # single value, or named by outcome
  outcome_type = NULL,      # single value, or named by outcome
  ...                       # forwarded to run_ma()
) -> named list of meta objects

grade_meta_multi(
  ma_list,                  # named list from run_ma_multi()
  common      = list(),     # grade_meta() arguments shared by every outcome
  per_outcome = list(),     # keyed by outcome name; overrides `common`
  data        = NULL,
  primary     = NULL
) -> pmatools_set

reorder_outcomes(set, order)     -> pmatools_set   # `order` must list every outcome exactly once
set_primary(set, primary)        -> pmatools_set   # NULL clears the primary set

add_not_reported(                                   # v0.5.1; see §4.14
  set, outcome_name,
  follow_up = NULL, reason = NULL,
  label     = "Not reported",
  after     = NULL
) -> pmatools_set
```

Because `sm` and `outcome_type` may be named by outcome, binary and continuous outcomes can share one session.

`run_ma()` itself is unchanged and still **aborts** on data holding more than one outcome; `run_ma_multi()` is the only supported way to batch.

**Failure semantics.** An outcome that fails is recorded as `NULL` with a warning so the rest of the batch completes — **except** the two entry gates, whose aborts (condition classes `"pmatools_threshold_gate"`, §4.5.1, and `"pmatools_direction_gate"`, §4.5.1a) are re-raised unchanged. Both describe an argument the whole batch was called with, not a property of one outcome's data.

### 4.11 The `pmatools_set` class [v0.5.0]

A list with at least:

| Field | Contents |
|---|---|
| `$outcomes` | named list of `pmatools` objects (a failed outcome is `NULL`) |
| `$order` | character vector: display order, every outcome exactly once |
| `$primary` | character vector: primary outcomes (possibly empty) |
| `$data` | the long-format data the set was built from, when available |

`print()` and `summary()` methods list each outcome's certainty, rating target and analysis set; a low-RoB refit is called out per outcome, and a set mixing analysis sets says so. `grade_table()`, `grade_report()` and `export_bundle()` all accept the set directly.

As of v0.5.1 an element of `$outcomes` may also be a `pmatools_not_reported` (§4.14). Such an element is printed as `<not reported>` in place of certainty with `-` for the rating target and analysis set, and is **excluded from the "analysis sets differ" test** — "not reported" is not an analysis set, and must not make a homogeneous set look mixed.

### 4.12 Rare-event methods and additional plots

Exported but not specified in detail here; see the roxygen pages. They predate this section and their signatures are authoritative in the code:

`run_rare_ma()`, `rare_event_diagnostics()`, `plot_rare_sensitivity_forest()`, `plot_trimfill_forest()`, `plot_forest_rob()`, `plot_forest_indirectness()`, `plot_forest_pubias_subgroup()`, `evidence_profile()`.

(`combine_arms()` in `R/combine_arms.R` **is** exported — see §4.16. Revisions of this list between v0.3 and v0.5.0 wrongly called it internal.)

`plot_forest_pubias_subgroup(meta_obj, missing_df, ..., show_results_known = TRUE, prediction = TRUE, ...)` [v0.10.0] draws the RoB-ME available-vs-missing forest. Its one numeric contract: **the "Available results" pool is the analysis' own.** The two-subgroup refit (`R/pubias_subgroup_meta.R`) copies every model setting of `meta_obj` that `meta::metagen()` takes (`method.tau`, `method.random.ci` / `adhoc.hakn.ci`, `method.predict` / `adhoc.hakn.pi`, the confidence levels, `method.I2`, `backtransf`, `null.effect`, …; legacy `hakn` when `method.random.ci` is absent), the study CIs and `exclude`, then checks the Available subgroup's `TE.random.w`, `lower/upper.random.w` and `lower/upper.predict.w` against `meta_obj`'s `TE.random`, `lower/upper.random` and `lower/upper.predict`. On a mismatch it refits once with `tau.preset = meta_obj$tau`; if the retry fails or still differs (GLMM and three-level analyses) it warns and draws the refit, never aborting. Under {meta} 8.3, `metacont`, `metagen` and inverse-variance, Peto and REML/PM Mantel-Haenszel `metabin` reproduce on the first fit; Mantel-Haenszel with DerSimonian-Laird reproduces only after the `tau.preset` retry, and its heterogeneity line is then the refit's inverse-variance Q and I² (differing from the analysis' in the second decimal). The pool drawn is always the random-effects one, even for a common-effect-only analysis. The right column is {meta}'s `effect.ci` (study rows, the pooled row and the prediction-interval row; back-transformed for ratio measures; blank on missing rows, whose TE is `NA`); `show_results_known = TRUE` adds a "Results known" column holding the missing rows' status strings. The Available subgroup's prediction interval is drawn when `prediction = TRUE` and at least three studies are pooled; no overall pool, overall prediction interval or overall heterogeneity line is drawn. Returns the drawn two-subgroup object invisibly, or `meta_obj` when nothing is missing (the one-panel `plot_forest()` fallback). Reference-only: nothing it computes reaches a rating.

`evidence_profile(grade, palette, study_design, other_text, other_downgrade)` renders the per-outcome GRADE evidence profile used by both bundle layouts.

**The rating's own question, asked of the whole rare-event suite.** `R/rare_step3.R` holds the helpers that let a host application ask every fitted sparse-data method the question Core GRADE 2 asks the primary — whether its interval crosses the chosen threshold — once each. The full specification is `shiny/SPEC.md` §3.4.14; what belongs here is the signature and the one rule behind it:

```r
.rare_crosses_threshold(lower, upper, thr = NULL, worse_side = NULL)
rare_suite_crossing(rare, threshold_internal = NULL, worse_side = NULL)
rare_suite_crossing_note(cross, threshold_internal = NULL, worse_side = NULL)
```

`worse_side` is `NULL` (the two-sided question, today's behaviour for every existing caller), `+1` or `−1`. It was added with `threshold_sides` (§4.5.1b) and had to be: the helper exists so that *"the sensitivity answer and the rated answer cannot come from two different rules"*, and under `threshold_sides = "worse_only"` the primary is asked a one-sided question. A suite still asked the two-sided one would report a disagreement the rating never had, or miss one it did. The side is **threaded from the rated object**, never re-derived, and `rare_suite_crossing_note()`'s label then reads *"the chosen threshold on the worse side"*. `.rated_threshold_for_imprecision()` (`R/rating_target.R`) is unchanged: it returns a magnitude, and `thr <= 0` is already its "the threshold is the null" sentinel. Since v0.13.0 that magnitude carries the decrease side with it when the two differ (`.threshold_band()`).

### 4.13 `indirectness_table()` [v0.5.0]

```r
indirectness_table(x, summary_text = NULL, ...) -> flextable
```

Renders `x$indirectness_subdomains` (§4.5.3): target question, evidence found, the Fig 8-2 answer in words (a legacy answer says it is on the pre-Fig-8-2 scale), three colour-graded leaf columns - Do not rate down / Rate down once / Rate down twice - with the leaf the answer reached ticked, and a merged "Judgment across subdomains" row carrying the overall judgment. Up to 0.5.2 the ticked columns were the four legacy answers. Aborts with a message telling the caller how to record subdomains when `x` has none.

**Attribution (§4.13).** The questions and answers are the Core GRADE Guide's Fig 8-2 (§4.5.3); the **table layout** and the worst-case fold into its closing row are pmatools'. This is a **pmatools table layout implementing Core GRADE 5's per-PICO reasoning — not a Core GRADE 5 publication table.** The article body carries exactly two tables: Table 1 (an adaptation of a summary of findings table) and Table 2 ("Summary of indirectness issues": PICO element / Reason for rating down / Examples / Likelihood of rating down). Nothing of this shape appears there, and the strings "sufficiently direct", "probably yes" and "probably no" occur nowhere in it. *(The online supplementary appendices have not been checked.)* This attribution is stated **here and in `?indirectness_table`'s `@section Attribution`** — the two places a reader looks it up once — and no longer in the rendered footer, where it rode along on every exported copy of the table describing the tool rather than the evidence. The footer carries what a reader needs in order to read the table in front of them: the provenance line the disclaimer hangs off ("implemented by pmatools from the per-PICO reasoning in Core GRADE 5"), the mark key, the rate-down rule, the worst-case default, and the Table 2 likelihood gradient (Population "Low" → Intervention "Intermediate" → Comparison "Substantial" → Outcome "High likelihood"), which the symmetric worst-case fold does not reproduce.

### 4.14 `not_reported_outcome()` / `add_not_reported()` [v0.5.1]

```r
not_reported_outcome(
  outcome_name,             # single non-empty string
  follow_up = NULL,         # optional single string
  reason    = NULL,         # optional single string -> numbered footnote
  label     = "Not reported"
) -> pmatools_not_reported

add_not_reported(
  set,                      # pmatools_set
  outcome_name,             # not already in the set
  follow_up = NULL, reason = NULL, label = "Not reported",
  after     = NULL          # NULL append | outcome name | integer 0..length(order)
) -> pmatools_set
```

Core GRADE 6 asks the summary of findings table to cover every patient-important outcome the review addressed, **including the ones no included study reported**. Every other row of `grade_table()` is derived from `x$meta`, so such an outcome could not be expressed at all.

**Object.** A list of `outcome_name`, `follow_up`, `reason`, `label` with class `"pmatools_not_reported"`. `follow_up` and `reason` normalise `NULL` / `NA` / `""` to `NULL`, so downstream code only tests for `NULL`. It carries no meta object, no effect estimate and no certainty rating.

**The class deliberately does NOT inherit `"pmatools"`.** `grade_table.R`, `sof_bmj.R`, `export_bundle_multi.R` and `grade_report.R` between them dereference `g$meta$…` about forty times; a `pmatools` with a `NULL $meta` would flow through all of them and evaluate to `NULL` — blank cells, missing bundle files, no error anywhere. Not inheriting means every existing `inherits(x, "pmatools")` guard fails loudly and each consumer has to opt in on purpose.

**Consumers.**

| Function | Behaviour |
|---|---|
| `grade_table()` | accepted, in a named list or a set, both styles |
| `grade_report()` | accepted; renders a prose line, not a domain table |
| `export_bundle()` on a `pmatools_set` | accepted; the outcome keeps its numbered `outcomes/NN_name/` directory with a `results.txt` recording the status, and `analysis.R` re-issues the `add_not_reported()` call |
| `reorder_outcomes()`, `set_primary()` | treated like a rated outcome (both key off names only) |
| `print()` / `summary()` on the set | `<not reported>` in place of certainty; `-` for rating target and analysis set |
| `sof_table()` | **abort** — one analysis to summarise, and there is none |
| `evidence_profile()` | **abort** — five domain columns judge a body of evidence, and there is none |
| `export_bundle()` on the object alone | **abort** — pointing at `add_not_reported()` + the set method |

**Rendering rules.**

- `label` fills every value cell: participants, effect, both arm-level cells, Difference.
- Certainty cell = `NOT_REPORTED_CERTAINTY` = `"Not rated"`, **never blank**: a blank cell cannot be told apart from a forgotten one, which is the argument for showing the row at all, and there is no body of evidence to rate.
- GRADEpro domain cells (`show_domains = TRUE`) = `NOT_REPORTED_DOMAIN_SYMBOL` = U+2013 en dash, which must stay visually distinct from `.domain_symbol()`'s `"?"` (judgment unknown, go and find it).
- BMJ plain-language cell = "No included study reported this outcome."
- `reason` becomes a numbered footnote on the row, sharing the `[n]` pool with the risk-of-bias analysis-set notes.
- One table-level footnote (`.not_reported_table_note()`) is emitted **once per table**, not once per row, whenever any row is not reported.
- Effect-measure headers and every domain-derived footnote are computed over `.rated_outcomes()` only, so one not-reported outcome cannot degrade a table that is otherwise homogeneous.

**Errors.** Empty / non-scalar / `NA` `outcome_name` or `label` aborts. `add_not_reported()` aborts when the set already holds that name ("an outcome is either rated or not reported, not both") and when `after` names an outcome not in the set or is outside `0..length(order)`.

### 4.15 `domain_facts()` [v0.5.1]

```r
domain_facts(
  x,                # pmatools object
  domain = NULL     # NULL -> every domain; else one of the five names, matched exactly
) -> named list of tibbles | tibble | NULL
```

Accessor over `x$domain_facts`, the structured record of the numbers a domain assessor used. With `domain = NULL` returns the whole named list, keyed by domain name and empty when nothing was recorded. With `domain` supplied returns that domain's tibble — columns `key` (chr), `label` (chr), `value` (chr, pre-formatted for display), `numeric` (dbl, `NA` when the fact is not scalar-numeric) — or `NULL` when the domain recorded nothing.

Valid `domain` values are exactly `x$domain_assessments$domain`: `"Risk of bias"`, `"Indirectness"`, `"Inconsistency"`, `"Imprecision"`, `"Publication bias"`. Anything else aborts, listing the valid names. **`NULL` for a valid name is not an error** — it means that domain records nothing today.

Facts are a machine-readable **companion**, not a replacement: `$domain_assessments$notes` remains the authoritative prose record of *why* a domain was rated the way it was, everything a fact reports is also stated there, and `notes` is unchanged down to the byte. The facts exist so a consumer can branch on the Fig 4 path or compute with I² without regex-parsing a sentence. Keys are in §5.6.

### 4.16 Helpers exported for host applications

Steps the pipeline already takes internally, exported so a caller assembling its own view of the same analysis agrees with pmatools instead of keeping a second copy of the logic.

```r
combine_arms(df) -> data.frame      # R/combine_arms.R
rob_strata(x, arg = "rob") -> chr   # R/domain_rob.R
```

**`combine_arms(df)`.** Collapses every group of rows sharing a study unit — `studlab`, `outcome` when that column is present, and `treat` — into a single row (Cochrane Handbook 6.5.2.10), which is what turns a multi-arm trial into the two-arm shape a pairwise meta-analysis needs. `n` and `event` are summed; `mean` / `sd` are pooled by the Handbook's iterative pairing formula (§below); a row without its mean, SD or `n` is left out of the pooled mean and SD **and** of the combined `n`, with a warning (v0.13.0; with event counts beside it, the combined mean and SD are left missing instead, since the counts need the full `n`); identical rows of one arm are combined as asked but warned about, because a shared control entered twice is counted twice; every other column is a per-study property and takes the first row's value. Returns `df` unchanged when no study unit is duplicated. `ingest_data()` calls it via the internal alias `.combine_arms()`, so the normal pipeline never has to; it is exported for callers that assemble their own long data frame (notably a data editor previewing the merge).

```
N    = n1 + n2
M    = (n1*m1 + n2*m2) / N
SD^2 = ((n1-1)*s1^2 + (n2-1)*s2^2 + (n1*n2/N)*(m1-m2)^2) / (N - 1)
```

applied iteratively over the rows of a group; rows with `NA` in `n` / `mean` / `sd` are dropped from the continuous pooling.

**`rob_strata(x, arg = "rob")`.** Normalises free-text risk-of-bias labels onto the four strata pmatools groups studies by, returning a character vector the same length as `x` with elements in `"low"` / `"some"` / `"high"` / `"unknown"`. It shares the alias vocabulary of the internal `.normalize_rob_level()`, so `grade_meta()`, `plot_forest_rob()` and `plot_forest_indirectness()` (via the internal alias `.rob_plot_strata()`) all agree with it. Matching is case-insensitive after `trimws()`.

**Cochrane RoB 2 defines three judgments, not four** (Sterne JAC, et al. BMJ 2019;366:l4898), and they are accepted verbatim. So are ROBINS-I's four (Sterne JAC, et al. BMJ 2016;355:i4919), whose top two fold onto `high` because Core GRADE describes no three-level risk-of-bias downgrade (§5.1). The tools are kept apart in the table below because they are not interchangeable: RoB 2 is for randomised trials, ROBINS-I for non-randomised studies.

| Tool | Judgment | Stratum |
|---|---|---|
| RoB 2 | `Low risk of bias` | `low` |
| RoB 2 | `Some concerns` | `some` |
| RoB 2 | `High risk of bias` | `high` |
| ROBINS-I | `Low risk of bias` | `low` |
| ROBINS-I | `Moderate risk of bias` | `some` |
| ROBINS-I | `Serious risk of bias` | `high` |
| ROBINS-I | `Critical risk of bias` | `high` |

Every other accepted label:

| Stratum | Accepted labels |
|---|---|
| `low` | `not_serious`, `no`, `low`, `L`, `No concerns` |
| `some` | `some_concerns`, `some`, `S`, `M`, `*`, `moderate`, `unclear` (RoB 1) |
| `high` | `very_serious`, `extremely_serious`, `high`, `very high`, `H`, `C`, `Serious concerns`, `Critical concerns` |
| `unknown` | `NA`, `""`, `?`, `unknown`, `na` |

`No concerns` / `Serious concerns` / `Critical concerns` are **pmatools' own phrasings**. Up to v0.5.1 the package documented all four of them as "Cochrane RoB 2.0", which RoB 2 does not define — only `Some concerns` is RoB 2's. They stay accepted, permanently: they are what stored extraction sheets and scripts written against v0.4–v0.5.1 contain, and removing a working alias would break those for no gain the corrected documentation does not already deliver. New work writes the RoB 2 or ROBINS-I judgments.

A bare `serious` is **rejected** here, not mapped: it named the `high` stratum up to v0.5.0 and names `some` from v0.5.1 (§5.0). Write `some_concerns` or `very_serious`.

Anything else also becomes `"unknown"`, but **with a warning naming the offending labels** — it deliberately does not abort, because it feeds plots and a plot with an "unknown" stratum beats no plot. `arg` prefixes that warning so a caller can name its own argument (`rob_strata(v, arg = "my_app: rob column")`). Callers needing a hard failure check the result for `"unknown"` themselves.

---

## 5. Algorithm specifications

### 5.0 Domain judgment vocabulary

The stored values **are** Core GRADE's words (v0.5.1). Core GRADE 1, verbatim: "We characterise limitations in each of these domains involved in rating down certainty as not serious; serious; very serious; or, rarely, extremely serious."

```r
GRADE_LEVELS <- c("not_serious", "serious", "very_serious", "extremely_serious")
GRADE_DOWNGRADE <- c(not_serious = 0, serious = -1,
                     very_serious = -2, extremely_serious = -3)
```

| value | Core GRADE wording | downgrade |
|---|---|---|
| `"not_serious"` | not serious | 0 |
| `"serious"` | serious | −1 |
| `"very_serious"` | very serious | −2 |
| `"extremely_serious"` | extremely serious | −3 |

**`"extremely_serious"` is manual only.** No assessor in the package emits it, and none may: Core GRADE describes no three-level downgrade in any of its flowcharts, and calls the level rare ("or, *rarely*, extremely serious"). `GRADE_LEVEL_AUTO_MAX` names the deepest level an automated path may produce (`"very_serious"`, −2), and `tests/testthat/test-grade-levels.R` asserts the invariant against every function in the namespace that calls `make_domain_row()` — not against a fixture sweep, which could only cover the branches it happens to reach. The level is reached through the scalar domain arguments (`rob =`, `inconsistency =`, `indirectness =`, `imprecision =`), each of which already requires its written rationale, and through the Shiny override menus (`pma_judgment_choices()`), which offer it on all five domain tabs. It is deliberately **not** offered on the app's "Other considerations" control, which stays 0 / −1 / −2: that control is not a Core GRADE domain and a −3 there would invent a rating the source does not describe.

**Aliases.** `"no"` → `"not_serious"`, and `"some"` / `"some_concerns"` → `"serious"`. These are the spellings whose *meaning* did not move in the v0.5.1 rename, so they are accepted silently and permanently. **`"not_serious"` / `"serious"` / `"very_serious"` / `"extremely_serious"` are what the objects, notes and tables contain**; consumers matching on judgment strings must match the canonical form. Anything outside the accepted set aborts via `validate_grade_level()`.

**A bare `"serious"` aborts, for one release.** Up to v0.5.0 `"serious"` was pmatools' internal name for the source's *very serious* (−2); from v0.5.1 it carries the source's own meaning (−1). Nothing about the spelling changed, so a script written against either release would keep running and report a **different certainty rating**. `.check_grade_level_input()` (`R/grade_vocabulary.R`) therefore refuses the string at every user-input boundary — the four scalar domain arguments, per-study `rob` / `indirectness` vectors, `rob_overrides` values and `rob_strata()` — with a message naming both readings and the spelling for each (`"some_concerns"` for −1, `"very_serious"` for −2, both unchanged in meaning since v0.5.0). The refusal is a temporary migration aid: it is to be deleted one release later, after which `"serious"` is simply the −1 level. `validate_grade_level(check_ambiguous = FALSE)` is the one exemption, used by `assess_rob()` where the values have already been normalised from the Cochrane RoB2 vocabulary.

**Display vocabulary (single source, v0.5.1).** `GRADE_LEVEL_SOURCE_WORDING` holds Core GRADE's wording and **`.grade_level_wording()`** (`R/grade_vocabulary.R`) is the **only** function permitted to turn a judgment into user-facing words. The seam survived the rename that made the values Core GRADE's own words, because it still does three things a renderer must not re-implement: it resolves the aliases a stored object or a user argument may carry, it turns a value into prose (`"very_serious"` is not what a table cell should read), and it is the single place to change if the display vocabulary ever diverges from the stored one again. The table is written out rather than derived with `sub("_", " ", .)` so that a level added later cannot silently acquire invented source wording.

`evidence_profile()` calls it; so do `sof_bmj()`'s certainty sentence, `indirectness_table()`'s notes, and the Shiny app's domain badges, verdict lines and override menus. Note the trap it closes: a second hand-written mapping — which `evidence_profile()`, `sof_bmj()`, `domain_indirectness.R` and the app badge each used to carry — could and did print "Serious" for −1 in one place and for −2 in another. A new renderer must call `.grade_level_wording()` rather than write another `switch()`. Likewise, the level → downgrade lookup is **`.grade_level_downgrade()`**, which reports 0 for an unrecognised level rather than aborting a render; the Shiny app's badge, chip and verdict helpers call it instead of the private copies they used to keep in step by hand.

### 5.0a Rule sets — the Core GRADE Guide, or the pmatools 0.5.x rules [v0.8.0]

`grade_meta(rule_set =)` picks the rules the evidence is rated under. It is the
last argument, so no positional call shifts, and it is resolved before any
other argument is validated.

| `rule_set` | Source | What it does |
|---|---|---|
| `"core_grade_guide"` (default) | Core GRADE Guide (Fig 7-2, Fig 9-1) | what 0.6.0–0.7.x did. Passing it explicitly changes nothing, byte for byte |
| `"core_grade_bmj_2025"` | BMJ 2025 Core GRADE series, as pmatools 0.5.x implemented it | re-runs a 0.5.x rating under the rules it was made with |

Under `"core_grade_bmj_2025"`:

- **Risk of bias (§5.1).** `rob_direction_check` defaults to `TRUE` (Step 2c,
  which already reproduces 0.5.x exactly on both branches) and
  `rob_some_concerns` to `"high"` (the 0.5.1/0.5.2 default). The defaults move
  only when the caller **did not pass** the argument — `grade_meta()` reads
  `missing()` before either is touched — so an explicit value always wins.
- **Publication bias (§5.5d).** Q0 is not asked: `grade_meta()` calls
  `assess_pubias(pubias_ask_q0 = FALSE)`. Q1–Q4 rate exactly as in 0.5.x. The
  note opens `"Q0 not asked (pmatools 0.5.x rule set, Core GRADE 4 Fig 5: …)"`,
  the `important_effect` fact is recorded with `value` `"not asked (…)"` and
  `numeric` `NA` (never `"yes"`), and `flow_path` drops `node-q0` and
  `edge-q0-yes`, so every route starts at `pma-pubias-node-q1`. No other id
  changes and no figure is redrawn.
- **Passing `pubias_important_effect` aborts.** The node is not asked, so an
  answer to it would be silently discarded. `assess_pubias()` refuses the same
  pair (`pubias_important_effect` with `pubias_ask_q0 = FALSE`) on its own.
- **Indirectness, Inconsistency, Imprecision** rate identically under both sets.

The flowcharts stay the Guide's: the legacy set lights the nodes the 0.5.x
rules walked on the Guide's drawings. `print()` adds a `Rule set` line for the
legacy set only, so a default call prints as before. The result records
`$rule_set`; `export_bundle()` writes `rule_set = "core_grade_bmj_2025"` into
the bundled `analysis.R` when it is not the default (from `grade_args`, else
from the object) and writes nothing otherwise, so a default bundle's script is
unchanged. Rules older than 0.5 (e.g. 0.3.4's two-level publication-bias rule)
are not reproduced.

### 5.1 Risk of bias — Core GRADE Guide Fig 7-2 (formerly Core GRADE 4 Fig 2) [v0.6.0 — breaking]

`assess_rob()` follows **Fig 7-2 of the Core GRADE Guide** (Guyatt G, et al. MAGIC Evidence Ecosystem; https://core-grade.gitbook.io/org, accessed 2026-11-02), which supersedes Core GRADE 4 Fig 2 (BMJ 2025) as pmatools' source for this domain. `R/domain_rob.R`'s header comment is the maintained long form; this section is the contract.

The Guide's figure differs from the BMJ one in exactly one place that matters: **the "check direction of bias" node is gone.** Dominated evidence is used whole and rated down. The direction check now sits in the Guide's Appendix 11, "Beyond Core GRADE". pmatools 0.5.x implemented that node with five zone rules; from 0.6.0 they run only on request (`rob_direction_check = TRUE`, Step 2c).

**Step 0 — binary classification.** Each study is folded into low or high risk of bias:

| `rob_some_concerns` | low | high |
|---|---|---|
| `"low"` (default as of 0.6.0; also up to 0.5.0) | `not_serious`, `serious` | `very_serious`, `extremely_serious` |
| `"high"` (the default in 0.5.1 and 0.5.2) | `not_serious` | `serious`, `very_serious`, `extremely_serious` |

**The default is `"low"` as of 0.6.0, by owner decision, and it is pmatools'
choice rather than the source's.** Core GRADE 4 defines no fold — the phrase
"some concerns" does not occur in it, and it declines to settle the low/high
boundary at all ("may be an issue that will be impossible to resolve") — so the
default is a decision this package has to make. A `"some concerns"` study counts
on the low risk of bias side unless the reviewer says otherwise. `"high"`
remains available for reviewers who read "some concerns" as the stricter of the
three worked boundaries Core GRADE 4 quotes ("if at least one item was rated as
high risk of bias"). The Shiny app defaults to `"low"` too. A rating made with
0.5.1 or 0.5.2 that omitted the argument reproduces only with
`rob_some_concerns = "high"`; the rated object records the fold it used as
`$rob_some_concerns`, which `export_bundle()` writes into `analysis.R` when the
call did not pass it. `.check_rob_some_concerns(NULL)` is the single place that
resolves the default, so `assess_rob()` and `grade_meta()` cannot drift.

`rob_overrides` (named by `studlab`) are applied **before** the fold; each override requires a rationale, and a key matching no study label aborts rather than being silently ignored.

**Step 1 — dominance gate ("Is evidence dominated by high risk of bias studies?\*").** `w_high` is the inverse-variance weight share carried by high-RoB studies.

```
dominated  <=>  w_high >= rob_dominant_threshold      # default 0.55, compared with >=
```

The Guide's footnote: "\* Possible thresholds for high risk of bias 'dominating': >65% weight or ≥55% weight=possibly dominating". 0.55 is the conservative of the two and is unchanged from 0.5.0. If the weight share cannot be computed the count share is used and the notes say so; if neither can be computed, dominance is assumed (conservative). A body of evidence with no high-RoB study (`n_high == 0`) is not dominated and takes the Step 2b "No" route without a comparison.

**Step 2a — dominated = Yes: use results from all studies and rate down.** `"serious"` (−1), `analysis_set = "all"`, no estimate comparison, no refit. This holds whatever the two estimates do — the fixtures that legacy rules 1 and 2 rated `not_serious`, and the sign flip legacy rule 5 rated `very_serious` (−2), all rate down one level. The notes carry `.ROB_DOMINATED_NOTE` (and "All studies high-RoB" when there is no low-RoB study at all); `fig2_branch` reads "dominated by high risk of bias studies -> use results from all studies and rate down" with `numeric = NA`; no `estimate_shift` fact is recorded; `flow_path` is `node-dominance → edge-dominance-yes → leaf-ratedown`. `.ROB_CAP_NOTE` is appended where the one-level cap bites. `small_values` is not consulted.

**Step 2b — dominated = No: "Appreciable evidence exists from low risk of bias studies†" → "Are there substantial differences in estimate of effect between high and low risk of bias studies?"** Footnote †: "Possible thresholds for appreciable low risk of bias evidence, corresponding to thresholds for high risk of bias dominating, ≥35% or ≥45% weight" — always met once Step 1 says no (§5.1a). **This branch never rates the domain down.** It decides which studies the analysis uses:

| Answer | Leaf | `analysis_set` |
|---|---|---|
| Yes | "Use only low risk of bias studies and do not rate down" | `"low_only"` |
| No | "Use results from all studies and do not rate down" | `"all"` |
| not assessable (no usable low-RoB pool, a sparse or non-finite one) | the No edge | `"all"` |

The Guide words the question qualitatively — differing clinical decisions on the low vs high risk of bias studies, or point estimates on different sides of and far from the decision threshold — and asks for formal tests of subgroup differences. **The numeric reading is pmatools'**, in `.assess_rob_magnitude()`, and it is **symmetric**: with `TE_all` the pooled estimate, `TE_low` the inverse-variance fixed-effect pool of the low-RoB studies, and zones `above` / `trivial` / `below` defined by ±threshold (the helpers `.rob_zone_of()` / `.rob_zone_bound()` the legacy check uses),

```
substantially different  <=>  zone(TE_all) != zone(TE_low)
                          or  (same non-trivial zone
                               and |(|TE_all| - |TE_low|) / |TE_low|| > rob_inflation_threshold)
```

in **either direction** — an inflation and a deflation of more than `rob_inflation_threshold` (0.20) both count as a shift. Two estimates in the trivial zone are not substantially different, however far apart, because they lead to the same decision. `.ROB_SYMMETRIC_NODE_NOTE` says so on both leaves.

**The shift is necessary, not sufficient (v0.12.0, breaking).** The Guide asks for formal tests of subgroup differences, and a shift the test cannot tell from chance is not a substantial difference. The node therefore answers Yes only when

```
(zone change  or  magnitude change)  and  p(test for subgroup differences) < rob_subgroup_alpha
```

with `rob_subgroup_alpha = PMA_ROB_SUBGROUP_ALPHA = 0.05` (`R/domain_rob.R`; the conventional two-sided level the ICEMAN and Sun et al. credibility criteria read a subgroup test against; a pmatools convention, since the Guide names no level). The test is the one the forest prints as "Test for subgroup differences": `.rob_subgroup_test()` calls `update(meta_obj, subgroup = <Low / High risk of bias>)` on the analysis as supplied (studlab-aligned through `.rob_alignment()`, so a study {meta} dropped is not a third stratum) and reads `Q.b.random` / `df.Q.b.random` / `pval.Q.b.random` when `meta_obj$random` is set, the `.common` fields otherwise. When `update()` fails, a common-effect analysis falls back to an inverse-variance between-strata Q on the per-study `TE` / `seTE` (fixed-effect within strata, df = 1), and says so; a random-effects analysis does not, because that Q ignores between-study variance and would be anticonservative beside the random-effects test the forest prints, so its test is then not computable. A test that cannot be computed at all (an empty stratum, non-finite results) answers **No**: the analysis keeps every study, and the note says the test could not be computed. The result is recorded in the `subgroup_test` fact (label "Test for subgroup differences (high vs low risk of bias)", `numeric` = p), in `diff_note` (e.g. "Q = 2.74, df = 1, p = 0.098 (random-effects model; significance level 0.05)") and in `$rob_flowchart$subgroup_test`. The dominated branch does not consult it; nor does the legacy check, which stays frozen at 0.5.x. `small_values` is not consulted. `fig2_branch` reads "not dominated; substantially different estimates of effect -> use low risk of bias studies only", "not dominated; no substantial difference -> use all studies", or the not-assessable text, with `numeric = NA`; the comparison is recorded as `estimate_shift`.

**Up to 0.5.x this branch read the five-rule verdict directionally**, so a deflation (the low-RoB studies showing the *larger* effect) was "similar". That reading departed from the source, which names no direction, and was justified by keeping the two branches consistent; with the dominated branch no longer comparing estimates at all, there is nothing for it to stay consistent with. The directional reading survives only under `rob_direction_check = TRUE`.

**Step 2c — the legacy direction check (`rob_direction_check = TRUE`).** Reproduces 0.5.x on both branches exactly. It is **Beyond Core GRADE (Guide Appendix 11)**, retained for the reproducibility of 0.5.x analyses; every judgment it produces carries `.ROB_LEGACY_NOTE` saying so, and `fig2_branch` is suffixed "[legacy rob_direction_check = TRUE; beyond Core GRADE]". It requires `small_values` (the `pmatools_direction_gate` abort fires in `assess_rob()` only in this mode; `grade_meta()` requires `small_values` regardless, for Imprecision). `TE_all` and `TE_low` are each zoned, `za = zone(TE_all)`, `zl = zone(TE_low)`:

| Rule | Condition | Judgment |
|---|---|---|
| 1 | `za == zl == "trivial"` | `"not_serious"` |
| 2 | `za == zl`, non-trivial, bias-favouring inflation ≤ `rob_inflation_threshold` (or not bias-favouring) | `"not_serious"` |
| 3 | `za == zl`, non-trivial, bias-favouring inflation > `rob_inflation_threshold` | `"serious"` (−1) |
| 4 | `za != zl`, no sign flip across null | `"serious"` (−1) |
| 5 | `za != zl`, sign flip (`above` ↔ `below`), threshold supplied | `"very_serious"` (−2) |
| 5 | `za != zl`, sign flip, no threshold supplied | `"serious"` (−1) |

On the dominated branch the rule verdict is the judgment, and `flow_path` stops at `node-dominance → edge-dominance-yes`, because the figure has no box for the check. On the undominated branch rules 3–5 read as "substantially different" (`low_only`) and rules 1–2 as "no substantial difference" (`all`), with `.ROB_DIRECTIONAL_NODE_NOTE` stating the directional departure on both leaves. `.ROB_TWO_LEVEL_NOTE` and `.ROB_SIGN_FLIP_NO_THRESHOLD_NOTE` accompany rule 5 as in 0.5.1. The inflation is evaluated only when the shift runs in the bias-favouring direction implied by `small_values`. `.assess_bias_direction()` implements the rules and is also what the trim-and-fill status dot calls (§5.5b), unchanged.

**Step 3 — refit (`rob_refit`, default `TRUE`).** When `analysis_set == "low_only"`, `grade_meta()` refits the meta-analysis on the low-RoB subset. Every downstream domain, the rating target, the baseline risk and the SoF table then use the restricted estimate, **so pooled numbers can change with no change to the input data**. The refit is announced with a message, recorded in the RoB notes, shown by `print()`, and footnoted in `sof_table()`. `rob_refit = FALSE` keeps the full analysis and returns the recommendation only.

The object then carries `$meta` (rated analysis), `$meta_full` (all studies), `$rob_analysis_set`, `$rob_refit`, `$rob_sensitivity`, `$rob_flowchart` and `$rob_direction_check` — see §4.5.

**Step 2d — the reviewer's own answers (v0.12.0).** Both decision nodes can be answered by the reviewer: `rob_dominated = TRUE/FALSE` replaces the dominance gate's answer, `rob_substantial_difference = TRUE/FALSE` the substantial-differences node's, and `rob_flowchart_rationale` (one non-empty string, shared by both) is **required** with either; `assess_rob()` aborts without it, as it does for a scalar `rob` without `rob_rationale`. The computed answer is still computed and recorded beside the manual one: the notes read "…answered manually by the reviewer: Yes (computed: No). Rationale: …", followed by the computed answer's own basis, and the facts `manual_dominance` / `manual_substantial_difference` carry it. A manual answer chooses a route, not a judgment: answering dominance Yes rates down one level and keeps all studies; answering the substantial-differences node Yes takes the low-only leaf and triggers the usual refit. A substantial-differences answer on a route that never reaches that node (dominated, or no high-RoB study) is ignored with a note saying so. When **every** study is at high risk of bias, a manual "not dominated" is set aside the same way (there is no low risk of bias evidence for the "appreciable evidence" box or a low-only refit to rest on), and the route stays on the computed dominated answer. `$rob_flowchart` records as `manual_dominated` / `manual_substantial` only the answers the route applied (`rationale` is `NULL` when none was), and `export_bundle()` drops a `grade_args` spec for an answer the record leaves empty, so the bundled `analysis.R` never replays an unused answer. Manual answers abort with `rob = NULL` or a scalar `rob` (there is no flowchart to answer). They apply under `rob_direction_check = TRUE` and `rule_set = "core_grade_bmj_2025"` as well, replacing that mode's node answer; without them those modes are unchanged. `export_bundle()` writes all three into the bundled `analysis.R`, from `grade_args` or else `$rob_flowchart`.

**After a refit the all-studies result is a sensitivity analysis.** `$rob_sensitivity` holds it, and `.rob_analysis_set_note()` appends its `text` ("Sensitivity analysis including high risk of bias studies: <effect>, k = N (all studies; not the analysis rated).") to the analysis-set footnote that `sof_table()`, `sof_bmj()`, `grade_table()`, `grade_report()` and the multi-outcome docx all print. The table body keeps the rated (refitted) numbers.

Consequence (breaking in v0.5.0, unchanged): a body of evidence in which a *minority* of the weight is at high risk of bias can no longer be downgraded for risk of bias. Consequence (breaking in v0.6.0): a body of evidence in which the *majority* of the weight is at high risk of bias is always downgraded one level, never zero and never two, unless the legacy check is requested.

**Two index spaces, one mapping.** The Fig 7-2 maths runs in **k-space** (length `meta_obj$k`, the estimable studies), whereas `rob_overrides` keys and `update.meta(subset = )` live in **studlab space** (length `meta_obj$studlab`). The two differ whenever {meta} drops a study from the pool — a trial with missing results, a double-zero trial under `method = "Inverse"`. `R/domain_rob.R` resolves the mapping **once per `assess_rob()` call** in `.rob_alignment()`, and `.rob_expand()` / `.rob_contract()` move vectors between the spaces, so nothing re-derives it. The resolver never guesses: it tries `length(studlab) == k`, then `!is.na(TE)`, then `is.finite(TE)`, and unless one of them reproduces exactly `k` rows it returns `NULL` and the caller keeps its existing abort/skip behaviour. `attr(<rob domain row>, "high_idx")` is studlab-aligned, which is what `update.meta(subset = )` needs.

### 5.1a Risk of bias — the drawing (`inst/figures/rob.svg`)

The figure is not decoration: `.flowchart_rob()` emits a `flow_path` fact naming
the node ids the assessment traversed, `shiny/www/flowchart.js` lights them, and
`?grade_flowcharts` renders the same file unlit. `.ROB_FIG2_NODE_IDS`
(`R/domain_rob.R`; the name is kept from 0.5.x) and
`tests/testthat/test-flowchart-nodes.R` hold the constant and the SVG to a 1:1
correspondence in both directions, so a branch added without being drawn fails
the build. **That safety net means the SVG, the constant and every `flow_path`
emit site move in one commit or none.**

**v0.6.0 redraws it as Guide Fig 7-2.** Six boxes, the Guide's wording:

```
node-dominance  "Is evidence dominated by high risk of bias studies?*"
  edge-dominance-yes → leaf-ratedown  "Use results from all studies and rate down"
  edge-dominance-no  → node-appreciable  "Appreciable evidence exists from low risk of bias studies†"
    edge-appreciable-magnitude → node-magnitude  "Are there substantial differences in
                                                  estimate of effect between high and low
                                                  risk of bias studies?"
      edge-magnitude-different ("Yes") → leaf-lowonly  "Use only low risk of bias studies and do not rate down"
      edge-magnitude-similar   ("No")  → leaf-all      "Use results from all studies and do not rate down"
```

`.ROB_FIG2_NODE_IDS` goes from 19 ids to 11. Removed: `node-direction`,
`edge-rules-responsible`, `edge-rules-conservative`, `node-bias-responsible`,
`node-bias-conservative`, `edge-responsible-ratedown`,
`edge-conservative-noratedown`, `leaf-noratedown` (the direction check, which the
Guide removed), and `edge-appreciable-yes`, **renamed** `edge-appreciable-magnitude`:
the box it leaves is a statement in the Guide, not a question, so the edge carries
no Yes. A `flow_path` recorded by 0.5.x does not light on the 0.6.0 figure; read
recorded routes through `domain_facts()`, never off the path.

**The legacy check is not drawn.** Under `rob_direction_check = TRUE` the
dominated route lights `node-dominance` and `edge-dominance-yes` and stops: the
verdict is reached by a node the source no longer has, and drawing one would put
a shape on the page that the cited figure does not contain. The rule number is
on `fig2_branch`, as since 0.5.1.

**The "appreciable evidence = no" edge stays deleted, because it is
unreachable.** Reaching the non-dominated branch means `w_high <
rob_dominant_threshold`, hence a low-RoB share above 0.45 at the default and
above 0.35 at the strictest dominance threshold the Guide's footnote names —
at or above the 35–45% footnote † calls appreciable. `n_high == 0` and the
not-assessable comparison both route through `edge-appreciable-magnitude` and
`edge-magnitude-similar` to `leaf-all`; the caption and `<desc>` say that a
comparison that cannot be made takes the No edge.

**The figure carries the Guide's two footnotes verbatim**, with pmatools'
default dominance threshold in parentheses after the first, and a provenance
line: after Core GRADE Guide Figure 7-2, formerly Core GRADE 4 Figure 2;
pmatools' operationalisation, not a reproduction, because the numbers that
answer the substantial-differences question are pmatools'. The `<desc>` states
the full route, the symmetric numeric reading, and that the legacy check is not
drawn. Leaves are not coloured: per the house drawing style the stylesheet
colours by class only, and the Guide's red rate-down leaf would be the only
fixed colour in any pmatools figure.

In the app the claim also rides on `pma_algorithm_source()`, whose
`PMA_FLOWCHART_FIGS` entry for this domain carries a `departure` sentence
naming pmatools' numeric reading of the substantial-differences node. The app
has no `rob_direction_check` control of its own; the check is reached only
through the 0.5.x rule set (§5.0a, shiny/SPEC.md §3.4.12), whose caption
replaces the departure sentence with one saying the 0.5.x direction rules
decided the judgment. The default caption says nothing about the five rules.

### 5.2 Inconsistency — BMJ Core GRADE 3 flowchart (v0.2)

> **Design rationale.** v0.2 preserves the BMJ Core GRADE 3 flowchart implemented in v0.1.0. The only enhancement is that **Step 2's clinical decision boundary uses ±Threshold** when supplied (instead of always using null = 0). I², τ², and Q-test are supplementary context only — they never drive the judgment in the manual flowchart path. PI is **not** used in the decision logic. Per-study CIs are also not used (CI overlap is judged clinically by the user in manual mode, or proxied by I² in auto mode).

**Algorithm:**

```
INPUT:
  meta_obj                          # {meta} object
  threshold_internal                # Threshold on TE scale, or NULL
  inconsistency                     # scalar override, or NULL
  inconsistency_ci_diff             # "yes"/"no"/NULL  (Step 1 manual)
  inconsistency_threshold_side      # "majority_one_side"/"opposite_sides"/NULL (Step 2 manual)
  inconsistency_subgroup_explained  # "yes"/"no"/NULL  (Step 3 manual)

# ---- Path A: scalar override ----
if (!is.null(inconsistency)) {
  return judgment = inconsistency, auto = FALSE
}

# ---- Path B: manual flowchart (BMJ-faithful) ----
if (!is.null(inconsistency_ci_diff)) {

  # Step 1
  if (inconsistency_ci_diff == "no") {
    return judgment = "not_serious", auto = FALSE,
           notes = "Step 1: no important differences in point estimates / adequate CI overlap."
  }

  # ci_diff = "yes" → Step 2
  if (is.null(inconsistency_threshold_side)) {
    abort "inconsistency_ci_diff = 'yes' requires inconsistency_threshold_side"
  }

  if (inconsistency_threshold_side == "majority_one_side") {
    return judgment = "not_serious", auto = FALSE,
           notes = "Step 2: important differences exist, but majority on one side of clinical Threshold → do not rate down (per BMJ Core GRADE 3 flowchart)."
  }

  # opposite_sides → Step 3
  if (is.null(inconsistency_subgroup_explained)) {
    abort "inconsistency_threshold_side = 'opposite_sides' requires inconsistency_subgroup_explained"
  }

  if (inconsistency_subgroup_explained == "yes") {
    return judgment = "not_serious", auto = FALSE,
           notes = "Step 3: opposite-sided estimates explained by credible subgroup; present subgroups separately."
  }

  return judgment = "serious", auto = FALSE,
         notes = "Step 3: opposite-sided estimates not explained by credible subgroup → rate down one level."
}

# ---- Path C: auto-detect ----

# Step 1 surrogate: I² > 30%   (INCONSISTENCY_I2_CUT; v0.5.0, was 25%)
ci_diff_yes <- (i2_pct > 30)

if (!ci_diff_yes) {
  return judgment = "not_serious", auto = TRUE,
         notes = "AUTO Step 1: No important heterogeneity (I2 <= 30%) → do not rate down." + I2 caveat
}

# Step 2 surrogate: one 3-zone tally, with M = 0 when no threshold applies
M <- if (is finite and > 0) threshold_chosen else 0

n_above   <- sum(TE > +M)
n_below   <- sum(TE < -M)
n_trivial <- k - n_above - n_below      # 0 when M == 0

pct_max_zone  <- max(n_above, n_trivial, n_below) / k
pct_each_side <- min(n_above, n_below)  / k

if (pct_max_zone >= 0.80) {                    # ZONE_MAJORITY (pmatools)
  threshold_side <- "majority_one_side";    judgment <- "not_serious"
} else if (pct_each_side >= 0.20) {            # OPPOSITE_EACH (pmatools)
  threshold_side <- "opposite_substantial"; judgment <- "very_serious"
} else {
  threshold_side <- "heterogeneous";        judgment <- "serious"
}

# AUTO Step 3 (v0.5.1). Reached ONLY on the opposite_substantial branch.
# inconsistency_subgroup_explained is read here as well as on Path B.
if (threshold_side == "opposite_substantial") {
  if (inconsistency_subgroup_explained == "yes") {
    return judgment = "not_serious", auto = TRUE,
           notes = "AUTO Step 3: opposite-sided estimates explained by a
                    credible subgroup → do not rate down; present subgroup
                    results separately." + ICEMAN caveat
  }
  # "no" or unanswered: judgment stays "very_serious" (−2).
}
# Notes carry: the I² surrogate caveat, the zone-cut-off provenance caveat,
# and (for opposite_substantial) the ICEMAN subgroup caveat and the note
# declaring the two-level departure from Core GRADE 3.
```

**AUTO Step 3 (v0.5.1, behaviour change).** `inconsistency_subgroup_explained` now reaches the automated path. Before v0.5.1 the automated opposite-sides note advised the reviewer to supply it, and doing so switched the domain onto Path B — which then aborted unless `inconsistency_ci_diff` **and** `inconsistency_threshold_side` were supplied too. The advice was therefore a no-op, and this closes that gap rather than adding a new judgment route:

- `"yes"` → `"not_serious"` (do not rate down), `auto = TRUE`, with `.INCONSISTENCY_SUBGROUP_CAVEAT`;
- `"no"` → `"very_serious"`, `auto = TRUE`, note says the subgroup did not explain it;
- unanswered → `"very_serious"`, note points at the argument.

It is read **only** on the `opposite_substantial` branch: on `majority_one_side` and `heterogeneous` Core GRADE 3 never reaches Step 3, so an answer there changes nothing. The value is validated (`"yes"` / `"no"`) on both paths.

**Edge cases:**

- `k < 2`: cannot assess inconsistency. Return judgment = `"not_serious"` with note "k < 2; inconsistency not assessable."
- I² is NA (e.g., k = 1): the Step 1 surrogate returns FALSE → judgment = `"not_serious"` with note "I² unavailable; cannot detect heterogeneity."
- All TE values equal (τ² = 0): I² will be 0 → the Step 1 surrogate returns FALSE → judgment = `"not_serious"`.
- Study-level TEs unavailable: Step 2 is not assessable → `"serious"` (conservative).
- Threshold supplied but `threshold_internal` cannot be derived (unknown sm): function aborts before reaching this domain.

**Judgment interpretation table:**

| Path | Step 1 / I² | Step 2 / Threshold check | Step 3 / subgroup | Judgment |
|---|---|---|---|---|
| Manual | ci_diff = "no" | — | — | **not_serious** |
| Manual | ci_diff = "yes" | majority_one_side | — | **not_serious** |
| Manual | ci_diff = "yes" | opposite_sides | yes | **not_serious** + note |
| Manual | ci_diff = "yes" | opposite_sides | no | **very_serious** (−2) |
| Auto | I² ≤ 30% | — | — | **not_serious** |
| Auto | I² > 30% | majority_one_side (max zone ≥ 80%) | not reached | **not_serious** |
| Auto | I² > 30% | opposite_substantial (≥ 20% each side) | yes | **not_serious** + note *(v0.5.1)* |
| Auto | I² > 30% | opposite_substantial (≥ 20% each side) | no / unanswered | **very_serious** (−2) |
| Auto | I² > 30% | heterogeneous (neither) | not reached | **serious** (−1) |

The two `very_serious` rows are the deliberate departure from Core GRADE 3 described above; they are the only automated route to −2 in this domain. Everything else stops at −1, and the scalar `inconsistency` override (with `inconsistency_rationale`) remains available for judgments the flowchart does not reach.

### 5.3 Chinn's formula (SMD ↔ OR)

```
factor = π / √3 ≈ 1.81380
log(OR) = SMD * factor
OR     = exp(SMD * factor)

SMD = log(OR) / factor
```

CI bounds use the same multiplication. Document in `?chinn_smd_to_or` that the conversion assumes the latent-variable/logistic distribution (Cox 1970, Hasselblad & Hedges 1995, Chinn 2000).

### 5.4 Threshold auto-default per `sm` (suggested defaults)

When the Shiny app pre-fills the Threshold input, use these **placeholder defaults** based on `meta_obj$sm`. The user can always override — and, except for SMD, should.

**Every default now carries a `source` field** naming where the number comes from, and **for binary ratio measures the absolute candidate leads** (v0.5.0). Rationale, in the source's own words:

- **No ratio-scale MID exists anywhere in Core GRADE 1, 6 or 7.** Every binary MID discussed there is on the absolute scale (per 1000 or percent) — Core GRADE 7 lists MIDs "associated with mortality of 1%, stroke of 2%, myocardial infarction of 3%, and serious gastrointestinal bleeding of 5%"; Core GRADE 2 discusses "an MID of 5 deaths per [1000]". A ratio-scale default is therefore a pmatools extrapolation.
- **The MID belongs to the outcome, not to the effect measure.** Those same Core GRADE 7 numbers "reflect the gradient of importance across these outcomes"; one default shared by every outcome erases that gradient.
- **The procedure runs the other way round.** Core GRADE 7 has users read the CI first and pin down a MID only where the verdict turns on it ("whether the MID for mortality is 2%, 1%, or less than 1%, the CI does not cross the MID threshold ... one need not specify a single particular value"). Starting from a pre-filled default inverts that order.
- **SMD 0.20 is the one sourced value**, and Core GRADE 6 hedges it: "an SMD of 0.2 is the threshold for a small and important effect", but "clinicians may be appropriately sceptical of this threshold, which is limited by large variability in the methods investigators use to calculate the SMD".
- **A margin is not a convention [v0.5.1].** Every number in the table below is a stand-in for *the smallest effect that would matter* — a property of the outcome, which is why a placeholder for it is defensible as a starting point to replace. An equivalence or a non-inferiority margin is a different kind of object: it is a **design parameter of the review's own question**, fixed in the protocol before any evidence is read, and a tool that pre-fills it has not saved the reviewer a lookup but answered the question on their behalf. So `threshold_sides = "worse_only"` and a pinned `rating_target` both refuse to proceed without a margin and both refuse **with no number in the message** (§4.5.1b, §4.7a), and `suggest_threshold()` is not extended to cover them.

```r
suggest_threshold <- function(meta_obj) {
  sm <- meta_obj$sm
  ard <- list(threshold_user = 0.05, threshold_scale = "ard",
              source = "package_convention")      # 50 per 1000
  switch(sm,
    # Binary ratio measures: ABSOLUTE first, ratio kept as $threshold_ratio.
    "OR"  = c(ard, list(threshold_absolute = ard,
                        threshold_ratio = list(threshold_user = 1.25,
                                               threshold_scale = "ratio",
                                               source = "package_convention"))),
    "RR"  = c(ard, list(threshold_absolute = ard,
                        threshold_ratio = list(threshold_user = 1.20,
                                               threshold_scale = "ratio",
                                               source = "package_convention"))),
    "HR"  = c(ard, list(threshold_absolute = ard,
                        threshold_ratio = list(threshold_user = 1.20,
                                               threshold_scale = "ratio",
                                               source = "package_convention"))),
    "RoM" = list(threshold_user = 1.10, threshold_scale = "ratio",
                 source = "package_convention"),
    "ARD" = ard,
    "SMD" = list(threshold_user = 0.20, threshold_scale = "te_scale",
                 source = "core_grade_6"),        # the only sourced default
    "MD"  = {
      sd_pooled <- compute_pooled_sd(meta_obj)
      list(threshold_user = 0.20 * sd_pooled, threshold_scale = "te_scale",
           source = "package_convention")
    },
    NULL  # unknown sm → no default
  )
}
```

`threshold_scale = "auto"` in `grade_meta()` is **unaffected** by this reordering; only the suggestion helper and the entry-gate error message changed.

**`compute_pooled_sd()` (for MD only):**

```r
compute_pooled_sd <- function(meta_obj) {
  # meta::metacont stores per-study arm SDs
  n_e   <- meta_obj$n.e
  n_c   <- meta_obj$n.c
  sd_e  <- meta_obj$sd.e
  sd_c  <- meta_obj$sd.c

  # Per-study pooled SD (Cohen's pooled formula)
  sd_per_study <- sqrt(
    ((n_e - 1) * sd_e^2 + (n_c - 1) * sd_c^2) /
    (n_e + n_c - 2)
  )

  # Sample-size-weighted average across studies
  weights <- n_e + n_c
  weighted.mean(sd_per_study, weights, na.rm = TRUE)
}
```

If `meta_obj$sd.e/sd.c` is unavailable (some metacont calls), fall back to `weighted.mean(meta_obj$seTE * sqrt(n_total / 4), n_total)` as a rough estimate.

**API surface:**

`suggest_threshold()` and `compute_pooled_sd()` are **exported** (so Shiny can pre-fill the input). The user may also call them directly from R.

**Behavior in `grade_meta()`:**

> **[v0.5.0]** `grade_meta()` still does not auto-fill `threshold`, but it no longer lets the call proceed without one either: with `threshold_type = "mid"` (the default) a missing `threshold` aborts and the error quotes the `suggest_threshold()` value. See §4.5.1.

`grade_meta()` itself does **not** auto-fill `threshold` — passing `threshold = NULL` triggers the I²-fallback path explicitly. The Shiny app calls `suggest_threshold()` to pre-fill the input field, but the *value* the user sees is what gets passed (override-able). This keeps `grade_meta()`'s behavior deterministic and reproducible: no hidden defaults at the R API level.

**Threshold conversion to TE scale** (used internally by `assess_rob()`, `assess_inconsistency()` and `assess_imprecision()`):

```r
threshold_to_te_scale <- function(threshold, threshold_scale, sm) {
  if (is.null(threshold)) return(NULL)

  scale <- if (threshold_scale == "auto") {
    switch(sm,
      "OR" = "ratio", "RR" = "ratio", "HR" = "ratio", "RoM" = "ratio",
      "ARD" = "ard",
      "SMD" = "te_scale", "MD" = "te_scale",
      rlang::abort(sprintf("Cannot auto-detect threshold_scale for sm = %s", sm))
    )
  } else threshold_scale

  switch(scale,
    "te_scale" = threshold,                # already on TE scale
    "ratio"    = log(threshold),            # convert ratio → log
    "ard"      = threshold                  # ARD: keep as-is, but special handling in OIS
                                            # (ois uses p1 = p0 + ARD)
  )
}
```

### 5.5 Imprecision — Core GRADE 2 Fig 4 flowchart (v0.5.0, breaking)

`assess_imprecision()` follows Fig 4 of Core GRADE 2 verbatim. The chosen threshold is the one the **rating target** selects (§4.5.2): ±MID for `important_effect` / `little_to_no_difference`, null (0) for `non_null_effect`.

```
Does the CI cross the chosen threshold?

  YES -> Rate down one level                                        [-1]
         Rate down two levels if either:                            [-2]
           - the CI crosses two thresholds (important benefit AND important harm), or
           - the plain language description implies more uncertainty ("may" not "likely").
         Sample size / OIS is NOT consulted on this path.

  NO  -> Is the effect implausibly large?
           No  (moderate effect) -> Do not rate down                [-0]
           Yes (large effect)    -> OIS approach:
             Continuous outcome:
               N >= OIS (or 800)        -> do not rate down         [-0]
               N <  OIS                 -> rate down one level      [-1]
               N <  30% of OIS          -> consider two levels      [-2]
             Binary outcome:
               relative risk CI ratio >= 3, or odds ratio CI ratio >= 2.5
                                        -> consider two levels      [-2]
               otherwise, calculate OIS:
                 N >= OIS               -> do not rate down         [-0]
                 N <  OIS               -> rate down one level      [-1]
             (This order is the default since v0.14.0. For the 0.11.0 to
              0.13.1 default see "Reviewer judgment and the CI-ratio
              shortcut" below.)
```

#### Reviewer judgment and the CI-ratio shortcut (v0.11.0, defaults changed in v0.14.0)

Three arguments of `assess_imprecision()`, each forwarded by `grade_meta()`, change how the "No" branch is walked. Sources: Core GRADE 2 (BMJ 2025;389:e081904) and GRADE guidance 34 (Zeng 2022, J Clin Epidemiol 150:216–224).

**`large_effect` = `"auto"` (default) / `"plausible"` / `"implausible"`, with `large_effect_rationale`.** Core GRADE 2 says to *consider* rating down when binary effects are "implausibly large (certainly relative risk reduction >40%, possibly >30%)" and "the sample size and number of events … are limited"; guidance 34 §4.1 applies the OIS when the effect is large enough "that the authors consider the results implausible". Both are judgments, and they depend on the field: the magnitude rule cannot know whether effects of that size are accepted as credible there. `"auto"` is the magnitude rule above, unchanged. `"plausible"` takes Fig 4's moderate-effect edge (`pma-impre-edge-large-no`): not rated down, OIS reported for information only. `"implausible"` enters the OIS approach (`pma-impre-edge-large-yes`) even when the magnitude rule reads the effect as moderate. Either non-default value requires a non-empty `large_effect_rationale` (abort otherwise); the Fig 4 path and the `large_effect` fact quote it beside what the magnitude rule would have said ("magnitude rule: …; reviewer judged …: <rationale>"). Not consulted on the "Yes" branch. A bad value aborts.

**`ci_ratio_shortcut` = `"always"` (default) / `"when_ois_unavailable"`. Behaviour change (v0.14.0).** `"always"` is Fig 4 as drawn: the ratio is read first, a ratio at or past the cut-off gives −2 whatever the OIS, and otherwise the OIS decides and the path quotes the ratio that was read. `"when_ois_unavailable"` was the default from 0.11.0 to 0.13.1. Guidance 34 §4.2 derives the binary CI-ratio rule from NMA simulations: a ratio past the cut-off means the sample is "very far from meeting the OIS. Therefore, authors would not need to calculate the OIS". The rule is a stand-in for the calculation. Under `"when_ois_unavailable"`, when the OIS percentage could be computed the calculation decides directly — met → `not_serious`, not met → `serious` (−1) — and the path says the shortcut was not used, reporting the CI ratio for information. The CI-ratio two-level rule fires only when the OIS could not be computed, and the path then says so. Guidance 34's binary Box 5 has no "N < 30% of OIS" two-level rule (that rule is continuous only), and pmatools adds none.

**`ci_ratio_scale` = `"fitted"` (default) / `"rr"`. Behaviour change (v0.14.0).** `"fitted"` reads the ratio on the fitted scale with Fig 4's own cut-off for it, 2.5 for an OR and 3 for an RR. `"rr"` was the default from 0.11.0 to 0.13.1: when the fit is an OR and arm-level event counts exist, the ratio is read from an RR refit of the same analysis (`update()` with `sm = "RR"`, every other setting kept; the route `.refit_low_rob()` takes) and compared with 3, Fig 4's relative-risk cut-off. The refit is used for nothing else. When no refit is possible (no arm data, a method that only fits ORs, a failed refit) the fitted OR ratio and 2.5 are used and the note says so. Other measures are unaffected.

`grade_meta(rule_set = "core_grade_bmj_2025")` defaults the two CI-ratio arguments to `"always"` / `"fitted"`, so a 0.5.x rating replays as it was made (since 0.14.0 the current rule set has the same defaults); arguments passed explicitly win. The resolved values are recorded as `$imprecision_settings` and `export_bundle()` writes them into the bundled `analysis.R`; an object without the field (made before 0.11.0) replays under `"auto"` / `"always"` / `"fitted"`.

Not automated: guidance 34 §4.3's advice to be "more restrained in rating down" when the baseline risk is very low. Record that with the scalar `imprecision` override.

**What changed from v0.2/v0.4 (breaking).** Previously the "N ≤ 30% of OIS" rule forced a two-level rate-down regardless of where the CI sat. Under Fig 4 the OIS branch is reached only when the CI is clear of the threshold *and* the effect is implausibly large, so an analysis with a moderate effect, a CI clear of the threshold and a small sample size no longer rates down at all.

**Operationalisation of "implausibly large".** The BMJ text operationalises this for binary outcomes only ("certainly relative risk reduction >40%, possibly >30%"). For continuous outcomes pmatools uses Cohen's convention (standardised effect ≥ 0.8) and **says so in the notes**, flagging it as a pmatools choice rather than a Core GRADE rule.

The ratio-scale magnitude is `1 - exp(-|log ratio|)`, which is symmetric: RR 0.60 and RR 1.667 both read 40%. Its **wording** is not symmetric, and up to v0.5.0 the note always said "relative risk reduction", so a pooled OR of 2.33 was reported as a 57% *reduction*. Since v0.5.1 an effect above the null is labelled a relative risk **increase**, stated as the equivalent reduction with the arms exchanged so the printed number keeps its meaning.

#### OIS inputs (v0.5.1)

**Direction of the binary alternative rate.** `assess_imprecision()` takes `small_values` (forwarded by `grade_meta()`, the same value `assess_rob()` receives) and derives `ois_p1` from `ois_p0` accordingly:

| `small_values` | meaning for a binary outcome | `ois_p1` |
|---|---|---|
| `"undesirable"` | a smaller value is worse ⇒ **events are desirable** (response, remission), and a benefit is an *increase* | `ois_p0 * (1 + ois_rrr)` |
| `"desirable"` | a smaller value is better ⇒ **events are undesirable** (mortality, relapse), and a benefit is a *reduction* | `ois_p0 * (1 - ois_rrr)` |

There is no third row. Up to v0.5.0 `small_values = NULL` meant "use the paper's *reduction* as written", which for an outcome whose events are desirable powered the OIS against the wrong tail; §4.5.1a makes the argument required, so that row cannot arise.

**The declared direction decides, not the observed effect.** The OIS is an a-priori power calculation for the smallest effect worth not missing, which is a property of the question — a modest *benefit* — and `small_values` is what states which way that runs. Letting the pooled estimate pick the side would make the target partly data-driven and would collapse `"desirable"` and `"undesirable"` onto the same answer whenever the estimate sits above the null. The pooled effect is nevertheless read and reported: the note says whether it agrees, and when it does not (the evidence describes a harm on this outcome) it says so explicitly rather than silently powering against the other tail.

`ois_p1` is clamped into (0, 1) — `ois_p0 * (1 + ois_rrr)` can exceed 1 on a high control-group risk — and the note says so when it clamps. An explicitly supplied `ois_p1` still takes precedence and no direction is applied to it.

**`ois_rrr = "threshold"` (v0.11.0).** Instead of a fixed modest RRR, `ois_p1` is derived from the imprecision threshold — the MID (`threshold_internal`, or `threshold_ard` when the threshold arrived as an ARD), never the null — in the same benefit direction as the table above. ARD threshold: `ois_p1 = ois_p0 ± ARD`. Ratio threshold `T` (positive on the log scale): `ois_p1 = ois_p0 · exp(±T)` for RR / HR / IRR / RoM, `odds(ois_p1) = odds(ois_p0) · exp(±T)` for an OR fit. No threshold → abort (naming the alternatives); a `ois_p1` outside (0, 1) → abort (no clamping, unlike the RRR path, because the power calculation would then be against a rate nobody chose). Since v0.11.1 that abort has the condition class `"pma_ois_threshold_out_of_range"` (`PMA_OIS_THRESHOLD_OUT_OF_RANGE_CLASS`) and carries the fields `p0`, `p1` and `how`, so a caller can recognise it without parsing the message. An explicit `ois_p1` still wins. The note and the `ois_target_rate` fact say the rate came from the threshold. Core GRADE 2's own default input remains the modest RRR, and `ois_rrr = 0.20` stays the default.

**Auto-derived `ois_sd` (continuous).** `.calc_ois()` needs both `ois_delta` and `ois_sd`. `ois_delta` has always fallen back to the Threshold; `ois_sd` had no fallback, so a continuous outcome with no reviewer-supplied SD reached Fig 4's large-effect path, found no OIS and landed on "do not rate down" with no explanation. `ois_sd` now falls back to `compute_pooled_sd(meta_obj)`, and the notes and the `ois_sd_source` fact record that it was derived rather than supplied.

**`ois_sd = 1` for SMD.** `n_arm = 2(z_α + z_β)² σ² / δ²` requires δ and σ on the same scale, and an SMD is *by construction* expressed in within-study SD units — so σ is 1 and the raw pooled SD must not be applied to a threshold that is already standardized. Deriving it from the data anyway inflated the target N by σ² (a pooled SD of 4 gives 16×, of 8 gives 64×), which reaches the rating: Fig 4's large-effect path consults the "< 30% of OIS" rule, so an inflated OIS can turn `not_serious` into `serious` or `very_serious`. MD keeps the pooled-SD derivation, where the threshold is on the raw scale.

**`ois_sd` for RoM is the coefficient of variation (v0.13.0).** The RoM threshold is a log ratio, so σ has to be on the log scale too. By the delta method the SD of `log(mean)` per participant is `SD / mean`; `.compute_log_scale_sd()` pools it over arms and studies. The raw pooled SD used before made the target depend on the unit of measurement, and could put it four orders of magnitude too high.

 `ois_sd_source` reports which of the two applied, in words. An explicitly supplied `ois_sd` still takes precedence for every measure.

**"OIS could not be computed" names the missing input.** When the OIS is still unavailable, the Fig 4 path string names which of `ois_p0` / `ois_p1` / `ois_delta` / `ois_sd` was missing, or says that the analysis carries no complete arm-level sample sizes to compare against.

**CI ratio** (Fig 4 caption) is the upper CI limit divided by the lower limit on the ratio scale.

**Notes** record which Fig 4 path produced the judgment, including which CI-ratio rule fired and the continuous 400-per-group (total N 800) rule of thumb.

#### One-sided threshold tests (v0.5.1)

`assess_imprecision(threshold_sides = )` takes the same two values `grade_meta()` takes and is specified in full in §4.5.1b: `"both"` is the two-sided question, byte-for-byte unchanged; `"worse_only"` makes **only `crosses_threshold`** one-sided, on the side `.threshold_worse_sign(small_values)` names, and leaves `crosses_both_thresholds` at its two-sided `±T` definition so that the set of intervals earning `−2` can only shrink. The boolean table, the monotonicity argument and the reductio that rules out a one-sided `−2` branch all live in §4.5.1b, which is where a reader looking for *"why is my non-inferiority rating not −2"* should land. `.classify_imprecision()`'s body is untouched and `.IMPRE_FIG4_NODE_IDS` gains no id.

What this section owns is the **output** side of it:

- **The `threshold_position` fact and the `thresh_str` clause of the notes fork.** "crosses one Threshold" is unreadable on a one-sided test (which one?), and "within Threshold" is false of an interval that ran far past the *better* side. Under `worse_only` the three strings are `"crosses the Threshold on the worse side"`, `"stays inside the Threshold on the worse side"` and `"entirely beyond the Threshold on the worse side"`, each suffixed with the side actually chosen and the `small_values` that chose it, so a reader can check the direction without reading the call. `crosses_both_thresholds` is tested **first even under `worse_only`**, because on that branch it is what earned the `−2`, and its string says the two-level branch is deliberately still two-sided.
- **A machine-readable `threshold_zone` fact beside it.** `PMA_IMPRE_THRESHOLD_ZONES` is `c("within", "crosses", "beyond")`, emitted as the fact `threshold_zone` whenever a threshold zone applies at all — on both sidedness settings, and on the null-threshold path where a Threshold exists but the rating is against the null. The plain-language families of §5.5c must branch on the zone and **must not parse the prose to do it**, which is the same rule §5.6 states for every other fact. The three values are exhaustive and mutually exclusive over any interval; `test-imprecision.R` proves that over a grid rather than asserting it. It is a **machine-only** fact (`.FACT_KEYS_MACHINE_ONLY`): it restates for a renderer what `threshold_position` already says for a reader, and a bare `"within"` in a Summary of Findings footnote would say nothing to anybody.
- **The Fig 4 path string names the worse side**, through `threshold_label`, and the `two_level_manual` prompt gains a `worse_only` arm naming the null-to-margin region.

**Manual override.** A scalar `imprecision` (with mandatory `imprecision_rationale`) bypasses this assessment entirely (v0.4.0). It bypasses the `threshold_sides` gate with it, which is why `grade_meta()` calls `.check_threshold_sides()` itself once the rating target has resolved rather than relying on `assess_imprecision()` alone; on that branch no facts are recorded, so `$threshold_zone` is `NULL` and the plain-language column that reads it is dropped.

### 5.5a Publication bias — trim-and-fill is a diagnostic, never a decision

`assess_pubias()` implements Core GRADE Guide Fig 9-1 (formerly Core GRADE 4 Fig 5; §5.5d), and **neither figure has a trim-and-fill node**. `meta::trimfill()` therefore reaches no judgment in this package, has not since v0.5, and MUST NOT start to: what the figure asks at Q3 is the qualitative question whether asymmetry "strongly suggests publication bias", and that is the reviewer's to answer.

What the trim-and-fill computation does supply is one of the numbers that answer is made on, and as of **0.5.1** pmatools states it rather than leaving the reviewer to eyeball two pooled estimates. `R/pubias_trimfill.R`:

```r
.pubias_trimfill_inflation(te_original, te_adjusted, small_values = NULL,
                           threshold = PMA_ROB_INFLATION_THRESHOLD)
# -> list(assessable, ratio, favourable, exaggerated, threshold)
.pubias_trimfill_line(inflation, te_original, te_adjusted, format_te)
# -> the one sentence the host application prints
```

- **Same shape as the risk-of-bias direction check** (`.assess_bias_direction()`, §5.1): is the estimate that may be exaggerated more than a fifth further in the direction that favours the intervention than the comparator that is meant to be free of the bias? Only the comparator differs. Risk of bias compares the whole body against its low-RoB subset; here the **original** pooled effect is the possibly exaggerated side and the **trim-and-fill adjusted** effect is the reference. `ratio = (|TE_original| − |TE_adjusted|) / |TE_adjusted|`, and the `favourable` gate reads `small_values` exactly as §5.1 does (`"undesirable"` → `TE_original > TE_adjusted`; `"desirable"` → the mirror; `NULL` → magnitudes only).
- **It shares `PMA_ROB_INFLATION_THRESHOLD`** (0.20). The two checks ask one question and a reviewer reads their answers on adjacent tabs, so two constants holding the same number by coincidence would mislead the first time one of them moved. What is deliberately **not** shared is the per-analysis knob: `grade_meta(rob_inflation_threshold = )` tunes a *rating*, and routing it here would let a rating parameter move a display that rates nothing.
- **Rule 1 of §5.1 has no counterpart** — this comparison is given no threshold, so a pair of near-null estimates can report a large percentage. `.pubias_trimfill_line()` prints both estimates beside the percentage so a reader can see that is what happened, and labels the whole sentence "reference only, rates nothing".
- **An adjusted estimate on the other side of the null is not a percentage (v0.13.0).** The line then says that the adjustment moves the estimate across the null (`crosses_null`), instead of a relative change that would read "-67% larger".
- Unassessable inputs (either estimate non-finite, or `|TE_adjusted|` at or below 1e-9) return `assessable = FALSE` and are reported as *not assessable*, never as *no concern*. An unrecognised `small_values` is an error.

### 5.5b Publication bias — the reference-tab status dots (0.5.1)

The same principle as §5.5a, applied to three diagnostics rather than one. A host application that shows the funnel plot, the trim-and-fill funnel and a missing-results table on separate tabs shows the reviewer one of them at a time, and a reviewer who never opens the other two never learns they disagreed. `R/pubias_status.R` and `R/pubias_missing.R` supply a one-glyph verdict per tab. **None of them rates anything**: no value returned here reaches `assess_pubias()` or `grade_meta()`, and `test-pubias_status.R` is the standing structural guard on that.

```r
.pubias_funnel_dot(p, feasible, k_ok, rare_flow, alpha, strong_alpha)
.pubias_trimfill_scale(te_original, te_adjusted, sm, binary, baseline_risk,
                       threshold_abs1000, threshold_internal, p1_from_ratio)
.pubias_trimfill_dot(...)          # the same formals, plus small_values, k_ok,
                                   #   k, i2 (caution note only)
.pubias_missing_tipping(...)       # -> list(step, state, reason, delta_star,
.pubias_missing_dot(...)           #         se_new, capped, n_not_measured,
                                   #         n_undirected)
# every *_dot() -> list(state, reason); state is one of PMA_PUBIAS_DOT_STATES
```

- **Four states, and the fourth is not a colour.** `PMA_PUBIAS_DOT_STATES` is `c("green", "amber", "red", "unknown")`. Each of these diagnostics declines to compute on exactly the sparse data where reporting bias is most likely, so "not computed" rendered as a colour would read as "nothing found". Every `"unknown"` carries the reason in `$reason`, for the caller to show as a tooltip.
- **Funnel** — Egger's p in three bands: 🟢 at `p >= alpha`, 🟡 at `strong_alpha <= p < alpha`, 🔴 at `p < strong_alpha`. `alpha` is a formal because the host already names 0.05 for the sentence it prints under the funnel; `strong_alpha` (`PMA_PUBIAS_EGGER_STRONG_ALPHA`, 0.01) exists only on the dot. `rare_flow` is checked **before** `k_ok`: below k = 10 Egger is underpowered, whereas on sparse binary data it is invalid, and letting an invalid p value paint a 🔴 is what the ordering avoids.
- **Trim-and-fill** — `.assess_bias_direction()` (§5.1) called on the pair (original, adjusted), with the adjusted effect passed as a single-element low-RoB pool of unit standard error so that its inverse-variance mean *is* that effect. A call, not a copy: `PMA_ROB_INFLATION_THRESHOLD` and the five rules stay in one place. `not_serious` → 🟢, one level → 🟡, two levels → 🔴, `rule = NA` → ⚪.
- **The comparison runs on a scale whose null is zero** — absolute risk difference per 1,000 for a binary outcome, the internal scale for MD / SMD / RoM. `|OR| = 2.0` and `|OR| = 0.5` are equidistant from the null in fact and four-fold apart on the raw measure, so every zone and magnitude rule would be wrong for one of them. `.pubias_trimfill_scale()` owns the decision; the event-rate map is **injected** rather than reimplemented (the host already owns one), and with none supplied a binary outcome is ⚪ rather than silently converted. No baseline risk is ⚪ for the same reason: a silent scale change is what the split exists to prevent.
- **Trim-and-fill caution (0.9.2).** `.pubias_trimfill_dot()` and `.pubias_trimfill_line()` take `k` and `i2` (I² as a proportion, as {meta} stores `$I2`). When `i2 >= PMA_PUBIAS_TRIMFILL_CAUTION_I2` (0.50; Cochrane Handbook ch. 10, "may represent substantial heterogeneity") or `k < PMA_PUBIAS_TRIMFILL_CAUTION_K` (10; the minimum for funnel-asymmetry methods, Sterne et al., BMJ 2011), a sentence stating the actual k / I² is appended: trim-and-fill can add studies that are not missing, or mis-estimate the adjustment, when studies are few or heterogeneity is substantial (Terrin et al., Stat Med 2003; Peters et al., Stat Med 2007), so the adjusted estimate is read with caution. A note only — the dot's state and the line's verdict are unchanged. Both constants live in `R/pubias_trimfill.R`.
- **Missing results** — the tipping-point algorithm, fully specified in `shiny/SPEC.md` §3.4.8a. A pooled interval that spans the threshold has a tipping point on each side; both go through steps 5 and 6 and the more serious state is shown (v0.13.0; before, only the nearer one was judged). `Not measured` rows count in `m` and the imputed weights but take no part in the direction gate (RoB-ME: a never-measured result cannot have been selectively unreported); an all-`Not measured` table is still capped at 🟡. Undirected rows stay unconstrained, and the tooltip says so when they alone keep the direction gate shut. Assume the `m` missing studies share one effect `δ`, hold `tau^2` at its observed value, and solve `δ* = (W_tot*(T ± 1.96*se_new) − W_obs*TE_obs) / W_miss` in closed form. Six ordered steps, of which the order is the load-bearing part: `δ = TE_obs` changing the conclusion on precision alone is 🔴 and must be asked before the magnitude comparison, which on its own would call that case reassuring.

### 5.5c Plain language for an equivalence or a non-inferiority question (v0.5.1)

`PLAIN_LANGUAGE_FRAMES` (`R/plain_language.R`) grew two new top-level families, `equivalence` and `non_inferiority`, beside the existing `null` and `mid`. Neither is GRADE wording, and the wording of that disclaimer is part of the specification.

**Core GRADE 6 Box 1 has no counterpart for either question.** Box 1 writes exactly two columns — the null and the MID — and neither of them states a claim about *a margin having been respected*. So every cell of the two new families carries a new provenance tag, documented in the same comment block as `[Box 1]` / `[Table 3]` / `[composed]`:

```
[pmatools; no Box 1 counterpart]
```

No cell of either family may claim `[Box 1]` or `[composed]`. `[composed]` is reserved for assembly from a Box 1 qualifier applied to a Box 1 frame, and here there is **no Box 1 frame to apply one to**. What the two families do take from Box 1 is its **grammar** — actor, one certainty adverb, predicate, outcome — and nothing else of it. They must not be cited as GRADE wording. `test-plain_language.R` audits the tag count and the absence of the other tags.

**The axis is the zone, not the direction.** Both questions are about a **boundary**, which is why the existing increase / decrease / little axis misfires on them: "increases mortality" answers a question nobody asked of an equivalence rating. The key is the `threshold_zone` fact of §5.5, read off the object:

| zone | what it says about the interval |
|---|---|
| `within` | the CI has not reached the margin (on the worse side, under `threshold_sides = "worse_only"`) |
| `crosses` | the margin lies inside the CI |
| `beyond` | the CI lies wholly past the margin |

**Three values, not two,** and the third is the point of it: an interval lying *entirely* beyond an equivalence margin does not "may exceed" the margin, it exceeds it, and because the rating target is pinned (§4.5.2) Fig 2 will not flip the wording back. The families are **direction-free** — direction lives in the Effect column of the table, and a margin question is symmetric about the comparator by construction. `Very low` is unaffected: `PLAIN_LANGUAGE_VERY_LOW` is already zone- and direction-neutral and spans every family, and its early return in `.plain_language()` sits **above** all family resolution. The single-adverb rule (`R/plain_language.R`'s own "One adverb per certainty level" note) is kept: `""` / `"probably"` / `"may"`, one modal per cell, audited.

**The eighteen cells**, as predicates following the actor, with `%s` the outcome:

| family | certainty | zone | predicate |
|---|---|---|---|
| `equivalence` | High | `within` | `results in a difference in %s that lies within the equivalence threshold` |
| | | `crosses` | `results in little to no difference in %s, but a difference beyond the equivalence threshold is not excluded` |
| | | `beyond` | `results in a difference in %s that lies beyond the equivalence threshold` |
| | Moderate | `within` | `probably results in a difference in %s that lies within the equivalence threshold` |
| | | `crosses` | `probably results in little to no difference in %s, but a difference beyond the equivalence threshold is not excluded` |
| | | `beyond` | `probably results in a difference in %s that lies beyond the equivalence threshold` |
| | Low | `within` | `may result in a difference in %s that lies within the equivalence threshold` |
| | | `crosses` | `may result in little to no difference in %s, but a difference beyond the equivalence threshold is not excluded` |
| | | `beyond` | `may result in a difference in %s that lies beyond the equivalence threshold` |
| `non_inferiority` | High | `within` | `is not worse than the comparator in %s by more than the non-inferiority threshold` |
| | | `crosses` | `is not worse than the comparator in %s by more than the non-inferiority threshold, but a larger difference is not excluded` |
| | | `beyond` | `is worse than the comparator in %s by more than the non-inferiority threshold` |
| | Moderate | `within` | `is probably not worse than the comparator in %s by more than the non-inferiority threshold` |
| | | `crosses` | `is probably not worse than the comparator in %s by more than the non-inferiority threshold, but a larger difference is not excluded` |
| | | `beyond` | `is probably worse than the comparator in %s by more than the non-inferiority threshold` |
| | Low | `within` | `may be no worse than the comparator in %s by more than the non-inferiority threshold` |
| | | `crosses` | `may be no worse than the comparator in %s by more than the non-inferiority threshold, but a larger difference is not excluded` |
| | | `beyond` | `may be worse than the comparator in %s by more than the non-inferiority threshold` |

Every `High × crosses` cell is kept even though the automated path cannot reach it — crossing the rating threshold forces at least `−1`, so certainty is at most Moderate. A **missing** cell returns `NULL` and silently drops the whole column, which is a worse failure than an unreachable string.

**Family resolution, in one place.** `.plain_language()` gained exactly two named, defaulted parameters, `frame_family = NULL` and `threshold_zone = NULL`. `threshold_type` is deliberately **not** widened: it is a value users pass to `grade_meta()`, and adding `"equivalence"` to its enum would make a presentation choice look like a threshold choice. The order is:

1. `frame_family`, when it names a family;
2. otherwise `threshold_type`, exactly as before.

`.plain_language_for()` resolves the family from a rated object, also in one place: `x$plain_language_frame`, else `"non_inferiority"` when `identical(x$threshold_sides, "worse_only")`, else `NULL`. For the two new families the lookup key is the zone, and a **missing or unrecognised zone returns `NULL` and drops the column** — the same rule the missing-direction path already follows, and for the same reason: there is no zone-free wording to fall back on.

**Backward compatibility is exact, not approximate.** A pre-existing `pmatools` object carries none of `$plain_language_frame`, `$threshold_sides` or `$threshold_zone`, so the resolution above returns `NULL`, the family falls back to `threshold_type`, and the cell reached is the cell that was reached before. `test-sof_bmj.R` asserts a pre-existing-shaped object renders the pre-existing sentence.

**`"equivalence"` is never inferred.** It would be easy to read `threshold_type == "mid"` plus a pinned `"little_to_no_difference"` target as an equivalence question, and it must not be: that combination is a legitimate pre-existing manual override, and reinterpreting it would change the wording of ratings already made. That is precisely why there are **two** new `grade_meta()` arguments rather than one — `threshold_sides` carries the judgment, `plain_language_frame` carries the wording, and neither is derived from the other except for the single `worse_only → non_inferiority` fallback above. `.check_plain_language_frame()` validates the argument and lives in `R/plain_language.R`, the file that owns the families; it is **not** classed `"pmatools_threshold_gate"`, because it changes no judgment and `grade_meta_multi()` should demote it like any other per-outcome failure. `R/sof_bmj.R` needs no change at all.

### 5.5d Publication bias — Core GRADE Guide Fig 9-1 (formerly Core GRADE 4 Fig 5) [v0.6.0 — breaking]

`assess_pubias()` follows **Fig 9-1 of the Core GRADE Guide**, which supersedes Core GRADE 4 Fig 5 as pmatools' source for this domain. The nodes, in evaluation order:

| Node | Guide wording (abridged) | pmatools input | "Yes" | "No" |
|---|---|---|---|---|
| Q0 [new] | Did the studies show an important effect? | computed; `pubias_important_effect` overrides | go on to Q1 | **do not rate down** (stop) |
| Q1 | Are most studies small and industry sponsored? | `pubias_small_industry` | rate down | go on |
| — | registry rule-out (a pmatools input, not a node of either figure) | `pubias_registry_complete` | do not rate down (stop) | go on |
| Q2 | Are there 10 or more studies? | computed (`k`, or `rare_flow`) | Q3 | Q4 |
| Q3 | Is there visual asymmetry and/or statistical significance (Egger's test)? | Egger p < 0.05, or `pubias_funnel_asymmetry` | rate down | do not rate down |
| Q4 | Are unpublished studies documented (e.g., registry of FDA)? | `pubias_unpublished` | rate down | do not rate down |

Q1–Q4 logic is **unchanged** from 0.5.1; only Q3's wording follows the Guide ("visual asymmetry and/or statistical significance").

**Q0 is answered from the data unless the reviewer answers it.** `.pubias_important_effect()`, with `TE` the pooled estimate on the analysis scale and `M` the rating target's threshold as handed to Imprecision (`target_info$threshold_for_imprecision`):

- `M` finite and > 0: **yes iff `|TE| > M`** — the estimate lies beyond the threshold on either side of the null (strict, like the Imprecision zones).
- no usable `M` (NULL, NA or 0 — the null threshold, or a `non_null_effect` target): yes iff `TE != 0`. The note says the node then **effectively always answers yes**, which it does.
- `TE` not available: **yes**, assumed (conservative), with a note.

A manual `pubias_important_effect = "yes"` needs no rationale (it only lets the remaining nodes run); **`"no"` requires `pubias_rationale`**, because it rules the domain out on the reviewer's word. Any other value aborts. On "no" the judgment is `"not_serious"`, the notes say the remaining nodes are not evaluated and list any of their inputs that were supplied anyway, and `flow_path` is `node-q0 → edge-q0-no → leaf-nodown-q0`. Every route records an `important_effect` fact (`numeric` 1 / 0; `value` names auto or manual). Every other route's `flow_path` now starts `node-q0 → edge-q0-yes`.

The notes prefix the node with `"Q0:"`, keeping `"Q1:"`–`"Q4:"` for the nodes they already named, so a 0.5.x note stays comparable line for line.

**Skipping Q0 (v0.8.0).** `assess_pubias(pubias_ask_q0 = FALSE)` — what `grade_meta(rule_set = "core_grade_bmj_2025")` passes (§5.0a) — does not evaluate the node: the walk starts at Q1 and runs as 0.5.x did, the note opens with `.PUBIAS_Q0_NOT_ASKED_NOTE`, the `important_effect` fact reads `"not asked (…)"` with `numeric` `NA`, and `.pubias_drop_q0_path()` removes `node-q0` / `edge-q0-yes` from every route's `flow_path`. The default is `TRUE`. Supplying `pubias_important_effect` with `FALSE` aborts.

**Consequence (breaking).** An outcome whose pooled estimate sits inside the threshold is no longer rated down for publication bias, whatever Egger's test or the documented unpublished studies say. With a null threshold nothing changes in practice.

**The drawing (`inst/figures/pubias.svg`).** Q0 is drawn above Q1 with its "No" leaf to the right, and the box carries the line *"Computed from the pooled estimate and the threshold."*, the same convention §5.7 uses for the study-count box. `.PUBIAS_FIG5_NODE_IDS` (name kept) gains `pma-pubias-node-q0`, `pma-pubias-edge-q0-no`, `pma-pubias-leaf-nodown-q0` and `pma-pubias-edge-q0-yes`. The caption cites Core GRADE Guide Fig 9-1 (formerly Core GRADE 4 Fig 5).

### 5.6 Structured domain facts (v0.5.1)

The container is **domain-agnostic**: `.fact(key, label, value, numeric = NA)` builds one row, `.facts(...)` binds the non-`NULL` ones into a tibble, and the assessors attach it to their `make_domain_row(facts = )`. `grade_meta()` collects the non-`NULL` results into `$domain_facts`, keyed by domain name; a domain that records nothing is simply absent from the list. Reached with `domain_facts()` (§4.15).

**Facts are recorded on every branch, including the ones that do not rate down** — the assessors decide what is *true*, the renderers decide what to *show*. The prose in `$domain_assessments$notes` stays authoritative and byte-identical; every fact restates something already in it.

| Domain | `key` | `numeric` |
|---|---|---|
| Risk of bias | `high_rob_studies` | count of high-RoB studies |
| | `high_rob_weight_share` | weight share (or the count-share fallback, which the `value` string names as such) |
| | `estimate_shift` | `inflation_ratio` (absent when no estimate comparison ran: the default dominated route, `n_high == 0`) |
| | `fig2_branch` | the Fig 7-2 route as prose; `numeric` is the legacy direction-of-bias rule number when `rob_direction_check = TRUE` fired one, `NA` otherwise. Key name kept from 0.5.x |
| Inconsistency | `i2` | I² in per cent |
| | `tau2` | τ² |
| | `q_pvalue` | Cochran Q p value |
| | `zone_counts` | k (the `value` names the **chosen** threshold, Core GRADE 3 Fig 2 node 2) |
| | `zone_decision` | largest single-zone share |
| Imprecision | `confidence_interval` | — |
| | `crosses_null` | — (`"yes"` / `"no"`) |
| | `threshold_position` | — (omitted when no MID zone applies). Under `threshold_sides = "worse_only"` the `value` names the worse side and the `small_values` that chose it (§5.5) |
| | `threshold_zone` | — (`"within"` / `"crosses"` / `"beyond"`, `PMA_IMPRE_THRESHOLD_ZONES`; v0.5.1, omitted when no MID zone applies). **Machine-only** — see `.FACT_KEYS_MACHINE_ONLY` below. It is what the plain-language families of §5.5c branch on, so they never parse `threshold_position`'s prose |
| | `ois` | observed / target ratio; the `value` says `"not applied on this Fig 4 path"` when Fig 4 did not consult it |
| | `ois_target_rate` | `ois_p1` (v0.5.1; recorded only when `ois_p1` was derived rather than supplied — the `value` names the direction and why it was chosen) |
| | `ois_sd_source` | `ois_sd` (v0.5.1; recorded only when it was derived rather than supplied — the `value` says whether it is the pooled within-study SD or the SMD's σ = 1) |
| | `fig4_path` | — |
| | `ois_used` | — (`"yes"` / `"no"`) |
| Publication bias | `important_effect` | 1 / 0 — the Q0 answer (v0.6.0; §5.5d); the `value` says whether it was computed or supplied |
| | `k` | effective study count (`.pubias_effective_k()`). The `value` is the **bare count** as of 0.5.1; it used to read `"12 (Q2 threshold: 10)"`, and a SoF footnote is the one place a reader meets that string with no flowchart beside it to say what a "Q2" is. The threshold survives in the prose note (`"k = 12 >= 10"`) |
| | `egger_p` | Egger p value, recorded only when the test actually ran |
| Indirectness | `flow_path` only | recorded only when assessed from `indirectness_subdomains`: the union of the Fig 8-2 routes of every row, in vocabulary order. The fuller structured record is `x$indirectness_subdomains`. Being machine-only, it never makes Indirectness a footnoted domain on its own (`.rated_down_fact_domains()` counts readable facts) |
| Risk of bias, Inconsistency, Imprecision, Publication bias | `flow_path` | the flowchart path taken; see §5.7 |

Keys are **stable API**: a consumer branches on `key`, not on the wording of `label` or `value`.

`flow_path` and `threshold_zone` are **machine-only**: `.FACT_KEYS_MACHINE_ONLY` in `R/domain_row.R` lists them and
`.drop_machine_only_facts()` filters it out before facts are rendered as prose, so it
never reaches a Summary of Findings footnote. Anything else added for a renderer rather
than a reader belongs in that constant too.

### 5.7 Decision flowcharts and the node vocabulary (v0.5.1)

All five domains route their judgment through a flowchart and ship a drawing of it:
Risk of bias (Core GRADE Guide Fig 7-2, formerly Core GRADE 4 Fig 2), Inconsistency
(Core GRADE 3 Fig 2), Imprecision (Core GRADE 2 Fig 4), Publication bias (Core GRADE
Guide Fig 9-1, formerly Core GRADE 4 Fig 5) and, since 0.7.0, Indirectness (Core GRADE
Guide Fig 8-2, `inst/figures/indirect.svg`).
Up to 0.5.2 Indirectness had none, because the BMJ Core GRADE 5 paper grades it on a
gradient (Table 2) and draws no algorithm; the Guide's chapter 8 added one.

**Indirectness - Fig 8-2.** Four parallel branches under one root. Population,
Intervention and Comparison each have a question node, a "no" leaf (do not rate down)
and a "yes" edge into one shared similarity node, whose three leaves are do not rate
down / rate down once / rate down twice. Outcome asks whether the outcome is a
surrogate: yes leads to the pathway node (very close / close / far), no to the
definition node (yes / no). The drawing places the definition node below the pathway
leaves rather than beside them, for room. Departures, stated in the caption and the
`<desc>`: the worst-case combination of the branches is pmatools', and legacy-scale
answers are drawn as described in §4.5.3. The caption carries the Guide's "very close"
footnote in brief. Only the subdomain-table shape walks the figure; its `flow_path` is the
**union** of every row's route (`.indirectness_flow_path()`), in vocabulary order rather
than traversal order, because several routes are lit at once. The app draws it on the
Indirectness tab under the subdomain table rather than under a verdict.

**These are pmatools' own diagrams, not reproductions of the BMJ figures.** They differ
from the source on purpose — the Risk-of-Bias chart's substantial-differences node is
answered by pmatools' own numeric reading (§5.1, stated in its caption and `<desc>`),
the publication-bias chart carries a pmatools node that is not one of Figure 9-1's and
computes the Guide's first node from the data (§5.5d), and the Inconsistency edges are labelled with pmatools' numeric surrogates
(I² > 30%, the 0.80 / 0.20 zone shares) which Core GRADE declines to quantify. Each
figure says so in its `<desc>` and names the source figure in its caption.

**A chart draws decisions, not commentary (v0.5.1).** Three prunings follow from that:

- The Risk-of-Bias chart **starts at the dominance node**. It used to open with "Any
  study at high risk of bias?", whose "no" branch is not a decision — with no high-risk
  study the dominance share is 0, which is below the gate, and there is nothing to
  exclude. That case now routes through the surviving chart
  (`dominance → dominance-no → appreciable → appreciable-magnitude → magnitude →
  magnitude-similar → leaf-all`), which is where it always belonged, so
  `.ROB_FIG2_NODE_IDS` no longer carries `pma-rob-node-anyhigh`,
  `pma-rob-leaf-nohigh` or the two `anyhigh` edges. (The `appreciable-no` edge
  this route was once described as taking is itself deleted — see §5.1a.)
- (Superseded in v0.6.0 by the Guide Fig 7-2 redraw, §5.1a, which drops the direction
  node altogether.) The Risk-of-bias chart drops the six numbered direction-of-bias rule boxes and
  merges the magnitude node's *not assessable* answer onto its *similar* edge
  (0.5.1). Eight ids leave `.ROB_FIG2_NODE_IDS` with them. The rules still decide
  the judgment; they are reported on the `fig2_branch` fact rather than drawn.
  §5.1a is the full account.
- The Publication-bias chart's questions are **unnumbered**. The Q1–Q4 labels came from
  Core GRADE 4 Fig 5, but the chart interleaves a pmatools node between Q1 and Q2, so
  the numbering on screen described neither the source nor the route. The wizard
  headings and `PUBIAS_NODE_TITLES` in the app dropped their prefixes with it. The
  `"Q1:"`–`"Q4:"` prefixes inside the domain **notes** stay: those travel into
  `evidence_profile()` and the `.docx`, where they are the ordered machine-readable
  record of the assessment and no figure is present to disagree with them.
- The Publication-bias chart drops its two "qualitative assessment required" leaves.
  Both were reached with judgment `"not_serious"`, so they are drawn as the `nodown` leaves they
  are; the qualitative caveat is carried by the note and the `rlang::warn()`, which is
  where a reader can act on it.

**A node that is not an ordinary question says so in words, on the box (0.5.1).** Two
boxes of the Publication-bias chart are not questions put to a reviewer, and each now
carries a third line saying which kind it is: the registry box reads *"A pmatools input;
the source has no such node."* and the study-count box reads *"Computed from the analysis,
never asked."* Both used to be signalled some other way and neither reached a reader who
had only the figure. The registry box was drawn with a **dashed outline**, which reads as
"provisional" or "not reached yet" on a chart whose whole job is to show which boxes an
analysis went through; the `.pma-fc-pmatools` class and its `stroke-dasharray` rule are
deleted from `FC_STYLE`, along with `fc_box()`'s now-unused `extra_class` argument. The
study count was explained only by a line of app copy under the chart. Node and edge ids
are unchanged, so no `flow_path` moved; the SVG grew from 592 to 626 units and every
coordinate below the registry box shifted down.

**Where they live.** `inst/figures/<figkey>.svg` is canonical, with `<figkey>` one of
`rob`, `incon`, `impre`, `pubias`. `man/figures/` carries byte-identical copies so
roxygen's `\figure{}` can resolve them, regenerated by `data-raw/build_figures.R`; a
test asserts the two directories agree, so drift fails the build instead of shipping.
`inst/` is staged wholesale into the app bundle, so the app reads the same file the
package documents.

> **No figure lookup may live in `R/`.** `stage_bundle.R`'s `system.file()` rewrite is
> templates-only (`TPL_LOOKUP_PAT` hard-codes the literal `"templates"`), so a
> `system.file("figures", …, package = "pmatools")` call would resolve to `""` in the
> deployed app *and* be reported as a survivor by the check `deploy.R` fails on. The
> loader is app-side: `pma_flowchart()` in `shiny/R/ui_helpers.R`.

**Node vocabulary.** Every decision box, edge and terminal in an SVG carries
`id="pma-<figkey>-<kind>-<slug>"` with `<kind>` one of `node`, `edge`, `leaf`. Each
assessor declares the ids it can emit as a constant beside itself —
`.ROB_FIG2_NODE_IDS`, `.INCON_FIG2_NODE_IDS`, `.IMPRE_FIG4_NODE_IDS`,
`.PUBIAS_FIG5_NODE_IDS`, `.INDIRECT_FIG82_NODE_IDS` — and every `return()` records the
ids it traversed in the `flow_path` fact, space-separated, in order (Indirectness: the
union of its rows' routes, in vocabulary order).

`tests/testthat/test-flowchart-nodes.R` holds the two halves together: the constant
must be a subset of the ids actually present in the SVG, an emitted `flow_path` must
only name ids in the constant, and the `inst/` and `man/` copies must be byte-identical.
Adding a branch without drawing it, or renaming a node in the SVG, fails there.

**PDF manual.** `\figure{}` is emitted under `\if{html}{}` only. Rendering SVG to PNG
for the LaTeX manual would need a new dependency, which §1 of `CLAUDE.md` makes
expensive for no reader benefit, so the LaTeX branch carries a pointer to the HTML help
instead.

---

## 6. Test matrix

`tests/testthat/`:

| File | Coverage |
|---|---|
| test-grade_meta.R *(existing)* | Existing tests preserved; add `rob_inflation_threshold = 0` to those that exercise old "always rate down when small_values = NULL" behavior |
| test-data_ingest.R *(new)* | long & wide CSV/data.frame/clipboard, mapping, format auto-detect, missing optional columns, validation errors |
| test-run_ma.R *(new)* | binary OR/RR with method × method.tau matrix, continuous SMD/MD/RoM, hakn/prediction auto k>=3, subgroup, error on invalid sm |
| test-export_bundle.R *(new)* | ZIP generated; all 9 files present; `analysis.R` is syntactically valid R (`parse()` succeeds); `analysis.R` reproduces same `meta::TE.random` when run via `Rscript` |
| test-domain_rob.R *(new)* | inflation threshold 0/0.05/0.10/0.20 boundary, dominated + below-threshold = "no", dominated + above-threshold = "serious", both `small_values` directions (the `NULL` path was removed in v0.5.1, §4.5.1a) |
| test-inconsistency_threshold.R *(new)* | manual flowchart (3 paths: ci_diff=no / majority_one_side / opposite_sides×subgroup); auto Step 1 = I² > 30% only (Q-test no longer used); auto Step 2 3-zone tally (≥80% max-zone share, ≥20% each-side share) with and without a Threshold; the I² / zone / ICEMAN provenance caveats appear in the notes |
| test-threshold_scale.R *(new)* | `threshold_scale = "auto"` correctly maps OR/RR/HR/RoM → log, MD/SMD → te_scale, ARD → ard; abort on unknown sm |
| test-suggest_threshold.R *(new)* | defaults match table for OR/RR/SMD/MD/ARD/RoM; MD default = 0.2 × pooled SD; unknown sm returns NULL |
| test-chinn.R *(new)* | numerical accuracy of factor π/√3, NA propagation, sof_table integration with convert_smd_to_or = TRUE |

**Added since v0.2** (the files actually on disk are authoritative; `test-threshold_scale.R` and `test-suggest_threshold.R` were folded into other files):

| File | Coverage |
|---|---|
| test-rating_target.R | Core GRADE 2 Fig 2 target derivation, manual override + mandatory rationale, `threshold_type` entry gate; §4.5.2: the placeholder-offering gate is **not** reached with a pinned `rating_target` or `threshold_sides = "worse_only"`, and neither of the two surviving aborts contains a number |
| test-imprecision.R | Fig 4 paths (§5.5), CI-ratio rules, OIS branch reachability; §4.5.1b `threshold_sides`: **golden invariance** (`"both"` is `identical()` to the argument omitted, over a grid of CIs × `sm` × `small_values`), **monotonicity** (`downgrade(worse_only) >= downgrade(both)` over the same grid wherever `worse_only` still crosses the threshold — the test that rules out the rejected one-sided `−2` — together with the two named OIS-branch exceptions to the global form), the boolean table on both signs, both `.check_threshold_sides()` aborts, and `threshold_zone` exhaustive and mutually exclusive |
| test-imprecision-ois-judgment.R | §5.5 v0.11.0: `large_effect` (plausible / implausible, rationale required, enum gate, flow edge taken), `ci_ratio_shortcut` (a calculated OIS decides; the legacy rule set and `"always"` + `"fitted"` reproduce the old `very_serious`), `ci_ratio_scale` (RR refit read against 3 when the OIS is unavailable; fallback without arm data), `ois_rrr = "threshold"` (ratio RR / OR, ARD, abort without a threshold or outside (0, 1), `ois_p1` precedence) |
| test-rob_flowchart.R | Core GRADE 4 Fig 2 (§5.1): dominance gate, the 5 zone rules, `analysis_set`, refit propagation, and Step 2b's rule → leaf mapping (each rule's leaf and `flow_path`, the direction gate reading a shift as "similar", rule 5 leaking no depth, the departure disclosure on both leaves) |
| test-domain_rob.R | inflation threshold boundaries, `rob_some_concerns`, `rob_overrides`, the `small_values` direction gate deciding rule 2 vs rule 3 (§4.5.1a) |
| test-indirectness_subdomains.R | PICO table normalisation, worst-case rollup, scalar override |
| test-sof_bmj.R | BMJ SoF layout, Difference column, plain language summaries |
| test-multi_outcome.R | `run_ma_multi()`, `grade_meta_multi()`, ordering, the hierarchical bundle layout |
| test-override-rationale.R | every mandatory `*_rationale` (v0.4.0) |
| test-threshold_absolute.R | `threshold_scale = "ard"` + `threshold_baseline` conversion |
| test-domain_pubias.R, test-evidence_profile.R, test-grade_report.R, test-plot_forest_rob.R, test-plot_forest_subgroup.R, test-rare_events.R, test-sof_table.R | as named |
| test-plain_language.R | Core GRADE 6 Box 1 statement selection from certainty × `threshold_type` × `rating_target` × sign; the one-adverb rule; the omit-the-column cases; §5.5c: the golden table for `frame_family = NULL`, all 18 new sentences verbatim, an unrecognised zone dropping the column, `Very low` ignoring family and zone, the single-adverb audit, the `[pmatools; no Box 1 counterpart]` tag audit, and the **standing guard that no cell anywhere in `PLAIN_LANGUAGE_FRAMES` contains "MID"** |
| test-indirectness_dominance.R | scalar `indirectness` override vs the subdomain worst-case rollup |
| test-control_risk.R | `baseline_risk` resolution, the complete-case `event.c` / `n.c` filter, `metaprop` fallback |
| test-version-stamp.R | `.pmatools_version()` under `source()` (vendored) as well as installed |

**Added in v0.5.1:**

| File | Coverage |
|---|---|
| test-domain-facts.R | §4.15 / §5.6: the keys and `numeric` values each domain records on every branch; `domain_facts()` argument validation; `NULL` for a valid domain that records nothing; the footnote markers the three renderers derive from the facts |
| test-not_reported.R | §4.14: the `pmatools_not_reported` constructor and its input validation; `add_not_reported()` ordering (`after` as name / integer / `NULL`) and the duplicate-name abort; both table layouts, `grade_report()` and the set bundle; the `sof_table()` / `evidence_profile()` / single-object-`export_bundle()` refusals; the once-per-table footnote; rated-subset computation of headers and domain footnotes |
| test-public-helpers.R | §4.16 and §4.7c: `combine_arms()` binary sum and continuous pooling, per-study column carry-over, unchanged-when-unique; `rob_strata()` alias table, quiet-`unknown` inputs, warn-not-abort on unrecognised labels, the `arg` prefix; `format_effect()` exponentiation rule, model fallback, `"NR"`, prediction line |
| test-export_bundle.R (extended) | `style` / `follow_up` / `unit` / `sof_notes` on both methods and their rendering into `analysis.R`; exact `[[` lookup of `grade_args` / `ma_args` and the formals check; the `threshold_baseline` slot; the `results.txt` analysis-set heading and the second rated-analysis block (§4.8.2) |
| test-domain_rob.R (extended) | the k-space / studlab-space alignment (§5.1): refit and `rob_overrides` when {meta} drops a study; unresolvable alignment keeps the skip-with-a-warning behaviour |
| test-sof_bmj.R (extended) | arm-level columns for continuous outcomes: the IV-weighted control mean, the SMD × pooled-SD rescale, the two derivation footnotes, and binary tables left unchanged; §4.6: an overridden domain's footnote leads with the reviewer's rationale, a domain with no facts gets one at all, an automatic rating's footnote is unchanged, and `.parse_override_note()` reads the head rather than inferring from `auto` |
| test-pubias_trimfill.R | §5.5a: the orientation of the comparison (original vs adjusted, and the mirror case under each `small_values`), the shared threshold and its strict `>`, magnitude-only comparison without `small_values`, unassessable inputs reported as such rather than as "no concern", the printed sentence, and a source guard that `assess_pubias()` does not read any of it |
| test-pubias_status.R | §5.5b: Egger's three bands and both boundaries; every ⚪ path on the funnel and the trim-and-fill dots, including rare-event data checked ahead of the k gate; the absolute-risk scale for a binary outcome and the untouched internal scale for a continuous one; the shared `PMA_ROB_INFLATION_THRESHOLD` bracketed on both sides; and the structural guard that no rating path in the package calls a dot function |
| test-pubias_missing.R | §5.5b / `shiny/SPEC.md` §3.4.8a: each of the six ordered outcomes, with step 3 (precision alone) shown firing where step 6 alone would have said 🟢; the direction gate firing and not firing; the union rule when one row is unconstrained; the `Not measured` cap as a ceiling and never a floor; the `c_med / sqrt(n)` imputation and its blank-`n` fallback; and every ⚪ path |

---

## 7. Edge cases

| Case | Expected behavior |
|---|---|
| `ingest_data` with empty data.frame | abort with "no rows" |
| `ingest_data` long with one studlab appearing 3 times | abort with "studlab X has 3 rows; expected 2" |
| `run_ma` with k = 1 | return meta object; `hakn`/`prediction` set FALSE; warn "single study; CI may be unreliable" |
| `run_ma` with k = 2 | hakn FALSE, prediction FALSE; otherwise normal |
| `plot_funnel` with k < 10 | render plot; annotate "Egger's test not run (k < 10)" |
| `grade_meta` with `threshold = -3` (negative) | abort with "threshold must be positive (it is treated as a half-width around null)" |
| `grade_meta` with `threshold` AND `ois_p0/p1` both supplied | use `ois_p0/p1`; note "Threshold provided but explicit ois_p0/p1 takes precedence" in domain notes |
| `sof_table(convert_smd_to_or = TRUE, baseline_risk = NULL)` | abort with informative message |
| `grade_table()` row asking for the responder presentation that cannot support it (non-SMD/MD `sm`, `baseline_risk` outside (0, 1), no pooled estimate) | the row keeps its unconverted presentation; the reason is a numbered per-row footnote; the table still renders (§4.9) |
| `grade_table()` where every row asked for the conversion and none could take it | no Chinn footnote at all — it would describe a conversion no cell went through |
| `sof_table(convert_smd_to_or = TRUE, keep_effect_scale = TRUE)` on an SMD whose control arms carry no usable SD | arm cells and Difference cell both fall back to the responder-only presentation; a footnote names the reason; no error and no empty cell (§4.6) |
| `grade_table()` holding a `keep_effect_scale` row and an unconverted row | both render in the shared columns; neither row's cells change from what a table of that row alone would print (§4.9) |
| `export_bundle` to non-writable directory | abort with file-system error |
| `export_bundle` with `include = c("data")` only | ZIP contains only `data_long.csv`; no analysis.R |
| `export_bundle(ma = m, grade = g, ...)` (legacy named call) | works; deprecation warning once per session (§4.8.1a) |
| `export_bundle` with a `grade_args` entry whose `origin` is not one of the four accepted values | abort naming the bad origin (§4.8.1) |
| `export_bundle` on a `pmatools_set` with zero outcomes | abort "the pmatools_set holds no outcomes" |
| `grade_meta` with `threshold_type = "mid"` and no `threshold` | abort (class `"pmatools_threshold_gate"`), quoting the `suggest_threshold()` value |
| `grade_meta` with no `small_values`, or a value other than `"desirable"` / `"undesirable"` | abort (class `"pmatools_direction_gate"`), naming both accepted values and why no default is offered (§4.5.1a) |
| `grade_meta` with a scalar domain override and no matching `*_rationale` | abort |
| `rob_overrides` key matching no `studlab` | abort (never silently ignored) |
| `run_ma` on data with more than one `outcome` value | abort; use `run_ma_multi()` |
| One outcome of a `run_ma_multi()` / `grade_meta_multi()` batch fails | recorded as `NULL` with a warning; the batch continues — except a threshold-gate or direction-gate abort, which is re-raised |
| Non-ASCII outcome name in the multi-outcome bundle | directory falls back to `outcome_NN` |

---

## 8. Performance & resource

> **[v0.2 targets — not re-verified.]** The numbers below were written as v0.2 design targets and have **not** been measured again since. Treat them as intent, not as measured behaviour; in particular the multi-outcome bundle (§4.8.3) writes one plot set per outcome, so its wall time scales with the number of outcomes and was never covered by the single-outcome ZIP target. Re-measure before quoting any of these figures.

- `metaprop` baseline-risk pooling can be slow for large k. **Correction:** the implementation falls back to the simple pooled proportion (with a warning) when `meta::metaprop()` **errors**; there is no time limit. Earlier revisions of this section claimed a 10-second timeout — no such timeout exists in `.compute_control_risk()`.
- ZIP creation should complete in < 5 seconds for k ≤ 100. *(v0.2 target, unverified; single-outcome layout only.)*
- `plot_forest()` should render in < 2 seconds for k ≤ 50. *(v0.2 target, unverified.)*
- Memory: assume the `meta` object fits in memory; no streaming required.

---

## 9. Documentation deliverables

| File | Audience | Content |
|---|---|---|
| `README.md` (updated) | First-time users | install_github, quick start (CLI + Shiny URL), how-to sections and an index of every exported function |
| `sample.R` | R users | End-to-end CLI workflow on bundled `cbti_depression.csv`, run as part of the release gate (§10). **This is what shipped instead of `vignettes/pmatools_cli.Rmd`, which does not exist.** |
| `PLAN.md` (updated) | Maintainer | Implementation status per release + roadmap **only**. It deliberately holds no API signatures and no domain logic — those live here, and duplicating them is what made PLAN.md drift. |
| `NEWS.md` | Users upgrading | Authoritative per-release change list, including breaking changes |
| `SPEC.md` (this file) | Maintainer + AI implementers | Authoritative spec |
| roxygen man pages | Function-level reference | `?grade_meta`, `?sof_table`, etc., kept in sync with SPEC |

---

## 10. Backward compatibility checklist

> **[v0.2 — superseded]** The checklist below was the v0.2 release gate and is kept for history. v0.4.0 and v0.5.0 deliberately broke items 2–5 of it (mandatory rationales, the SoF header rename, the Core GRADE 2 entry gate, the RoB and Imprecision flowcharts). `NEWS.md` is the authoritative change list. The v0.5.0 gate is instead:
>
> - [ ] `Rscript -e 'devtools::test()'` — all tests pass
> - [ ] `Rscript -e 'devtools::load_all("."); source("sample.R")'` — the worked example runs end to end
> - [ ] `Rscript -e 'devtools::check(args = c("--no-manual"))'` — 0 ERROR, 0 WARNING
> - [ ] `export_bundle(ma = m, grade = g, ...)` still works for the out-of-repo Shiny caller (§4.8.1a)

- [ ] All v0.1.0 example code in `sample.R` continues to run unchanged with v0.2.0 installed
- [ ] All existing `tests/testthat/test-grade_meta.R` cases pass without modification (or with clearly-documented adjustments for the two intentional behavior changes below)
- [ ] `grade_meta(..., rob = "some")` returns identical output in v0.1.0 and v0.2.0
- [ ] `sof_table(g)` (default args) returns identical flextable in v0.1.0 and v0.2.0
- [ ] `grade_report(...)` produces identical docx structure (allowing minor stylistic differences from flextable updates) in v0.1.0 and v0.2.0

**Intentional behavior changes (documented in CHANGELOG):**

1. **RoB `small_values = NULL` path (§5.1):** v0.1.0 always rated down conservatively when dominated; v0.2.0 only rates down when relative inflation exceeds `rob_inflation_threshold`. Set `rob_inflation_threshold = 0` to restore v0.1.0 behavior.
2. **Inconsistency auto Step 1 (§5.2 Path C):** v0.1.0 used `I² > 25% OR Q p < 0.10`; v0.2.0 dropped the Q-test; **v0.5.0 raised the cut-off to `I² > 30%`**, the only figure Core GRADE 3 puts on paper ("one will seldom see serious inconsistency with I2 values <30%"). Q-test is supplementary in notes only. Analyses with 25% < I² ≤ 30% that previously reached Step 2 now stop at Step 1 and are not rated down.

---

## 11. Out of scope (v0.6+)

- GRADE upgrade domains (large effect, dose-response, plausible confounding)
- GRADEpro JSON export/import
- shinyapps.io deployment automation in the package (it lives with the app, in `shiny/deploy.R`)
- Internationalization
- CRAN submission

**Delivered since this list was written:** the multi-outcome session (§4.10–§4.11) shipped in v0.5.0. The pmatools side — `run_ma_multi()`, `grade_meta_multi()`, `pmatools_set`, `reorder_outcomes()`, `set_primary()` and the hierarchical export layout — is complete; wiring it into the Shiny wizard is UI work tracked in the app's own SPEC.

---

## 12. References

- Guyatt G, et al. *Core GRADE 1: Overview*. BMJ 2025. PMID: 40262844.
- Guyatt G, et al. *Core GRADE 2: Choosing the target of certainty rating and assessing imprecision*. BMJ 2025;389:e081904. doi:10.1136/bmj-2024-081904.
- Guyatt G, et al. *Core GRADE 3: Inconsistency*. BMJ 2025. PMID: 40328467.
- Guyatt G, et al. *Core GRADE 4: Risk of bias, publication bias*. BMJ 2025. PMID: 40360206.
- Guyatt G, et al. *Core GRADE 5: Indirectness*. BMJ 2025. PMID: 40393729.
- Chinn S. *A simple method for converting an odds ratio to effect size for use in meta-analysis.* Stat Med. 2000;19(22):3127-3131.
- Nikolakopoulou A, et al. *CINeMA: An approach for assessing confidence in the results of a network meta-analysis.* PLoS Med. 2020;17(4):e1003082.
- Hasselblad V, Hedges LV. *Meta-analysis of screening and diagnostic tests.* Psychol Bull. 1995;117(1):167-178.
