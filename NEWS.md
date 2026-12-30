# pmatools 0.14.0

## Breaking: imprecision follows Core GRADE 2 Fig 4 as drawn

For a binary outcome with a large effect whose confidence interval does not
cross the threshold, Fig 4 reads the CI ratio (upper limit divided by lower
limit) before the optimal information size (OIS). pmatools 0.11.0 to 0.13.1
read it only when the OIS could not be calculated. It is now read first by
default.

* `ci_ratio_shortcut` defaults to `"always"` (was `"when_ois_unavailable"`): a
  ratio at or past the cut-off is proposed as two levels down whatever the OIS.
* `ci_ratio_scale` defaults to `"fitted"` (was `"rr"`): an odds ratio is
  compared with 2.5 and a risk ratio with 3, the two cut-offs in the figure.
* When the ratio stays below the cut-off, the imprecision note now quotes it
  beside the OIS verdict.

**Who is affected:** binary outcomes with a large effect, a confidence interval
clear of the threshold, and a CI ratio of 2.5 or more (OR) or 3 or more (RR).
These were rated down one level, or not at all, and are now rated down two.
Everything else, continuous outcomes included, is unchanged. To keep the earlier
rating, pass `ci_ratio_shortcut = "when_ois_unavailable"` and
`ci_ratio_scale = "rr"`; the app has both under "CI-ratio rule (advanced)".
An `analysis.R` exported earlier records its own settings and is unaffected.

Whether an effect is implausibly large, and so whether this path applies at all,
stays the reviewer's judgment about the field. `large_effect = "plausible"` with
a reason leaves both the CI ratio and the OIS out. The app now asks the question
in those words. The automatic answer (a relative risk reduction above 30%) is
unchanged.

# pmatools 0.13.1

* The multi-outcome bundle contains `analysis.R` again. When
  `indirectness_subdomains` arrived as an argument spec wrapping a data frame,
  which is how the app sends it, the script could not be rendered and the ZIP
  was written without it, while `README.txt` still listed it. Ratings, tables
  and plots were not affected.
* The 80% majority share used by the inconsistency rule was attributed to
  CINeMA. The CINeMA article (Nikolakopoulou 2020) states no such cut-off. It
  is pmatools' operationalization of Core GRADE 3's "majority", and is now
  described that way. The number and every rating are unchanged.

# pmatools 0.13.0

## Breaking: ratings and tables that were wrong

An independent recomputation of the package's numbers found the errors below.
Most of them gave a wrong result with no warning. Re-run any analysis that
matches a "who is affected" line. Fits with an odds ratio, a risk ratio or an
SMD from complete two-arm trials, rated against a ratio or SMD threshold, are
unchanged; the depression-response example keeps every number.

**Who is affected, and what changes:**

1. **Non-randomised evidence in the evidence profile.** The profile started
   every body of evidence at High, so a rating of Low was printed as High. It
   now starts at the design the rating used.
2. **Risk of bias dominance for a common-effect fit.** The weight share of high
   risk of bias studies was read from the random-effects weights even when the
   rated model was common-effect (78% where the rated model gave 6%).
3. **Hartung-Knapp with double-zero trials.** `run_ma()` counted rows, not
   pooled studies, and switched the Hartung-Knapp interval on for a two-study
   pool. It now counts the studies {meta} can pool and warns
   (`pmatools_studies_not_pooled`) when some cannot be.
4. **Absolute-risk thresholds (`threshold_scale = "ard"`).** The decrease side
   was the reciprocal of the increase side. At a baseline risk of 6% and a
   threshold of 5 percentage points the lower threshold was RR 0.55 (a
   difference of 2.7 points) instead of 0.17. Both sides are converted
   separately and returned as `threshold_bounds`. **This can change ratings.**
   The application now passes the absolute number straight through.
5. **Optimal information size for ratios of means.** It combined a log-scale
   threshold with the raw pooled SD, so the target depended on the unit of
   measurement (3.1 million participants where 311 were needed). It uses the
   coefficient of variation. When arm-level SDs are missing,
   `compute_pooled_sd()` returned about twice the SD; that fallback is fixed
   too.
6. **Responder conversion of a mean difference.** Chinn's formula was applied
   to the raw difference (odds ratio 1,415 instead of 2.48). The difference is
   divided by the pooled SD first, and the footnote states that SD.
7. **`MH_no_cc` on the risk-ratio scale** was fitted with a correction. The
   exact Mantel-Haenszel fit without one is used.
8. **`outcome_type`** defaulted to `"relative"`, so an SMD or a mean difference rated
   without it was given the binary information-size rules. The default is now
   `NULL` and follows the effect measure; a value that contradicts the measure
   is replaced, with a warning (`pmatools_outcome_type_mismatch`).
9. **Egger's test** was not run for Mantel-Haenszel, Peto or common-effect fits
   or when one study was not estimable, and publication bias was rated without
   it. It runs on the pooled studies in every case.
10. **`combine_arms()`** kept the participants of a row without a mean or SD in
    the combined `n`.
11. **A control group entered twice** is still combined, but now warned about
    (`pmatools_identical_arm_rows`).
12. **Wide data with a column named `n`** (or `event`, `mean`, `sd`, `treat`)
    overwrote both arms' values. The column is ignored with a warning.
13. **Text files with an apostrophe in a study name** (O'Brien) failed to read
    or lost rows.
14. **Only one of `experimental_label` / `control_label` supplied.** It was
    ignored, and the arms could be swapped. The other one is inferred, or the
    call aborts.
15. **`analysis.R` without `grade_args`** wrote the string `"NULL"` for unset
    arguments. The arguments of the original call are recorded and replayed.
16. **Studies set aside with {meta}'s `exclude =`** were counted in the
    participants.
17. **No events in the control arms.** Absolute effects were printed as "0 per
    1,000 (0; 0)". The cells are empty and a footnote asks for
    `baseline_risk`.
18. **The continuity-correction sentence** said that no correction was applied
    even when the primary method applies one.
19. **Trim-and-fill across the null** was described as "-67% larger".
20. **Missing-results status.** Only the nearer of the two tipping points was
    judged, so a table that should be amber could be green.
21. **The trim-and-fill forest plot** quoted the random-effects estimate for a
    common-effect fit.
22. **`run_rare_ma(primary_method = )`** silently used another method when the
    chosen one gave no estimate. It warns, and an unknown id aborts.
23. **The low risk of bias restriction that could not be carried out** was
    footnoted as "rob_refit = FALSE". The footnote gives the real reason.
24. **Per-study indirectness with a low risk of bias refit** stopped with an
    error. The ratings follow the studies that were kept.

New regression tests: `tests/testthat/test-statistics_audit.R`, numbered as
above.

## Shiny app (3.15.0)

* Follows items 4, 5 and 6: the absolute threshold is judged exactly on both
  sides, so the note about the approximate side is gone; the standard deviation
  offered for a ratio of means is its coefficient of variation. Rate
  outcomes saved before this version again if they used an absolute threshold.

## Documentation

* `n_remission` and `severity_endpoint_*` in the sample data are **insomnia**
  outcomes. The README called the first "Depression remission", and the
  manuscript in `paper/medrxiv/` reported both as depression outcomes. The
  manuscript now reports depression response, depression severity, insomnia
  remission and insomnia severity.

## Shared design system

* The Shiny app now uses navy actions, Noto Sans, tabular figures and
  6px corners. Standard buttons and single-line controls are 36px tall.
  Disabled primary actions show a muted label on a solid background.
* Pastel certainty and indirectness tables now use the same judgement
  text colours on screen and in Word exports. Ratings are unchanged.

## Fix: Summary of Findings participant total

* **The "No. of participants" column no longer counts trials that did not
  report the outcome.** {meta} keeps such a trial in `n.e` / `n.c` (TE is
  `NA`, and it is left out of `k`), and the total summed every row. With the
  bundled CBT-I depression-response data the table printed 4,808 participants
  for 17 trials; the 17 pooled trials contain 4,762 (the 46 extra belong to
  Lopez2019, which reported no response data). `.total_n()`, `.total_n_strict()`
  and the optimal-information-size percentage now count only studies with an
  estimate. Data in which every trial reports the outcome are unaffected.

# pmatools 0.12.1

## Shiny app (3.14.0)

No rating changes; interface only. Every input id is unchanged, so saved
sessions load as before.

* **The flowchart is open, above your answers, and readable.** Section 3
  of every domain page is now *Your answers and the flowchart*. The chart
  comes first, full width, and is never drawn narrower than 880px, so its
  smallest text stays at 11px or more. On a narrower screen it scrolls
  sideways in its own box (the page does not), and *Open full size* shows
  it in a full-screen dialog (Esc closes it). The closed *Show how this was
  decided* disclosure is gone, and Decision now holds the facts table, the
  override and the confirmation.
* **The answers are on the chart.** Every decision node has a Q1, Q2…
  badge and a small chip with its answer and who gave it (*No · auto*,
  *Yes · you*, *Yes · data*, *No · from your PICO answers*), or *Your
  answer needed*, which pulses gently (still with reduced motion). Nodes
  the route skips are muted and carry no chip. The answers and who gave
  them are worked out on the server from the rating, so no node says just
  "reached", and a manual answer the rating set aside reads *auto (your
  answer needs a rationale)* rather than *you*. Risk of bias's
  "appreciable evidence" box is a statement, not a question: it shows the
  low risk of bias share instead of Yes or No.
* **Nothing is asked out of sight.** Inconsistency's subgroup question
  reads *Your answer needed* when the route reaches it unanswered. The
  Indirectness radios start on preset answers, so until you change them
  or confirm the domain their nodes read *· default* and a line above the
  chart asks you to check them.
* **Click a box to see its question.** Each node is a button (click,
  Enter or Space) that opens a detail panel: the question, its route
  state, your input or the computed answer and the numbers behind it
  ("If reached: Yes (k = 17 ≥ 10)" for a skipped one), help and the Core
  GRADE examples. On a wide screen it opens beside the node; on a narrow
  one, under the chart. One panel at a time; Esc, × or a click outside
  closes it. Answering updates the route and chips without closing the
  panel or moving the page. This replaces the 3.12.0 answer popover and
  the stacked question cards.
* **All questions as a list**, a closed list under the chart, gives every
  question's current answer and a button that opens its panel.
* **Settings and notes** under the chart holds what is not a node: Risk of
  bias's "some concerns" setting and per-study editor, the OIS settings,
  and the forest and funnel plots.
* **Publication bias**: the question waiting for you is highlighted on the
  chart, and a line above it says which box to click ("Click Q2 on the
  chart to answer it."). The breadcrumb is folded into the panels: an
  answered question shows your answer and its *Change* link.
* **Light only.** The Auto / Light / Dark toggle and the dark theme are
  removed; a stored theme choice is cleared on the next visit.
* **You can see when the app is working.** After 300ms of work a
  *Calculating…* pill appears (inside the blog embed, next to the control
  you used), a recalculating plot or table dims under a spinner, and *Run
  analysis* shows a spinner until the analysis is done. Screen readers hear
  "Calculating…" once per wait. With reduced motion the spinners are still.

## Shiny app (3.13.0)

No rating changes; interface only. Every input and output id is unchanged.

* **One page template on all five domain tabs.** Under the verdict card,
  Risk of bias, Inconsistency, Indirectness, Imprecision and Publication bias
  now read the same way: a contents line, then *1 The question*, *2 The
  evidence at a glance*, *3 Your answers* and *4 Decision*, with a closed
  *Technical notes* block last. The collapsed "Why?" block is gone; nothing
  it held was removed. The flowchart and the recorded facts are under "Show
  how this was decided"; provenance, file names, references and caveats are
  in Technical notes; Core GRADE examples sit behind one "Show Core GRADE
  examples" disclosure per question; forest and funnel plots are
  disclosures that remember being opened. Inconsistency's forest plot opens
  by default, since it is that domain's evidence. The confirm box is never
  inside a collapsed block.
* **The evidence at a glance.** Each domain shows a few stat tiles and one
  small picture: the high risk of bias weight share against the dominance
  cut-off; the study estimates by zone; the pooled interval on a number line
  against the threshold band, with both interval ends ticked on one scale;
  the four PICO answers; and, at 10 or more studies, a small funnel. A value
  that was not recorded shows a dash with the reason. p-values print to
  three decimals, and the trim-and-fill tile names both numbers ("pooled X
  -> adjusted Y") and says when a difference is only trim-and-fill's refit.
* **Inline definitions.** I², τ², OIS, threshold, zone, dominance,
  surrogate and prediction interval open a short definition on click or
  keyboard; Escape or moving focus away closes it. No hover tooltips.
* **Review fixes.** The threshold reads low to high ("0.71 and 1.40"). A
  closed "Adjust the OIS target" block says "changed from default" when a
  loaded session changed a setting inside it. Under the pmatools 0.5.x rule
  set, the Risk of bias and Publication bias charts keep their note that the
  chart did not decide the judgment directly beneath them. Below 10 studies
  the Publication bias tab no longer draws a funnel. The contents links move
  focus without adding browser history, the overall Indirectness rating has
  a screen-reader label, and the per-study Indirectness editor renders when
  its block is opened.

## Shiny app (3.12.0)

No rating changes; interface only.

* **Step 1 data input.** A drag-and-drop upload zone showing the accepted
  types, the size limit and the chosen file. A column-mapping table appears as
  soon as a table is read: headers the app does not recognise are guessed and
  can be corrected, so files with other column names load without editing.
  Pasted and uploaded tables are checked live before *Load data*, with each
  problem listed by spreadsheet cell (missing columns, non-numeric cells,
  events > n, negative values, wrong arm counts, duplicate arm rows).
* **Step 2 layout.** The Model configuration panel is a 320–340px column
  (it was squeezed to about 180px), collapses to an icon rail, and stacks
  above the results on narrow screens.
* **Loading and onboarding.** A loading screen shows while the analysis
  server starts, and a thin progress bar runs while it works. "Before you
  start" is now a dismissible banner instead of a blocking dialog, and a
  keyboard-operable 60-second tour walks from loading data to export.
* **Dark mode** with an Auto / Light / Dark switch in the header. Plots and
  the SoF / Evidence Profile tables keep a light background.
* **Accessibility.** Certainty and judgment chips meet WCAG AA contrast;
  visible focus rings, a skip link, 24px minimum targets and reduced motion
  are respected. On phones the Step 3 tab row scrolls and keeps the selected
  tab in view.
* **Flowcharts.** A decision node that a Step 3 question answers can be
  answered from the chart (click, or Enter/Space on a node marked with a
  pencil). The browser tooltip that covered the first node is gone.
* **Guided tour** never moves between steps, so it cannot undo Step 3
  confirmations; stops on other steps point at the stepper instead. If the
  server has not started after 45 seconds the loading screen offers a Reload
  button, and a dropped connection shows a notice offering to reload.
* **Step 1 paste.** Only double quotes quote cells and `#` no longer starts a
  comment, so labels like `O'Brien 2019` and `Trial #2` paste intact. A
  single-quoted cell containing a comma now gives a clear message instead of
  "duplicate 'row.names' are not allowed".
* **Save / Load session** (Step 4 and the header): the data, every Step 2 and
  Step 3 answer and the saved outcomes as a versioned JSON file. Nothing is
  kept on the server; saved outcomes are re-rated on load, and domain
  confirmations must be ticked again.
  Load session refuses or skips invalid content in an uploaded file (saved
  judgments, state fields, more than 50 outcomes or too many rows) and never
  clears the assessment partway through a restore.

## Bug fixes

* **Forest plots no longer print text on top of the x-axis.** Two causes, both
  fixed at the root in the new `R/forest_layout.R`, which every forest now
  shares (`plot_forest()` and its delegates, `plot_forest_pubias_subgroup()`,
  `plot_trimfill_forest()`, `plot_rare_sensitivity_forest()`):
  * `{meta}` sizes forest rows in `spacing` device lines but places the
    "Favors ..." labels 2.5 lines *of fs.lr* below the lowest row. With
    `spacing = 0.9` on a 12 pt device and the 12 pt default fs.lr the two
    disagreed, and the Favors row climbed onto the tick labels by the gap
    times the number of rows under the forest. `spacing` is now derived so
    that one row is exactly one label line, which removes the drift.
  * `addrow_below` was honoured literally, so the Shiny panel's default of `0`
    drew the heterogeneity and subgroup-test lines straight under the axis,
    on the tick labels. It is now floor-clamped at `.auto_addrow_below()`,
    computed from the band's geometry (2 rows, 3 with Favors labels, 4 with an
    xlab as well); a larger value still adds space.
* **One font size across a forest.** Study, heading and pooled rows, the axis
  and the Favors labels are all 10 pt (pooled rows stay bold); the statistics
  lines are 9 pt. Pooled rows used to be set at {meta}'s 12 pt default beside
  9 pt study rows, and their CI text collided with the diamond.
* **Pooled diamonds are kept on the axis, within reason.** `{meta}` draws an
  arrow for a study CI that leaves the axis but clips a diamond flat with no
  mark. The x-range, automatic or typed, is now always widened to contain the
  overall pooled CI, and each subgroup's pooled CI too when that keeps the
  axis within 3x its width (log width for a ratio measure); a wider subgroup
  CI -- a two-study stratum under Hartung-Knapp can run from 1e-8 to 2e8 -- is
  left clipped as {meta} draws it rather than collapsing every study to a dot.
  `.snap_log_xlim()` clamps limits into its 0.001-1000 ladder before snapping
  and no longer warns. On a log axis the tick ladder is thinned past six ticks
  so labels such as `0.2 0.5 1 2 5 10 20 50` no longer run together.

## New internals

* `.forest_alt_text()`, `.forest_study_table()` and
  `.rare_sensitivity_alt_text()` (`R/forest_accessibility.R`) render a forest
  as text, for alt text and a study-level table; `.rob_subgroup_meta()` returns
  the object `plot_forest_rob()` draws; `.forest_xlim_note()` says when a
  typed x-range was widened. The Shiny app (3.10.1) uses them, and renders
  its plots at 2x pixel density (1x for very tall canvases or k > 80).

## Shiny app (3.11.0)

No rating changes; display only (`shiny/SPEC.md` §3.4.13a).

* **Verdict first on every domain tab.** Each of the five tabs opens on a
  card with the judgment chip, one plain-language reason sentence (a fixed
  sentence for the branch the flowchart took, with its numbers, e.g. "High
  risk of bias studies carry 16% of the weight and agree with the rest: not
  rated down."; or the reviewer's own rationale when an override is in
  force), an **Auto / Manual** badge naming the reviewer inputs in force on
  the route actually taken, and the reviewed state. Publication bias reads
  "Not answered yet" with a grey chip until its questions are worked
  through, rather than showing the level the package assumes; any domain
  without a rating shows the same grey chip. The reference line, threshold
  block, facts list and flowchart moved, unchanged, into a collapsed "Why?
  Show the reasoning" panel whose open state survives re-ratings and step
  changes; the evaluation's own verdict line, which repeated the card, is
  gone. Inputs the reviewer acts on stay visible.
* **Live certainty summary panel.** A sticky panel on every Step 3 tab shows
  the running certainty (circles and level), the starting level, the analysis
  set, `n/6 reviewed` with a provisional flag, and one clickable row per
  domain (chip, Auto / Manual, reviewed tick) that opens that tab. A
  right-hand column from 1200px wide, a compact bar above the card below
  that, and below 768px a single line (certainty and reviewed count) with a
  Details toggle.

# pmatools 0.12.0

## Breaking changes / Behaviour changes

* **Core GRADE Guide Fig 7-2's "substantial differences" node now also
  requires the test for subgroup differences** (feat!). On the non-dominated
  branch the node answers Yes only when the estimates shift (a zone change, or
  a relative change past `rob_inflation_threshold`) **and** the test for
  subgroup differences between high and low risk of bias studies has
  `p < rob_subgroup_alpha` (new argument, default `PMA_ROB_SUBGROUP_ALPHA =
  0.05`). The test is the one the forest prints, computed with {meta}'s
  `update(subgroup = )` on the analysis' own model, with an inverse-variance
  fallback; a test that cannot be computed answers No. Its Q, df and p are in
  the notes, in `diff_note` and in the new `subgroup_test` fact. **Ratings
  change**: an analysis that 0.11.x restricted to low risk of bias studies on a
  shift alone now keeps all studies when the test is not significant. The
  dominated branch, `rob_direction_check = TRUE` and
  `rule_set = "core_grade_bmj_2025"` are unchanged. When the subgroup refit
  fails, a common-effect analysis falls back to an inverse-variance Q; a
  random-effects analysis does not (the common-effect Q would be
  anticonservative), and the test counts as not computable.
* **`export_bundle()` presents the refit after a low-RoB refit.**
  `forest_plot.pdf`, the funnel plots and the missing-results forest draw
  `grade$meta` whatever `x` was passed; the all-studies analysis appears as
  the new `forest_plot_full.pdf` (`"forest_full"`, now in the default
  `include`), titled "Sensitivity analysis including high risk of bias
  studies". In `results.txt`, when `x` is the all-studies analysis (as the
  Shiny app passes it), the first block is that analysis and its heading
  gains the same label; the rated analysis follows as the second block, as
  before. When `x` is the refit, `results.txt` has no all-studies block. The
  bundled `analysis.R` plots the same way.

## New features

* `grade_meta()` / `assess_rob()` take the reviewer's own answers to both
  nodes: `rob_dominated` and `rob_substantial_difference` (`TRUE` / `FALSE`),
  with a required `rob_flowchart_rationale`. The computed answer is still
  recorded beside the manual one, in the notes and in `$rob_flowchart`.
  A manual "not dominated" is set aside when every study is at high risk of
  bias (there is no low risk of bias evidence to use), and a
  substantial-differences answer on a route that never reaches that node is
  not applied; both say so in the notes. `$rob_flowchart` and
  `export_bundle()`'s `analysis.R` carry only the answers actually
  applied.
* `$rob_sensitivity`: after a refit, the all-studies result (estimate, CI, k,
  model and a footnote line). `sof_table()`, `sof_bmj()`, `grade_table()`,
  `grade_report()` and the multi-outcome tables footnote it as "Sensitivity
  analysis including high risk of bias studies".
* `$rob_flowchart` records both nodes' computed and applied answers, the
  subgroup test and its significance level.

# pmatools 0.11.1

## Minor improvements

* The abort `ois_rrr = "threshold"` raises when the derived OIS alternative
  rate leaves (0, 1) now has the condition class
  `"pma_ois_threshold_out_of_range"` (`PMA_OIS_THRESHOLD_OUT_OF_RANGE_CLASS`)
  and carries `p0`, `p1` and `how` (the control-group risk, the derived rate
  and how it was derived). The message and the decision to abort rather than
  clamp are unchanged; a caller can now recognise this one abort without
  parsing its message. The Shiny app uses it to fall back to the 20 percent
  modest RRR and say so on the Imprecision tab.

# pmatools 0.11.0

## Breaking changes / Behaviour changes

Both are on Core GRADE 2 Fig 4's large-effect path for **binary** outcomes
(the CI does not cross the threshold and the effect is implausibly large), and
both **change ratings** made with the defaults. `ci_ratio_shortcut = "always",
ci_ratio_scale = "fitted"` restores the 0.10.0 ratings exactly, and
`grade_meta(rule_set = "core_grade_bmj_2025")` now defaults to that pair.

* **New `ci_ratio_shortcut`, default `"when_ois_unavailable"`.** The CI-ratio
  two-level rule ("relative risk CI ratio >= 3 or odds ratio CI ratio
  >= 2.5") is consulted only when the OIS could not be calculated. GRADE
  guidance 34 (Zeng 2022, section 4.2) derives it as a way of not having to
  calculate the OIS; when pmatools could calculate it, the OIS now decides
  (met: not rated down; not met: rated down one level) and the CI ratio is
  reported for information. **A large binary effect whose CI ratio passes the
  cut-off and whose OIS is not met now rates `serious` (-1) instead of
  `very_serious` (-2)**, and `not_serious` when the OIS is met.
* **New `ci_ratio_scale`, default `"rr"`.** When the fit is an odds ratio and
  arm-level event counts exist, the CI ratio is read from an RR refit of the
  same analysis (`update()` with `sm = "RR"`) and compared with 3, instead of
  the OR ratio against 2.5. When no refit is possible the fitted OR ratio is
  used and the notes say so. This matters only where the CI-ratio rule is
  consulted (by default, when the OIS cannot be calculated).

## New features

* **`large_effect` and `large_effect_rationale`** on `grade_meta()` and
  `assess_imprecision()`. `"auto"` (default) keeps the magnitude rule.
  `"plausible"` records the reviewer's judgment that a large effect is
  credible or the sample not limited, so Fig 4 takes the moderate-effect edge;
  `"implausible"` enters the OIS approach whatever the magnitude. Either
  requires a rationale, which the notes and a new `large_effect` fact quote
  beside what the magnitude rule would have said.
* **`ois_rrr = "threshold"`** powers the binary OIS against the imprecision
  threshold (`p0 +/- ARD`, or the ratio threshold applied to the risk, or to
  the odds for an OR fit) instead of a fixed modest RRR. Numeric `ois_rrr` is
  unchanged and `0.20` stays the default; an explicit `ois_p1` still wins.
* The resolved settings are recorded as `$imprecision_settings` and written
  into the `export_bundle()` `analysis.R`.

# pmatools 0.10.0

## Behaviour changes

All of these are in `plot_forest_pubias_subgroup()`, a reference-only drawing:
nothing it computes reaches `assess_pubias()` or `grade_meta()`, and no GRADE
rating changes.

* **The Available results pool is now the analysis' own.** The two-subgroup
  refit used to run `meta::metagen()` on its defaults (DerSimonian-Laird,
  classic CI), so a Hartung-Knapp or REML analysis was redrawn with a different
  pooled CI from the one rated beside it. It now copies `meta_obj`'s model
  settings (`method.tau`, `method.random.ci`, `adhoc.hakn.ci`,
  `method.predict`, `adhoc.hakn.pi`, the confidence levels, `method.I2`,
  `backtransf`, `null.effect`, ...), the study CIs and `exclude`, and checks
  the drawn pool, CI and prediction interval against `meta_obj`. If they
  differ it retries with `tau.preset = meta_obj$tau`, and if they still differ
  (GLMM, three-level) it warns and draws the refit. **The pooled CI drawn for an
  HK or REML analysis changes from 0.9.2.** The pooled row is labelled from
  the method, e.g. "Random effects model (HK)".
* **The right column prints effect [95% CI] numbers**, {meta}'s `effect.ci`,
  on every available study, the pooled row and the prediction-interval row
  (back-transformed for ratio measures), headed like `plot_forest()`
  ("MD (95% CI)", "RoM (95% CI)"). Missing rows leave it blank. Their status
  string moves to its own "Results known" column; `show_results_known = FALSE`
  now omits that column instead of blanking the cell.
* **The return value is the drawn two-subgroup meta object**, invisibly,
  instead of `NULL`, so a caller can read the plotted pool
  (`TE.random.w["Available results"]` etc.). With nothing missing the function
  still draws `plot_forest()` and now returns `meta_obj` invisibly.

## New features

* `plot_forest_pubias_subgroup(prediction = TRUE)`. Draws and prints the
  Available subgroup's 95% prediction interval when at least three studies
  are pooled. No overall prediction interval is drawn either way. In the
  no-missing fallback it is passed to `plot_forest()`.

# pmatools 0.9.2

## Behaviour changes

None of these reach `assess_pubias()` or `grade_meta()`, and no GRADE rating
changes: the RoB-ME dot and the trim-and-fill dot and line are reference-only
displays (`test-pubias_status.R` and `test-pubias_trimfill.R` hold that line),
the subgroup forest is a drawing, and every call site whose rating depends on
`sm` already passed a canonical name in 0.9.1.

* **The Missing results (RoB-ME) dot can turn green where it was red or
  amber.** `Not measured` rows no longer take part in the direction gate,
  because under RoB-ME (Page et al., BMJ 2023) a result that was never
  measured cannot have been selectively unreported. They still count in the
  tipping-point computation - in `m` and in the imputed weights. Before, one
  such row was unconstrained and held the gate shut for every other row: an
  outcome with one `Not measured` trial and four "Measured, result not
  available (assumed P > 0.05)" trials, whose tipping value lay further from
  the null than the observed effect, came out red. It is now green at step 5.
  The all-`Not measured` amber cap is unchanged. The return list of
  `.pubias_missing_tipping()` gains `n_not_measured` and `n_undirected`.
* **New sentences in the RoB-ME tooltip.** When the gate fires with
  `Not measured` rows present, the reason says how many were counted but left
  out of the direction check. When undirected rows ("Reported but data not
  extractable", free text) are all that keeps the gate from firing, the reason
  says so and suggests recording why each result is missing. Undirected rows
  stay unconstrained.
* **The trim-and-fill dot's tooltip and the trim-and-fill line gain a caution
  note** when I² >= 50% or k < 10, stating the actual k and I². The dot's
  colour and the line's verdict are unchanged.
* **`plot_forest_pubias_subgroup()` draws one pooled diamond and one
  heterogeneity line**, for the available studies. The second "Random effects
  model" diamond under Missing results and its duplicated heterogeneity line
  are gone (missing rows carry no estimate, so it repeated the available
  pool), and with them the overlap between the "Favours" labels and the x-axis
  tick labels. The sample-size column is labelled "N" instead of "No".

## New features

* `plot_forest_pubias_subgroup(show_results_known = )`. `TRUE` (default) keeps
  the status string in the missing rows' effect cell; `FALSE` leaves it blank.
* `.pubias_trimfill_dot()` and `.pubias_trimfill_line()` take `k` and `i2`;
  the cut-offs are `PMA_PUBIAS_TRIMFILL_CAUTION_I2` (0.50) and
  `PMA_PUBIAS_TRIMFILL_CAUTION_K` (10). The app passes both.

## Bug fixes

* **Finishing 0.9.1's "ROM" fix: functions that take an `sm` argument now
  canonicalise it on entry**, not only reads of an object's `$sm`.
  `.effect_header()`, `.bmj_measure_name()`, `.p1()`, `.derive_rating_target()`
  and `.classify_imprecision()` read an explicit `"ROM"` as a ratio of means,
  and `run_ma()` accepts `sm = "ROM"` (any case) rather than rejecting {meta}'s
  own spelling. No caller inside the package passed a non-canonical name, so
  no output changes for existing analyses.

# pmatools 0.9.1

## Bug fixes

* **A ratio-of-means analysis is now treated as a ratio everywhere.**
  `run_ma(sm = "RoM")` returns a {meta} object whose `$sm` is `"ROM"` - {meta}
  normalises the name - while pmatools compared against `"RoM"`. A RoM outcome
  therefore fell through as a non-ratio measure: `grade_table()` and
  `grade_report()` printed the pooled estimate, CI and threshold on the log
  scale (eg, "RoM -0.49" instead of 0.61), `threshold_scale = "auto"` aborted,
  and `plot_forest()`'s automatic `xlim` went negative. Every read of `$sm` now
  goes through one case-insensitive helper (`R/sm_names.R`) that maps the name
  to pmatools' spelling without changing what {meta} stores, so {meta}'s own
  back-transformation and `forest()` are unaffected. The pooled RoM is also
  back-transformed in the effect column whatever `outcome_type` the table was
  built with, since a ratio of means has a continuous outcome.

# pmatools 0.9.0

## Breaking changes

* **An Indirectness Outcome answered `"surrogate_very_close"` now needs a
  written reason.** `indirectness_subdomains` gains an optional `rationale`
  column (also accepted in both list forms; blank or whitespace counts as
  missing). A row answered `"surrogate_very_close"` without one aborts, naming
  the row; answer `"surrogate_close"` (rate down once) instead, or add the
  reason. Core GRADE gives no worked example of a surrogate close enough not to
  rate down - Fig 8-2 offers only its footnote that some surrogates always
  represent a patient-important outcome - so pmatools asks for the reason
  rather than accepting the answer on its own. This is a pmatools convention,
  stricter than the figure. The Fig 8-2 code-to-level mapping is unchanged,
  and legacy-scale answers are unaffected. Scripts that pass
  `"surrogate_very_close"` without a `rationale` stop working.

## New features

* A given `rationale` is quoted in the Indirectness domain notes after its
  row's route ("... (do not rate down) - reason: ..."), shown under the
  answer in `indirectness_table()`, and carried into the `analysis.R` that
  `export_bundle()` writes. The normalised `$indirectness_subdomains` tibble
  has a `rationale` column between `judgment` and `grade_level`.

## Shiny app (3.8.0)

* **"Very close" surrogate takes a reason.** The Outcome option reads
  "... (reason required)". Choosing it opens a box asking why the surrogate is
  so close that it effectively is the patient-important outcome. Until a reason
  is written the app sends "close" (rate down once), says so under the box and
  shows a warning; the fold, the overall-rating gate, the subdomain table and
  the flowchart all use the answer actually sent. A remembered pre-Fig-8-2
  "probably yes" on Outcome is now restored as "not a surrogate; definition and
  time frames similar" instead of "very close", so it keeps its level without a
  reason.
* **Core GRADE examples, per answer.** Each of the four Indirectness questions
  has a collapsed "Core GRADE examples" block listing, for every answer, the
  worked examples Core GRADE 5 and the Core GRADE Guide chapter 8 give
  (paraphrased), and saying so where they give none.

# pmatools 0.8.0

## New features

* **`grade_meta(rule_set =)` re-runs a 0.5.x rating under the rules it was
  made with.** `"core_grade_guide"` (the default) follows the Core GRADE Guide
  figures and rates exactly as 0.7.x did. `"core_grade_bmj_2025"` applies the
  BMJ 2025 Core GRADE series rules of pmatools 0.5.x:
  * `rob_direction_check` defaults to `TRUE` and `rob_some_concerns` to
    `"high"` when not supplied; explicitly passed values still win.
  * Publication bias does not ask Q0 ("Did the studies show an important
    effect?"), which Core GRADE 4 Fig 5 does not have. Q1-Q4 run as in 0.5.x,
    the note says Q0 was not asked, the `important_effect` fact records
    "not asked", and the `flow_path` starts at Q1.
  * Passing `pubias_important_effect` with this rule set aborts: the answer
    would be ignored.

  Indirectness, Inconsistency and Imprecision rate identically under both. The
  flowcharts stay the Guide's figures. The result records `$rule_set`,
  `print()` names the legacy set, and `export_bundle()` writes
  `rule_set = "core_grade_bmj_2025"` into the bundled `analysis.R` (nothing
  for the default). Rules before 0.5 are not reproduced.
* `assess_pubias()` (internal) gains `pubias_ask_q0 = TRUE`; `FALSE` skips Q0.

## Shiny app (3.7.0)

* **Rule set** on the Configuration tab: *Core GRADE Guide (current)* (default)
  or *BMJ 2025 Core GRADE series (pmatools 0.5.x)*. Review-wide, like the
  "some concerns" setting. Choosing the legacy set moves the Risk of Bias
  "some concerns" radio to high (back to low when switching back; the
  reviewer can still change it). Under the legacy set the Risk of bias and
  Publication bias flowchart captions say which rules decided, and the
  publication-bias wizard says Q0 was not asked instead of "assumed yes".

# pmatools 0.7.3

## Bug fixes

* The Inconsistency zone-count fact (the Evidence Profile footnote "Study
  estimates relative to the chosen threshold") printed a ratio threshold as
  its log value ("threshold +/-0.339"); it now reads "threshold OR 1.4 (or
  0.712 on the other side)", like the domain notes since 0.7.2.

## Shiny app

* The Configuration tab no longer says the outcome direction "sets the bias
  direction Risk of Bias checks": since 0.6.0 Risk of bias checks no bias
  direction by default. It now says what the direction is used for.
* Answers now always sit below the flowchart on every domain tab. Risk of
  Bias's "some concerns" choice and Indirectness's four questions moved below
  their chart; Inconsistency's subgroup question is now directly under the
  verdict, above the forest plot.

# pmatools 0.7.2

## Bug fixes

* **Threshold notes now use the ratio the reviewer entered.** For OR, RR, HR
  and RoM the Risk of bias, Inconsistency and Publication bias (Q0) notes
  printed the threshold as its log value ("+/-0.223 on the analysis scale",
  or "+/-1.25 (log OR scale)", which mislabelled the ratio). They now read
  "OR 1.25 (or 0.8 on the other side)", beside an estimate already shown as an
  OR. Difference measures are unchanged ("+/-0.2 (SMD)"). Wording only: no
  judgment changes.

# pmatools 0.7.1

## Bug fixes

* **A ratio threshold below 1 is no longer ignored.** For OR, RR, HR and RoM
  the threshold is compared on the log scale, where 0.8 and 1.25 are the same
  distance from the null. Up to 0.7.0 a threshold below 1 became a negative
  log value, which every domain reads as "no threshold": `threshold = 0.8`
  silently rated as if no threshold had been given, changing the rating
  target, Imprecision and the publication-bias "important effect" node.
  `threshold_to_te_scale()` now takes the reciprocal (0.8 -> 1.25) and says so
  in `threshold_note`, which grade_meta() appends to the Risk of bias,
  Inconsistency and Imprecision notes. A non-positive ratio threshold is now an
  error.

# pmatools 0.7.0

## New features

* **Indirectness follows the Core GRADE Guide's Fig 8-2.** The living Core
  GRADE Guide (chapter 8, online 2025-2026) gives indirectness a decision
  algorithm, "Decision-algorithm for assessing indirectness in core GRADE",
  and `indirectness_subdomains$judgment` now takes its answers: one code per
  row encodes the whole route. Population, Intervention and Comparison (or
  Comparator) rows take `no_difference` and `similar` (do not rate down),
  `dissimilar` (rate down once) and `very_dissimilar` (rate down twice). The
  Outcome row takes `similar_definition` and `surrogate_very_close` (do not
  rate down), `different_definition` and `surrogate_close` (once), and
  `surrogate_far` (twice). An answer from the other branch aborts. The four
  branches are still combined worst-case, which is pmatools' choice: the
  figure draws them in parallel and does not say how they combine.

* **Not breaking: the old answers still work.** `yes`, `probably_yes`,
  `probably_no` and `no` (pmatools' own pre-Fig-8-2 scale for "Is the
  evidence sufficiently direct?") are still accepted on any row and rate
  exactly as before.

* **Indirectness has a flowchart.** `inst/figures/indirect.svg` draws Fig 8-2
  as pmatools implements it, and `?grade_flowcharts` shows it. An assessment
  from a subdomain table records the route every row took as a `flow_path`
  fact, so `domain_facts(g, "Indirectness")` is no longer always `NULL`. A
  scalar, per-study or column-name `indirectness` still records nothing.
  Legacy answers are drawn on the Population / Intervention / Comparison
  routes as no difference / similar / dissimilar / very dissimilar. On the
  Outcome row a legacy answer cannot say whether the outcome was a surrogate,
  so its route is left undetermined and the domain notes say so. The domain
  notes now name each row's route in plain words.

## Changes to exported tables

* **`indirectness_table()` shows the answer and the leaf it reached.** The
  four ticked answer columns (Yes / Probably yes / Probably no / No) are
  replaced by an "Answer" column carrying the Fig 8-2 answer in words (for
  example "Surrogate, far from patient-important outcome") and three ticked
  leaf columns: Do not rate down / Rate down once / Rate down twice. The
  table keeps its six columns and its closing "Judgment across subdomains"
  row. With every subdomain at "do not rate down", the closing row's
  description now says so. Before, it named no subdomain.

## Shiny app (3.6.0)

* The Indirectness tab asks the four questions in Fig 8-2's words and offers
  its answers (4 on Population, Intervention and Comparator; 5 on Outcome),
  and it draws the figure under the subdomain table with every route the
  answers took lit up. The input ids are unchanged. An answer remembered on
  the old scale is restored to the Fig 8-2 choice that rates the same.

# pmatools 0.6.0

Risk of bias and publication bias now follow the **Core GRADE Guide**
(Guyatt G, et al. MAGIC Evidence Ecosystem;
<https://core-grade.gitbook.io/org>, accessed 2026-11-02): Fig 7-2 and
Fig 9-1, which supersede Core GRADE 4 Fig 2 and Fig 5 (BMJ 2025) as pmatools'
sources for these two domains. Both changes alter certainty ratings on
unchanged input.

## Breaking changes

* **feat!: dominated evidence is always rated down one level for risk of
  bias.** Core GRADE Guide Fig 7-2 has no "check direction of bias" node: when
  the high risk of bias studies dominate the evidence (weight share at or above
  `rob_dominant_threshold`, still 0.55), it uses the results from all studies
  and rates down. `assess_rob()` now does exactly that — `"serious"` (−1),
  `analysis_set = "all"`, no estimate comparison, no refit, `small_values` not
  consulted — including when every study is at high risk of bias. Two kinds of
  rating move:
  - evidence the 0.5.x direction check left unrated (rules 1 and 2: both
    estimates trivial, or a small or non-bias-favouring shift) is now rated
    down one level;
  - evidence it rated down **two** levels (rule 5, a sign flip across the
    threshold) is now rated down one.

  The domain notes, the `fig2_branch` fact (`numeric` now `NA` on this route)
  and the lit flowchart (`node-dominance → edge-dominance-yes → leaf-ratedown`)
  say so; no `estimate_shift` fact is recorded.

* **feat!: the undominated "substantial differences" node is read
  symmetrically.** "Are there substantial differences in estimate of effect
  between high and low risk of bias studies?" is answered yes when the two
  estimates fall in different threshold zones, or in the same non-trivial zone
  with a relative change above `rob_inflation_threshold` (0.20) **in either
  direction**. Up to 0.5.x a deflation — the low risk of bias studies showing
  the larger effect — read as "similar"; it now restricts the analysis to the
  low risk of bias studies (and, with `rob_refit = TRUE`, refits on them). The
  branch still never rates down. The notes on both leaves say the numeric
  reading is pmatools' (the Guide words the question qualitatively).

* **feat!: publication bias opens with "Did the studies show an important
  effect?".** Core GRADE Guide Fig 9-1's new first node is computed: yes when
  the pooled estimate lies beyond the rating target's threshold on either side
  of the null; with a null threshold any non-null estimate is yes (the note
  says the node then effectively always answers yes); an unavailable estimate
  is assumed yes. **No stops the chart at "do not rate down"**, so an outcome
  whose estimate sits inside the threshold is no longer rated down for
  publication bias, whatever Egger's test or documented unpublished studies
  say. The new `pubias_important_effect = NULL | "yes" | "no"` of
  `grade_meta()` / `assess_pubias()` overrides it; `"no"` requires
  `pubias_rationale`. The notes prefix the node `Q0:` (`Q1:`–`Q4:` unchanged),
  an `important_effect` fact records the answer, and every publication-bias
  `flow_path` now starts at `pma-pubias-node-q0`. Q1–Q4 logic is unchanged; Q3
  is reworded to the Guide's "visual asymmetry and/or statistical
  significance".

* **feat!: both flowcharts are redrawn, and recorded `flow_path`s from 0.5.x no
  longer match.** `rob.svg` is Guide Fig 7-2 (eleven ids; the direction-node
  ids are removed and `pma-rob-edge-appreciable-yes` is renamed
  `pma-rob-edge-appreciable-magnitude`), carrying the Guide's two footnotes.
  `pubias.svg` gains the Q0 node, its "No" leaf and edges. Read routes through
  `domain_facts()`, not by matching ids.

* **feat!: `rob_some_concerns` defaults to `"low"` again.** By owner
  decision, studies rated `"some concerns"` now count on the **low** risk of
  bias side unless you pass `rob_some_concerns = "high"` (the default in 0.5.1
  and 0.5.2). This changes the high-RoB weight share and therefore the
  Fig 7-2 dominance gate — evidence that 0.5.x called dominated can now be
  undominated, and is then not rated down — and it changes which studies form
  the low risk of bias pool, so the "substantial differences" answer and the
  `low_only` analysis set (and its refit) can move too. Core GRADE gives no
  fold for "some concerns"; `"high"` remains for reviewers who read it as the
  stricter worked boundary ("at least one item" at high risk of bias). The
  rated object now records `$rob_some_concerns`, which `export_bundle()`
  writes into the bundled `analysis.R` when the call did not pass the
  argument. The Shiny app's radio defaults to `"low"` as well. A 0.5.1/0.5.2
  rating that relied on the default reproduces only with
  `rob_some_concerns = "high"`.

## New features

* **`rob_direction_check = FALSE`** in `assess_rob()` and `grade_meta()`.
  `TRUE` reproduces 0.5.x on both branches exactly: the five zone rules decide
  the dominated judgment (including rule 5's two-level downgrade) and the
  undominated leaf, directionally, via `small_values`. It is **Beyond Core
  GRADE (Guide Appendix 11)**, retained for the reproducibility of 0.5.x
  analyses, and every judgment it produces says so in its notes and in
  `fig2_branch`. The figure lights only the dominance node and its "yes" edge
  in this mode. Stored as `$rob_direction_check`; `export_bundle()` writes it
  (and `pubias_important_effect`) into the bundled `analysis.R`. The Shiny app
  does not offer it.
* `assess_rob()` requires `small_values` only when `rob_direction_check =
  TRUE`. `grade_meta()` still requires it, for Imprecision.

## Shiny app (3.5.0)

* The Risk of bias and Publication bias charts are the Guide's Fig 7-2 and
  Fig 9-1, and their captions cite them ("formerly Core GRADE 4 Fig 2 / Fig 5").
  The risk of bias caption names pmatools' numeric reading of the
  substantial-differences node and no longer describes the five direction
  rules.
* The publication-bias wizard lights the computed Q0 node from the start,
  prints its answer under the chart ("Important effect: …", read off the last
  rating; assumed yes before one exists), and ends at the result without
  asking anything when it is no.
* The "Where do studies rated 'some concerns' belong?" radio defaults to
  "Some concerns count as low risk of bias", matching the package.

## Documentation and provenance

* `?grade_flowcharts` rewrites the risk of bias and publication bias sections
  and cites the Core GRADE Guide. SPEC.md §5.1, §5.1a and the new §5.5d are the
  contract; shiny/SPEC.md §3.4.12 the app's side.

# pmatools 0.5.2

## Changes to exported tables

* **A mean difference can show the comparison group and the intervention
  group again.** Add an optional `score_type` column (`"endpoint"` or
  `"change"`) to the study data. `run_ma()` reads it without being asked and
  attaches it to the fit; the Summary of Findings then fills "With control"
  with the inverse-variance pooled mean of the control arms of the
  **endpoint** studies only, and "With intervention" with that value plus the
  pooled MD and the MD's 95% CI. Change-score studies still count in the MD.
  A footnote states the derivation. Without the column (or with no endpoint
  study, or for an SMD) the two cells stay empty, as in 0.5.1. The column
  passes through `ingest_data()` (aliases `endpoint_or_change`,
  `measure_type`), into a bundle's `data_long.csv`, and so into the bundled
  `analysis.R`. A value other than `endpoint` / `change` / blank aborts, as do
  two arms of one study that disagree.

* **The BMJ Effect cell of a mean-difference row is now empty.** It repeated
  the Difference cell beside it word for word; the MD stays in Difference. A
  responder-converted single row keeps its Effect cell, which carries the
  derived odds ratio. The CSV mirror of the multi-outcome table follows the
  `.docx`. The GRADEpro layout is unchanged.

* **Word output: wide tables are landscape and fit the page.** Every `.docx`
  is now A4 with 0.75 in margins, and each table is narrowed to the text width
  when it is wider: the BMJ table with its plain-language column (10.3 in) and
  the GRADEpro table with domain columns (11.3 in) were cut off at the right
  margin of the landscape page. `grade_report()` mixes orientations — the
  title and the Summary of Findings on a landscape page, the domain-by-domain
  rationale on portrait pages. The stand-alone table files
  (`sof_table.docx`, `grade_table.docx`, `summary_of_findings.docx`,
  `evidence_profile.docx`, `indirectness_table.docx`) are landscape
  throughout. They were US Letter landscape before; they are now A4, the
  page size of the portrait sections.

# pmatools 0.5.1

## Breaking changes

* **`rob_some_concerns` now defaults to `"high"`, not `"low"`.** Studies rated
  `"some concerns"` are folded into the **high** risk-of-bias group unless you
  say otherwise, which changes the high-RoB weight share, the Core GRADE 4
  Fig 2 dominance gate, and therefore the risk-of-bias judgment and any
  certainty rating that follows from it. **A rating made before 0.5.1 without
  this argument reproduces only if you now pass `rob_some_concerns = "low"`
  explicitly.** `export_bundle()`'s generated `analysis.R` renders the value it
  actually rated with, so an existing bundle is unaffected.

  Core GRADE 4 settles nothing here — the phrase "some concerns" does not occur
  in it, and it declines to fix the low/high boundary at all ("may be an issue
  that will be impossible to resolve") — so the default is pmatools' own choice,
  and it is now the conservative one. `"some concerns"` is the judgment RoB 2
  returns for a study it declines to call low risk of bias; folding it low
  asserts the one thing the assessment would not. It also matches the first of
  the three worked boundaries Core GRADE 4 quotes, and the Shiny app, which has
  offered `"high"` as its default since the control existed. The two disagreed
  until now, so a rating reproduced by calling the package directly could differ
  from the one the app had shown.

* **Eight ids leave the risk-of-bias `flow_path` vocabulary, because the
  drawing no longer has them.** `.ROB_FIG2_NODE_IDS` drops
  `pma-rob-leaf-rule1` … `rule5`, `pma-rob-leaf-rulena`,
  `pma-rob-edge-direction-rules` and `pma-rob-edge-magnitude-notassessable`,
  going from 27 ids to 19. A `flow_path` recorded by an earlier release that
  names any of them lights nothing when it is drawn against the new figure.

  The five direction-of-bias rules are unchanged and still decide the judgment;
  what changed is that they are no longer *drawn*. Core GRADE 4 Fig 2 has
  exactly two boxes and two leaves below "check the direction of bias", and
  enumerating the rules as six numbered leaves put six verdicts on the page
  where the source has two sentences — so the column is gone, and the dominated
  branch now runs `node-dominance → edge-dominance-yes → node-direction →
  edge-rules-{responsible|conservative} → node-bias-{…} → edge-{…} →
  leaf-{ratedown|noratedown}`.

  **The rule number is not lost.** It is recorded, as it always was, on the
  `fig2_branch` fact, and named in the domain notes, the Summary of Findings
  footnote and the Evidence Profile. `domain_facts(g, "Risk of bias")` is the
  stable reader; `flow_path` is a drawing route and always was.

  `pma-rob-edge-magnitude-notassessable` is merged into
  `pma-rob-edge-magnitude-similar`, relabelled *"Similar/Not assessable"*. Both
  already reached the same leaf and rated down neither way. The two are still
  not the same finding, and the distinction still travels — in the note ("the
  magnitude question is never asked") and in `fig2_branch` — but two arrows
  into one box showed a reader two routes rather than two meanings. Same
  reasoning that deleted `pma-rob-edge-appreciable-no`.

* **The domain judgment values are now Core GRADE's own words, `"serious"` has
  moved from −2 to −1, and passing a bare `"serious"` is an error for this
  release.** The stored vocabulary was `"no"` / `"some_concerns"` / `"serious"`,
  and it disagreed with the source by exactly one step: pmatools' `"serious"`
  was Core GRADE's *very serious*. A reader with a Core GRADE paper in one hand
  and this code in the other was one step out on every domain, and the package
  needed a whole display layer to paper over it. The values are now
  `"not_serious"` (0), `"serious"` (−1), `"very_serious"` (−2) and
  `"extremely_serious"` (−3), which is Core GRADE 1's list verbatim.

  The rename moves `"serious"` from −2 to −1 **without changing its spelling**,
  which is the one change a script cannot notice: it would keep running and
  report a different certainty rating, and silently fail to reproduce a
  published analysis. So pmatools refuses the bare string rather than guessing
  which release you wrote it against, and the error names both readings:

  | you meant | write |
  |---|---|
  | rate down 1 level — Core GRADE's *serious* | `"some_concerns"` |
  | rate down 2 levels — Core GRADE's *very serious* | `"very_serious"` |

  Both spellings mean in 0.5.1 exactly what they meant in 0.5.0, so migrating
  is a search-and-replace with no judgment calls in it. The refusal covers the
  scalar domain arguments, per-study `rob` / `indirectness` vectors,
  `rob_overrides` values and `rob_strata()`. **It is temporary**: one release
  later it will be deleted and a plain `"serious"` will be accepted as −1 like
  any other value.

  `"no"`, `"some"` and `"some_concerns"` stay accepted permanently and
  silently, because their meaning never moved. Everything that *reads* a
  judgment — `$domain_assessments$judgment`, the domain notes, the Evidence
  Profile, the Summary of Findings tables, the exported `.docx` — now contains
  the canonical spelling, so a consumer matching on judgment strings must match
  the new form. `$downgrade` is unchanged and remains the reliable thing to
  read.

* **`small_values` is required, and a call without it aborts.** It says which
  way benefit runs for the outcome: `"desirable"` when a small value is good
  (mortality, symptom severity), `"undesirable"` when a small value is bad
  (response rate, remission). Migration is one argument per `grade_meta()` call
  — or one entry in `grade_meta_multi()`'s `common` list, which covers a whole
  batch — and there is nothing to decide that the review has not already
  decided.

  It was optional, and two domains guessed in its absence. Risk of bias fell
  back to "further from the null" (`|TE_all| > |TE_low|`) for the Core GRADE 4
  Fig 2 direction-of-bias check, and then **warned that the assumption had
  determined the downgrade** — a package that has to say "this guess decided
  your rating" is saying the argument should never have been optional. The
  optimal information size used Core GRADE 2's relative risk *reduction* as
  written, so for an outcome whose events are the desirable thing the
  alternative event rate landed on the wrong side of the modest RRR and the OIS
  was powered against the wrong tail. Both guessing branches, and the warning,
  are gone.

  **The bug that motivated it:** `export_bundle()` wrote `small_values = NULL`
  into the bundled `analysis.R` whenever the caller had not routed the argument
  through `grade_args`, so a "reproducible" script re-ran the OIS on the other
  side of the RRR and documented a different analysis from the one it came
  from. The rated object now carries `$small_values` and the bundle reads it.

  **There is no escape hatch, and that is deliberate.** `require_threshold =
  FALSE` exists because rating without a MID is a legitimate methodological
  choice — Core GRADE 7 asks users to read the CI first and pin down a MID only
  where the verdict depends on it. Rating without a direction is not a choice:
  every outcome a review rates has one, and "direction unknown" only ever means
  the outcome has not finished being specified. The abort carries condition
  class `"pmatools_direction_gate"`, and `grade_meta_multi()` re-raises it
  rather than demoting it to a per-outcome warning, exactly as it does the
  threshold gate. `assess_rob()` and `assess_imprecision()` require it too.

  **This is the third breaking change in 0.5.1, and the only one that cannot
  change a number behind your back.** The judgment-vocabulary rename and the
  risk-of-bias labels above both had to be defended against silence — a script
  that kept running and reported a different rating — which is why the
  vocabulary rename spends a whole release erroring on `"serious"`. A missing
  required argument has the opposite failure mode: the call stops, names what
  is missing, and nothing is rated until you answer. That is why it is
  acceptable to add a third break here rather than wait.

* **A fourth domain level, `"extremely_serious"` (−3), exists and is manual
  only.** Core GRADE 1 lists it ("or, rarely, extremely serious") and pmatools
  had no value for it. It is now reachable through any scalar domain argument,
  with the written rationale those already require, and through the override
  menu on all five Step 3 domain tabs in the Shiny app. **No automated path
  produces it, and none may** — none of the Core GRADE flowcharts describes a
  three-level downgrade, so there is no rule to implement; `GRADE_LEVEL_AUTO_MAX`
  records the cap and a test asserts it against every function that can build a
  domain row. It is deliberately absent from the app's "Other considerations"
  control, which stays 0 / −1 / −2: that control is not a Core GRADE domain.
  Certainty still stops at Very Low, so a −3 that takes the total past the
  floor is reported as Very Low with `certainty_score = 1`.

* **The analysis is no longer filtered to one level of an `outcome` column, and
  the Step 2 "Outcome" selector is gone.** Data carrying an `outcome` column
  with more than one level used to render a selector and pool only the rows
  matching it. On a continuous review that is backwards: an `outcome` column
  naming one measurement scale per study (PHQ-9, HAMD, BDI) is the ordinary
  shape of the data a standardized mean difference exists to pool, and the
  filter cut it down to whichever scale sorted first — leaving, in the common
  case, a single study. Selecting nothing withdrew the analysis silently, so
  Step 3 reported it as an unconfigured domain rather than as a missing choice.
  `outcome` is now a descriptive column and every row is pooled. `run_ma()`
  still refuses the one shape that cannot be pooled — the same `studlab` under
  two outcomes, which would count that study twice — but its abort now fires
  only on that condition and names the offending studies, where it previously
  fired on any file with more than one outcome label anywhere. A caller that
  relied on the old abort to catch a multi-outcome file must filter the data
  itself, or check that each study appears once.

* **Continuous outcomes default to presenting the SMD or MD itself, not a
  proportion of responders.** The Configuration tab's responder conversion was
  a checkbox ticked by default, which read as though converting were a step on
  the way to a rating. It never was: Chinn's SMD-to-OR conversion reaches
  `sof_table()` only and `grade_meta()` has never seen it. It is now a two-way
  choice (`input$sof_presentation`, replacing `input$convert_smd_to_or`)
  defaulting to the effect itself, with the threshold section moved above it.
  A Summary of Findings table that used to come out in responder form will now
  report the SMD or MD unless the responder option is picked. The certainty
  rating is unaffected either way — it has always read the decision threshold
  on the analysis scale. `sof_table()`'s and `export_bundle()`'s
  `convert_smd_to_or` arguments are unchanged and still default to `FALSE`.

* **The optimal information size for an SMD outcome changes, and with it some
  Imprecision ratings.** The continuous OIS combined a threshold in
  standardized units with a standard deviation on the raw scale, so a review
  with a pooled SD of 4 asked for 12,991 participants where the correct target
  is 785. An SMD is already expressed in standard deviations, so its sigma is
  1; mean differences and ratios of means keep the pooled SD, which is correct
  for them. Figure 4 only consults the OIS on the large-effect path, but there
  the error inflated the shortfall: on the fixture added with this change the
  verdict moves from "consider rating down two levels" to "rate down one
  level". Any saved SMD rating that turned on the OIS should be re-checked.
  `SPEC.md` §5.5 described the multiplication the code never performed and now
  describes what runs.

* **Shiny app: the exported ZIP has the multi-outcome layout, always.** The app
  used to build the flat single-outcome bundle for whichever outcome was on
  screen and then append one extra `sof_table_combined.docx` covering the
  saved ones. A ZIP therefore mixed two things: one outcome's plots, results
  and tables at the root, and a summary table describing outcomes whose plots
  were nowhere in the file. It now exports the layout `export_bundle()` already
  had for a `pmatools_set`: `summary_of_findings.docx` / `.csv`,
  `evidence_profile.docx`, `data_long.csv`, `analysis.R` and `README.txt` at the
  root, and one numbered `outcomes/NN_name/` directory per outcome — with a
  single outcome getting the same tree, one directory deep. Every path in the
  ZIP moves: `forest_plot.pdf` is now `outcomes/01_<slug>/forest_plot.pdf`,
  `grade_table.docx` is `outcomes/01_<slug>/evidence_profile.docx`,
  `sof_table.docx` and `sof_table_combined.docx` are both now the root
  `summary_of_findings.docx`, and `analysis.R` re-runs every outcome rather than
  one. The Step 4 checkboxes change with it — their values are now the
  bundler's own `include` vocabulary, so `grade_table` splits into `sof` and
  `evidence_profile` and `sof_combined` becomes `sof`. The responder
  presentation of a continuous outcome travels with it: `grade_table()` now
  applies the SMD-to-odds-ratio conversion per row (see the feature entry
  below), so the presentation the reviewer picked in Step 3 is what the root
  `summary_of_findings.docx` shows.

* **Export bundles no longer contain PNG plots.** Every plot used to ship twice,
  once as a PDF and once as a raster PNG of the same figure, in both the
  single-outcome and the multi-outcome layout. Only the PDF ships now, so a ZIP
  that used to hold ten plot files holds five, and `forest_plot.png`,
  `forest_plot_rob.png`, `forest_plot_full.png`, `funnel_plot.png`,
  `funnel_trimfill.png`, `pubias_missing_forest.png` and
  `rare_event_method_forest.png` are gone. The generated `analysis.R` drops its
  PNG device calls to match. A pipeline that picks a plot out of the bundle by
  name has to read the `.pdf`; the PDF is the higher-fidelity copy of the two
  and was always written alongside, so nothing is lost but the raster. The
  app's on-screen plot previews are a separate path and are unaffected.

* **Shiny app: a certainty domain is confirmed by ticking its box, and by
  nothing else.** The export gate used to accept substantive input in the
  domain as a confirmation — a filled per-study risk-of-bias table, an answered
  Indirectness PICO question, an OIS override, a judgment override with a
  rationale — and the checkbox was one route among several. It is now the only
  route. A review that used to reach Step 4 with Risk of Bias confirmed by its
  table alone will now find the download locked until that box is ticked, and
  the same is true of every other domain. The stricter gate is intended: the
  old rule could report a domain as unconfirmed while the checkbox on screen
  was ticked (a tick left over from the previous outcome), and confirm a domain
  whose box was visibly empty, so the one thing the reviewer could see was the
  one thing that did not decide it. It would also have opened the gate by
  itself for any widget that ships preselected. Configuration is unchanged: it
  still requires its values to be set as well as its box ticked. Nothing about
  navigation is locked — the tab strip and the stepper still move freely, and
  what a domain is *rated* as is untouched. See `shiny/SPEC.md` §3.4.13.

* **Shiny app: there is no Save button. An outcome is banked automatically.**
  The "Save this outcome's assessment as …" button on the Step 3 "Final
  certainty" tab, the "already saved — replace?" modal behind it and the
  saved-outcome list beside it are all deleted. An outcome is written into the
  Summary of Findings table the moment its sixth certainty domain is
  confirmed, and rewritten whenever the rating it holds changes (debounced
  750 ms). Confirming all six domains was already the reviewer's statement
  that the rating was finished — the button behind that statement could only
  be forgotten, and was: six ticks, then an empty Step 4 table. A session that
  relied on *not* pressing Save to keep a provisional rating out of the table
  no longer can; delete the row on Step 4 instead, or leave a domain
  unconfirmed. Two behaviours change with it. **Renaming an outcome in Step 2
  now renames its saved row** rather than adding a second one — outcomes carry
  a session-stable uid, and `pma_upsert_outcome()` matches on that rather than
  on the display name; a review that had deliberately duplicated a row by
  renaming it will find one row. **An outcome with a blank name is not
  saveable**: the old key fell back to the literal string `"Outcome"`, which
  under an automatic save would be banked as a row every time "+ Add next
  outcome" blanked the name. **The saved-outcome list moved to Step 4**, below
  the combined table it feeds; the per-row Move / Mark primary / Remove
  controls are unchanged and there is now one copy of them rather than two.
  See `shiny/SPEC.md` §3.4.14 and §3.5.5.

* **Shiny app: the Risk of Bias sensitivity-analysis change threshold is no
  longer settable.** `rob_inf_threshold` — the slider on the Configuration tab
  labelled "Sensitivity-analysis change threshold (Risk of Bias only)" — is
  deleted, and the app no longer passes `rob_inflation_threshold` to
  `grade_meta()` at all. The package default `PMA_ROB_INFLATION_THRESHOLD` now
  applies unconditionally, so a review that had moved the slider will rate Risk
  of Bias against 20 percent instead — this release moves that default too, see
  the entry below — and the judgment can change on the one rule that
  consults it (a bias-favouring shift within the same non-trivial zone) and on
  whether the analysis is restricted to the low risk-of-bias studies. The
  control was a pmatools convention rather than a Core GRADE 4 rule, and a
  reviewer had no basis on which to move it. `grade_meta()` still takes the
  argument, so a script that sets it is unaffected; the bundled `analysis.R`
  writes whatever the package default is at the time it is generated.

* **Shiny app: Indirectness now takes the subdomain path by default, which
  changes the exported bundle.** The four Core GRADE 5 PICO radios ship
  preselected to "yes" instead of blank. The *rating* is unchanged — blank used
  to send `indirectness = "no"`, four "yes" answers fold worst-case to the same
  "no", and certainty, every domain judgment and every downgrade are identical
  either way — but `indirectness_subdomains` is now populated for every outcome
  rather than absent. Consequently `indirectness_table()` stops aborting on an
  app-rated object; the multi-outcome bundle gains
  `outcomes/<nn>_<outcome>/indirectness_table.docx`, which it writes only when
  subdomain judgments exist; the bundled `analysis.R` carries an
  `indirectness_subdomains = data.frame(...)` literal in place of `NULL`; and
  `results.txt` reports the four answers rather than "Overall judgment provided
  by user." A pipeline that keys on the presence of the indirectness artifact
  will start seeing it. The point of the change is that the old default was
  silent: the domain scored no downgrade while the screen showed four
  unanswered questions.

* **Inconsistency rates down two levels when the estimates point in opposite
  directions, and this deliberately departs from Core GRADE 3.** The automated
  and manual flowcharts used to cap that branch at `"some_concerns"` (−1),
  citing Core GRADE 3's own sentence that a compelling reason to rate down
  twice for inconsistency is "sufficiently unusual that it need not concern
  users of Core GRADE". The reasoning for reversing it: the branch is not
  "studies disagree more than the eye likes" — that is the neighbouring
  `heterogeneous` branch, which still rates down one level and is unchanged.
  This branch fires only when a substantial share of point estimates sits above
  the chosen threshold, a substantial share sits below it, and no credible
  subgroup explains the split. The reviewer cannot say which direction the
  intervention works in, and leaving such a body of evidence at Moderate
  overstates it. Core GRADE 3 calls the two-level case unusual rather than
  wrong, and pmatools' 20%-each-side gate is what makes it unusual: ordinary
  disagreement never reaches it. An analysis that scored −1 here now scores −2,
  so overall certainty can drop one band without any change to the input data
  — check `domain_assessments` before comparing a rating against an earlier
  run. `.INCONSISTENCY_CAP_NOTE` is replaced by
  `.INCONSISTENCY_TWO_LEVEL_NOTE`, which states the departure in the notes
  wherever the branch fires; the risk-of-bias one-level cap (`.ROB_CAP_NOTE`)
  survives, narrowed, for the reasons in the next entry. See `SPEC.md` §5.2.

* **Risk of bias rates down two levels when excluding the high-RoB studies
  moves the pooled estimate across the null, and this deliberately departs from
  Core GRADE 4.** This partly reverts 0.5.0, which capped *every* automated
  risk-of-bias path at `"some_concerns"` (−1) on the grounds that Core GRADE 4
  describes no two-level risk-of-bias downgrade — every leaf of its Fig 2 reads
  "rate down" / "do not rate down", and the paper's only two-level move is
  rating *up* observational evidence. That reading of the source is unchanged;
  what changed is the conclusion drawn from it for one rule.

  **Rule 5 of the direction-of-bias check** — the dominated branch, zones
  differing *across* the null — now returns `"very_serious"` (−2). It is not
  "the estimate moved when the high-RoB studies were dropped": that is rule 3
  and rule 4, which still rate down one level and are unchanged. Rule 5 fires
  only when the pooled estimate sits beyond the chosen threshold on one side of
  the null and the estimate restricted to the low/some-concerns-RoB studies
  sits beyond it on the *other*, so the direction of the effect is what the
  high risk of bias studies produced, and reporting that body of evidence as
  Moderate overstates it. `.ROB_TWO_LEVEL_NOTE` states the departure in the
  notes wherever the branch fires.

  **The two levels require a supplied threshold.** With `threshold = NULL` the
  trivial zone collapses to `{0}`, so "opposite sides of the null" degrades to
  "opposite signs", which two near-null estimates can satisfy by an arbitrarily
  small movement. Rule 5 still fires there and still rates down, one level,
  with `.ROB_SIGN_FLIP_NO_THRESHOLD_NOTE` saying which gate is missing.

  Everything else keeps the 0.5.0 cap, and `.ROB_CAP_NOTE` is narrowed to say
  so without claiming to cover the whole domain: rules 3 and 4, the
  all-studies-high-RoB case (there is no restricted estimate there to have
  landed anywhere, so it cannot borrow rule 5's reasoning), and the
  not-assessable paths all still stop at −1.

  **What changes in a rating.** An analysis that scored −1 on rule 5 now scores
  −2, so a review that previously came out **Low** can now come out **Very
  low**, and one that came out Moderate can come out Low — with no change to
  the input data. Check `$domain_assessments` before comparing a rating against
  an earlier run. To keep the old result, pass the scalar override
  `rob = "some_concerns"` with `rob_rationale`. See `SPEC.md` §5.1.

* **The decision flowcharts drop three things that were not decisions.** The
  Risk-of-Bias chart no longer opens with "Any study at high risk of bias?":
  with no high-risk study the dominance share is 0, which is below the gate,
  and there is nothing to exclude, so that case now routes through the
  surviving chart instead of through a node of its own. The Publication-bias
  chart drops the `Q1`–`Q4` prefixes from its question nodes and from the app's
  wizard headings and breadcrumb — the numbering is Core GRADE 4 Fig 5's, but
  the chart interleaves a pmatools node between Q1 and Q2, so on screen it
  numbered neither the source nor the route — and drops its two "qualitative
  assessment required" leaves, whose judgment was `"no"` and whose caveat lives
  in the notes and in the warning. The `"Q1:"`–`"Q4:"` prefixes inside the
  domain **notes** are deliberately kept: they travel into `evidence_profile()`
  and the exported `.docx` as the ordered record of the assessment. Code
  reading `flow_path` against a hard-coded id list must drop
  `pma-rob-node-anyhigh`, `pma-rob-leaf-nohigh`, `pma-rob-edge-anyhigh-no`,
  `pma-rob-edge-anyhigh-yes`, `pma-pubias-leaf-qual-q3`,
  `pma-pubias-leaf-qual-q4`, `pma-pubias-edge-q3-na` and
  `pma-pubias-edge-q4-na`, and rename `pma-incon-leaf-down1` to
  `pma-incon-leaf-down2`.

* **The Risk-of-bias inflation threshold now defaults to 0.20, not 0.10.**
  `rob_inflation_threshold` is the relative change of the pooled estimate that
  counts as bias-favouring inflation on Core GRADE 4 Fig 2's *dominated* branch
  (rule 3, "rate down") and as a "substantially different magnitude" on its
  *non-dominated* branch (`analysis_set = "low_only"`, which by default refits
  the model). Doubling it means analyses that used to rate down for risk of
  bias, or to be refitted on the low-RoB subset, may now do neither — **so a
  stored analysis re-run under this release can report a different certainty
  rating and different pooled numbers with no change to the input data.**

  The old value was too tight to be about bias. `TE_low` is always a
  fixed-effect estimate while `TE_all` usually is not, so the two differ by the
  estimator alone; with any real heterogeneity that gap routinely clears 10%,
  and the domain rated down on arithmetic rather than on risk of bias. Core
  GRADE 4 puts no number on either node — the dominance gate is the only one
  its Fig 2 footnote quantifies — so both values are pmatools conventions and
  neither is the source's.

  Pass `rob_inflation_threshold = 0.10` to `grade_meta()` to restore the old
  behaviour. The default now lives in one place,
  `PMA_ROB_INFLATION_THRESHOLD` in `R/domain_rob.R`, which `assess_rob()`,
  `.flowchart_rob()`, `.assess_bias_direction()` and `export_bundle()`'s
  fallback all read; it used to be a literal `0.10` repeated at each of those
  four sites. The comparison is unchanged and still strict (`>`), so a relative
  change of exactly 0.20 does not rate down. The Shiny app has exposed no
  slider for this since 0.5.1 and takes the package default, so the app moves
  with it.

* **"Reporting bias is plausible" no longer rates the evidence down on its own
  (Shiny app).** The Publication bias tab's overall reporting-bias question
  offered three answers, and the middle one was a rule Core GRADE 4 Fig 5 does
  not contain: a `"no"` was rewritten, after `grade_meta()` had returned, into
  a forced rate-down 1 *regardless of the remaining nodes*. A reviewer who
  thought reporting bias plausible and then went on to answer the funnel-plot
  question found the funnel answer had counted for nothing, and the domain note
  said the rating had been decided by a question they had answered two screens
  earlier.

  The question now has **two** answers and only one of them decides anything.
  `"Yes — reporting bias is unlikely; do not rate down"` is the pmatools
  short-circuit it always was and still reaches
  `grade_meta(pubias_registry_complete = "yes")`. `"No — reporting bias is
  plausible; go on to the Figure 5 nodes"` carries on down the chart and lets
  Q2–Q4 decide, which is exactly what the deleted third option ("leave it to
  the Figure 5 nodes") used to do — so that option is gone with the rule, and
  `STEP3_PUBIAS_DEFER` with it rather than being left unused. The `(rate down
  1)` promise is off the label because nothing promises it any more.

  **What changes for a reviewer:** an analysis that answered `"no"` and rated
  the domain *serious* on that answer alone now takes whichever judgment the
  Figure 5 nodes reach, which for most bodies of evidence is *not serious*.
  Certainty can therefore come out one level higher than it did in 0.5.0 on the
  same answers. To keep the old rating, use the tab's **Override** control,
  which asks for the written rationale the deleted rule never did. The package
  API is unchanged: `assess_pubias()` never had this rule.

* **The publication-bias `k` fact is the bare study count.** `domain_facts(g,
  "Publication bias")$value` for `key = "k"` read `"12 (Q2 threshold: 10)"` and
  now reads `"12"`. A Summary of Findings footnote is the one place a reader
  meets that string with no flowchart beside it to say what a "Q2" is. The
  threshold is unchanged and still stated in the domain note (`"Q2: Statistical
  analysis feasible (k = 12 >= 10)"`), where the sentence around it gives it a
  meaning. Consumers matching on the fact's `value` string must adjust;
  `numeric` was always the count and is unchanged.

## New features

* **Step 3 knows when it is rating a rare-event analysis, and says so — without
  rating anything down for it.** When the reviewer accepts the rare-event
  workflow, `state$ma` already *is* the sparse-data fit, so every domain was
  already being rated on it; what was missing is that Step 3 never said which
  method produced the estimate, never said whether the rating would survive a
  different one, and ran three domain computations whose assumptions the data
  had already broken. `grade_meta()` gains `rare_flow`,
  `rare_one_arm_total_zero` and `rare_method` (all off by default, so nothing
  changes for an analysis that never met the workflow), and under them:

  - **The optimal information size switches to an event basis.** Core GRADE 2
    Fig 4 compares participants, because participants are what limits an
    ordinary trial. At a 0.5% event rate a "sufficiently large" participant
    count carries a dozen events, and the OIS then reports a body of evidence
    as adequately sized when nothing in it could have detected anything. The
    same power calculation is compared against total events instead, and a new
    `ois_basis` fact names the basis **on every path** — "83% of the OIS" is two
    different claims on the two bases.
  - **The fitted suite becomes a sensitivity analysis for the rating.** Step 2
    already showed it as a sensitivity analysis for the *estimate*. Every
    method is now asked Core GRADE 2's own question — does the 95% CI cross the
    chosen threshold — and the Imprecision tab and the domain note report
    unanimity, or name the disagreeing methods with their intervals.
    Disagreement means the imprecision judgment rests on a method choice rather
    than on the evidence, which is worth knowing and costs no new statistics.
  - **The Inconsistency I² surrogate is withdrawn, not reinterpreted.** On
    sparse binary data τ² is badly estimated and I² inherits that, so the
    automated path reports *not assessable* and records **no I², τ² or Q at
    all** — a caveat beside a number is read past and the number is not. The
    manual flowchart and the scalar override are unchanged and are the routes
    that still work.
  - **Publication bias takes Core GRADE 4 Fig 5's k < 10 branch at any k.**
    Egger's regression loses validity on sparse binary data, and Fig 5 already
    has the branch for "Egger is not available to you". The wizard, the lit
    chart and `assess_pubias()` route together, so the answer given at the
    registry question is the answer that rates the domain. **No node is added
    to Fig 5.**
  - **One arm with no events at all** makes Imprecision *not assessable*, in
    those words: there is no finite effect and no interval to compare with a
    threshold.

  **None of these rates anything down**, and no domain's decision rule changed:
  Core GRADE has five domains and sparse data does not earn a sixth. The test
  suite closes on exactly that assertion — turning the flag on over ordinary
  data moves no judgment, no downgrade and no final certainty.

  Two supporting changes travel with it. The rated object carries a `$rare`
  record naming the method, so the Configuration tab can state where the
  estimate came from and the bundle's `results.txt` prints it, together with
  the statement that **no 0.5 continuity correction was applied** — the suite's
  methods are correction-free by construction, and a correction that was never
  applied otherwise leaves no trace at all. And the app's per-N display unit
  gains 10,000 and 100,000, seeded from the control-arm event rate: at these
  rates the Summary of Findings was printing `0 per 1,000` against `0 per
  1,000` with a difference of `0 per 1,000`. The decision threshold follows the
  same unit, because an effect and the threshold it is judged against on two
  different scales is a failure mode this project has had once already.
  (`R/rare_step3.R`, `SPEC.md` §4.5, `shiny/SPEC.md` §3.4.14.)

* **The three publication-bias reference tabs each carry a status dot, and
  none of them rates anything.** The funnel plot, the trim-and-fill funnel and
  the missing-results (RoB-ME) table sit on a tabset, one at a time, so a
  reviewer who never clicks past the first never learns that the other two
  disagreed with the answer they had just given the wizard. Each tab title now
  carries a marker saying what that tab's diagnostic found: 🟢 nothing to worry
  about, 🟡 worth reading before moving on, 🔴 the strongest signal the tab can
  give, and ⚪ **not computed**, with the reason as its tooltip. The fourth
  state is deliberately not a colour — each of these diagnostics declines to
  compute on exactly the sparse data where reporting bias is most likely, so
  "not computed" painted green would read as "nothing found".

  Two new algorithms sit behind them, both in the package rather than the app
  so a test can hold them to a contract (`R/pubias_status.R`,
  `R/pubias_missing.R`; `SPEC.md` §5.5b, `shiny/SPEC.md` §3.4.8a and §3.4.8b):

  - **Trim-and-fill** reuses the risk-of-bias direction check
    (`.assess_bias_direction()`), asked of the pair (original pooled effect,
    trim-and-fill adjusted effect) instead of (whole body, low-RoB subset), so
    `PMA_ROB_INFLATION_THRESHOLD` stays shared and the five rules stay in one
    place. It runs on **whichever scale puts the null at zero** — the absolute
    risk difference per 1,000 for a binary outcome, the internal scale for
    MD / SMD / RoM. On a raw odds ratio, `|OR| = 2.0` and `|OR| = 0.5` are
    equidistant from the null in fact and four-fold apart in the arithmetic,
    which would make every zone and magnitude rule wrong for one of them. With
    no usable baseline risk the dot is ⚪ rather than quietly falling back to
    the internal scale.
  - **Missing results** answers one question: how far from the observed pooled
    effect would the missing studies have to lie before the conclusion
    changes? The `m` missing studies are given one shared effect `δ` and an
    imputed standard error borrowed from the observed studies as
    `median(seTE·√n) / √n_j`; `tau²` is held at its observed value, and the
    tipping point solves in closed form. Its ordered decision is the load-
    bearing part: adding studies shrinks the pooled standard error, so a body
    of evidence can cross the decision threshold on **precision alone**, with
    the missing studies reporting exactly what the observed ones did. That case
    is 🔴 and is asked before the magnitude comparison, which on its own would
    have called it reassuring. `results_known` then acts as a direction
    **gate** — three of its five labels imply which way the missing effect
    lies, one unconstrained row makes the union everything, and an
    all-`Not measured` table is capped at 🟡, because an outcome that was never
    assessed cannot have been suppressed for what it showed.

  **No dot value reaches `assess_pubias()` or `grade_meta()`.** Core GRADE 4
  Fig 5 has no node for a funnel p value, for trim-and-fill or for missing
  results, and the wizard's answers stay the only thing that rates the domain;
  `test-pubias_status.R` and the app's `test-pubias-dots.R` are the standing
  structural guards on that. The marker takes its own class
  (`pma-tab-status`) and its own shape — a CSS-drawn rounded square — so it
  cannot be confused with `pma-tab-mark`, the round glyph on the Step 3 domain
  tabs one level up that means "opened, not yet confirmed". `pma-tab-mark` is
  untouched.

* **`sof_table()` gains `keep_effect_scale`, so a continuous outcome can be
  shown as its own effect AND as a proportion of responders in one row.** Core
  GRADE 6 recommends presenting the two together; pmatools offered them as an
  either/or, and the Shiny app's own on-screen note conceded that the agreement
  check Core GRADE 6 asks for was therefore out of reach. Passing
  `convert_smd_to_or = TRUE, keep_effect_scale = TRUE` now puts both in **one
  row** — no extra rows, no extra columns. Each arm cell holds the mean-scale
  value on its first line(s) and the responder proportion on the last; the
  Difference cell holds the standardised mean difference first and the
  per-1000 risk difference second; and the arm headers become the
  measure-neutral "With control" / "With intervention", since "Risk with
  control (per 1,000)" would head a cell whose first line is a mean and whose
  denominator applies to only half of it.

  When the mean-scale half cannot be computed honestly — no usable control-arm
  summaries, or an SMD with no reference SD to re-express it with — the row
  **degrades to the responder-only presentation** rather than printing an empty
  line or failing, and a footnote names the reason.

  In the Shiny app this is the third option of the Configuration tab's
  presentation radio ("Both, in one row … (what Core GRADE 6 recommends)"). The
  default stays "The <sm> itself, on its own scale": "both" also demands a
  control responder proportion the reviewer has to justify, and defaulting to a
  presentation that demands an assumption is how the assumption stops being
  examined. In a multi-outcome table the choice rides per row on
  `"pmatools_display"` (`keep_effect_scale` joins `PMATOOLS_RESPONDER_FIELDS`),
  so one outcome can show both scales beside another that shows only its
  effect. `export_bundle()` takes the argument too, and the generated
  `analysis.R` emits it.

  **Both new arguments are back-compatible; this is not a `feat!:`.**
  `keep_effect_scale` defaults to `FALSE`, `convert_smd_to_or` is unchanged,
  and a call that does not name the new argument keeps the presentation it had.

* **The Shiny app can put an outcome nobody reported into the Summary of
  Findings table.** `not_reported_outcome()` and `add_not_reported()` have been
  package API since earlier in this cycle, and the tables, the exported `.docx`
  and the generated `analysis.R` all handled such a row — but nothing in the
  app could create one, so the only way to satisfy Core GRADE 6's "cover every
  patient-important outcome, including the ones the evidence base is silent on"
  was to write R by hand. Step 4's **+ Add next outcome** now asks which kind of
  outcome is being added: one to analyse from the data (the previous
  behaviour), or one to record as not reported. The second route collects an
  outcome name, an optional follow-up and an optional reason — the reason
  becomes a numbered footnote on the row — and the row then travels through the
  combined table, the ZIP's `outcomes/NN_name/results.txt`, and an
  `add_not_reported()` call in the bundle's `analysis.R`, exactly as a
  hand-built set's would. The app's footnote claiming such rows were absent
  from its tables is gone with it.

  A `pmatools_not_reported` deliberately does not inherit `"pmatools"`, so
  everything in the app that filters saved outcomes now says which classes it
  wants: rows with no analysis stay out of `run_ma_multi(outcomes = )`,
  `data_long.csv`, `grade_meta_multi(per_outcome = )` and the risk-of-bias
  labels, and stay in the table's row order and the ZIP's directory numbering.
  A bundle whose outcomes are *all* not reported is refused: it has no analysis
  to build from.

* **Trim-and-fill is stated as a 20% exaggeration check, next to the funnel it
  belongs to.** The Reporting bias tab printed the original and the
  trim-and-fill adjusted pooled effects and left the reviewer to compare them
  by eye. `.pubias_trimfill_inflation()` and `.pubias_trimfill_line()` in the
  new `R/pubias_trimfill.R` now ask the same question the risk-of-bias
  direction check asks of the low risk of bias subset — is the estimate that
  may be exaggerated more than a fifth further in the direction that favours
  the intervention? — of the trim-and-fill adjustment, sharing
  `PMA_ROB_INFLATION_THRESHOLD` so the two cannot drift apart. **It rates
  nothing.** Core GRADE 4 Fig 5 has no trim-and-fill node, `assess_pubias()`
  does not read this function, and the printed sentence says so: it is material
  for the reviewer answering the funnel-asymmetry question, and the
  per-analysis knob `rob_inflation_threshold` is deliberately not routed here,
  so tuning a *rating* cannot move a *display*.

* **Cochrane RoB 2's three judgments and ROBINS-I's four are accepted
  verbatim, and the app's per-study editors are dropdowns rather than free
  text.** The package documented a four-level "Cochrane RoB 2.0" vocabulary —
  `"No concerns"` / `"Some concerns"` / `"Serious concerns"` /
  `"Critical concerns"` — and RoB 2 defines no such thing. It has **three**
  judgments (low risk of bias / some concerns / high risk of bias); the extra
  severity belongs to ROBINS-I, which is for non-randomised studies. Only
  `"Some concerns"` in that list was anyone's published wording, and neither
  tool's own labels for its other levels were accepted at all.

  `grade_meta()`, `rob_strata()`, `plot_forest_rob()` and
  `plot_forest_indirectness()` now take `"Low risk of bias"`,
  `"Some concerns"` and `"High risk of bias"` (RoB 2), and
  `"Low risk of bias"`, `"Moderate risk of bias"`, `"Serious risk of bias"`
  and `"Critical risk of bias"` (ROBINS-I, whose top two fold onto the `high`
  stratum because Core GRADE describes no three-level risk-of-bias
  downgrade). **Nothing was removed**: the three older pmatools phrasings keep
  working permanently, because they are what extraction sheets and scripts
  written against v0.4–v0.5.1 contain. They are simply no longer presented as
  RoB 2's, in `README.md`, `SPEC.md` and every error and warning message that
  used to list them.

  In the Shiny app, the per-study Risk of Bias and Indirectness grids on Step
  3 offer a three-value dropdown instead of a cell to type into. A mistyped
  label used to land the study in the `"unknown"` stratum — `rob_strata()`
  warns, and the app showed that warning nowhere. Risk of Bias is labelled in
  RoB 2's words; Indirectness has no such instrument, so its three stay
  pmatools' own (**Low / Some / High indirectness**) rather than borrowing a
  vocabulary that would claim more than the column means. Both still store
  `"low"` / `"some"` / `"high"`, so bulk buttons, Step 1 and banked outcomes
  are unaffected.

* **New `detect_column_roles()` reports which column filled each
  `ingest_data()` role.** Given a data frame or a vector of column names, it
  returns one row per canonical long-format role (`studlab`, `treat`, `n`,
  `event`, `mean`, `sd`, `outcome`, `rob`, `indirectness`, `subgroup`) naming
  the source column that fills it, whether the match was canonical or by
  alias, and whether `ingest_data()` aborts without it. The alias list it reads
  is the one ingest itself renames by — extracted to `PMA_INGEST_ROLE_ALIASES`
  and shared — so a role reported as filled is a role `ingest_data()` fills,
  including the order rules (canonical beats alias; the first alias listed
  wins; `group` goes to `treat`, leaving `subgroup` empty). Nothing about the
  `ingest_data()` contract changes.

* **Step 1 of the Shiny app answers "did my data load correctly?" rather than
  dumping the file.** The preview card opens with a green load banner ("36
  rows, 18 studies, long format.", replacing a monospace `Status:` line), and
  the preview itself now defaults to the analysis columns — the bundled sample
  is 39 columns wide and five of them are the analysis — with an
  **All columns** toggle beside it, and
  the bulk risk-of-bias buttons that previously existed only inside Step 3's
  Risk of Bias tab are repeated below the table, where the data-entry pass
  happens. Both sets write the same `state$rob_table`; the Step 3 copies stay.

* **`grade_table()` presents a continuous outcome as a proportion of
  responders, row by row.** `sof_table()` has taken `convert_smd_to_or` /
  `baseline_risk` / `threshold_label` / `chinn_invert` since v0.2, which is the
  right shape for a table of one row and the wrong one for a combined table:
  the answer differs per outcome, and a binary row has no answer at all. The
  combined table now reads the same four names off each rated object's
  `"pmatools_display"` attribute — the channel that already carries the
  per-outcome export arguments — and applies them per row, in both layouts. One
  table can therefore hold a converted continuous outcome, an unconverted one
  and a binary one; the `*` footnote explaining Chinn's formula is written once
  when any row used the conversion and not at all when none did, with each
  converted row's direction and threshold on its own line. **A row that asks
  for the conversion and cannot support it — a non-SMD/MD effect measure, no
  responder proportion in (0, 1), no usable pooled estimate — keeps its
  unconverted presentation and says why in a numbered footnote against that
  row, rather than aborting.** `sof_table()` still aborts on the same
  conditions, because its table *is* that row; in a combined table one outcome
  must not cost the reviewer the whole document. The Shiny app banks the choice
  with the outcome, `export_bundle()` carries it into the root
  `summary_of_findings.docx` and `.csv`, and the generated multi-outcome
  `analysis.R` re-stamps it so re-running the script reproduces the same table.
  See `SPEC.md` §4.9.

* **The heterogeneity estimator and the random-effects confidence interval are
  both choices now, and the model that ran is printed above the results.**
  `run_ma()` and `run_rare_ma()` accept `method.tau` values `"PM"`, `"SJ"`,
  `"ML"` and `"EB"` alongside the existing `"REML"` and `"DL"`; REML remains the
  default. Cochrane's Handbook (§10.10.4.1) no longer endorses DerSimonian-Laird
  and the simulation literature favours REML for continuous outcomes and
  Paule-Mandel for binary ones, so both are now reachable without leaving the
  app. Separately, the Hartung-Knapp adjustment was being applied automatically
  at k ≥ 3 and appeared in no control, no summary and no output — and the app
  never passed `hakn` to `run_ma()` at all, so the automatic rule could not be
  overridden from the interface. Step 2 gains a "Random-effects CI" selector
  (Auto / Hartung-Knapp / Classic) that defaults to that same automatic rule, so
  existing analyses are unchanged, and a line above the results now names what
  the fit actually did: `Random effects (REML), Hartung-Knapp CI, k = 12`.
  Forcing Hartung-Knapp below three studies warns and applies it as asked.

* **Shiny app: the Publication bias wizard shows the whole route from the
  start, and its three reference plots become a tabset.** The Figure 5 chart
  used to appear only after the domain had been rated, under the verdict, so a
  reviewer answering the third question could not tell that two more were
  coming — a one-question-at-a-time wizard that never said how long it was. The
  chart now sits **above** the wizard and is drawn from the first node onwards:
  unlit to begin with, lighting up node by node as answers arrive. It is lit
  from the answers rather than from the `flow_path` fact, by a new pure
  `step3_pubias_flow_ids()`, because that fact does not exist until the domain
  has been rated. The wizard itself is unchanged and is still the only place
  anything is answered; the copy under the verdict no longer repeats the
  figure, and the breadcrumb is now the "change" links alone — the lit chart
  says what its prose trail used to. Below the wizard, the funnel, the
  trim-and-fill funnel and the missing-results (RoB-ME) editor become three
  panels of one tabset, each at full width, instead of a funnel that appeared
  only at one question and two blocks folded into `<details>`. None of the
  three is gated on a wizard node any more: all three are reference material,
  all three are computable as soon as the analysis exists, and gating them hid
  each one exactly when a reviewer might want to check it against a different
  question. No judgment, note or export changes.

* **Shiny app: Step 3 says how far through it you are, and where the next click
  goes.** Each domain tab's Next stays greyed (with the reason on hover) until
  that domain's box is ticked; the tab strip marks a confirmed tab with a tick
  and an opened-but-unconfirmed one with a dot; the card header and the stepper
  both read "n/6", so the count is legible from the other three steps. Every
  message that names a domain still to be confirmed — the Final certainty
  banner and the Step 4 download lock — now names it as a link that opens that
  tab. The seven-tab strip scrolls sideways on its own rather than widening the
  page, which is what it was doing on a phone.

* **Shiny app: Step 3 stops explaining itself at length.** The five collapsed
  "How is this judged?" accordions are gone (about 600 words), and so is the
  Configuration tab's 115-word opener, the verbatim machine-generated note
  parked under every domain verdict, the Indirectness "no judgment recorded
  yet" banner, the MIC warning under the Decision threshold, and the
  provenance notes on Publication bias and Imprecision. What replaces them is
  what was already on screen: the flowchart under each verdict draws the
  algorithm and lights up the branch taken, and the reference line names the
  source paper. Nothing is hidden instead of deleted, and nothing is lost from
  the record — the verbatim note still travels into the Evidence Profile and
  the exported `.docx`. Muted explanatory lines are now capped at one desktop
  line and a test enforces it. Two other things moved: the outcome-direction
  echo gained a box of its own on Configuration, and `rob_some_concerns` moved
  from Configuration to the Risk of Bias tab, next to the verdict it produces
  (its review-wide scope is unchanged).

* pmatools now ships **drawings of the decision flowcharts it implements**, and
  the app highlights the path a given analysis actually took. Four domains have
  one — Risk of bias (Core GRADE 4 Fig 2), Inconsistency (Core GRADE 3 Fig 2),
  Imprecision (Core GRADE 2 Fig 4) and Publication bias (Core GRADE 4 Fig 5).
  Indirectness does not, and that is not an omission: Core GRADE 5 Table 2
  grades it on a gradient across the four PICO elements, so there is no branch
  to draw. The figures live in `inst/figures/`, are documented under the new
  `?grade_flowcharts` topic — which also names the function implementing each
  algorithm — and are reproduced in `man/figures/` for the help pages, with a
  test asserting the two copies never drift. They are pmatools' own diagrams
  rather than reproductions of the BMJ figures, because the algorithm differs
  from the source in ways a reader has to see: five enumerated direction rules
  the source does not enumerate, a Figure 5 node that is not one of Figure 5's
  four, and Inconsistency edges labelled with numeric surrogates Core GRADE
  declines to quantify. Each figure says so.
* Every flowcharted assessor now records the path it took as a `flow_path`
  fact — a space-separated list of node ids matching the ids in the SVG — so a
  renderer can highlight the route without parsing prose back out of `notes`.
  The ids each assessor may emit are declared beside it and checked against the
  drawing by `tests/testthat/test-flowchart-nodes.R`, so adding a branch without
  drawing it fails the build. `flow_path` is machine-only and is filtered out
  before facts are rendered as prose, so it never appears in a Summary of
  Findings footnote.
* `assess_pubias()` records facts for the first time (`k`, `egger_p` where the
  test ran, and `flow_path`), and `grade_meta()` now lifts them into
  `$domain_facts`. Indirectness remains the one domain with no facts, for the
  reason above; `domain_facts()`'s documentation no longer implies otherwise.
* The Risk of bias, Inconsistency and Imprecision assessors now record the
  numbers behind their judgment in a structured form, reachable with the new
  exported `domain_facts(x, domain = NULL)` and stored on the rated object as
  `$domain_facts`: a tibble per domain with a stable machine `key`, a human
  `label`, a pre-formatted `value` and the raw `numeric` when the fact is
  scalar-numeric. Risk of bias records the high-risk study count and weight
  share, the pooled estimate with and without those studies, and which Core
  GRADE 4 Fig 2 branch was taken; Inconsistency records I-squared, tau-squared,
  the Cochran Q p value and the zone tally against the chosen threshold;
  Imprecision records the confidence interval, whether it crosses the null and
  where it sits relative to the threshold, the optimal information size, and
  the Core GRADE 2 Fig 4 path with a flag for whether the OIS approach was
  applied. This replaces regex-parsing `domain_assessments$notes` — a host
  application that wanted the Fig 4 path had to strip it back out of a sentence
  — with values it can read and compute with. `notes` is unchanged, down to the
  byte: the facts are a machine-readable companion to the prose, not a
  replacement for it, and the prose remains the authoritative record of why a
  domain was rated the way it was. Indirectness and Publication bias keep
  prose-only notes; the container is domain-agnostic, so they can adopt it
  later without a change to the accessor or the renderers.
* `plot_forest_rob()` gains `some_concerns_as`, so the stratified forest can
  show the **two** groups the algorithm analysed rather than the four
  descriptive strata. `NULL` (the default) is the existing four-way
  `low` / `some` / `high` / `unknown` split, byte-for-byte; `"low"` or
  `"high"` folds to `Low risk of bias` / `High risk of bias` under
  `subgroup.name = "Risk of bias (as analysed)"`. The fold is not a second
  implementation of the rule — it asks the same internal `assess_rob()` uses
  for `rob_some_concerns`, which is why the argument carries that name, and
  unrated studies land on the side they land on in the rating. Pass the value
  you passed to `grade_meta()` whenever the plot sits next to a rating: with
  the four strata and the common `rob_some_concerns = "high"`, the figure and
  the judgment beside it disagree about how many groups there are. Folding at
  the call site is still not supported — `rob_strata()` owns that vocabulary
  and warns on labels invented elsewhere. See SPEC.md §4.3a.

* A single display vocabulary for domain judgments. `GRADE_LEVEL_SOURCE_WORDING`
  had no consumers and two hand-written copies of it had drifted: the internal
  level `"serious"` is Core GRADE's **very serious** (−2), so a renderer that
  wrote its own `switch()` could print "Serious" for −1 in one place and −2 in
  another. `.grade_level_wording()` (`R/utils.R`) is now the only function that
  turns a judgment into words, `evidence_profile()` calls it instead of its own
  duplicate, and the Shiny app's badges, verdict lines and override menus read
  the same function. Output is unchanged — `evidence_profile()` was already
  correct — but there is now one place to change it. See SPEC.md §5.0.

* `sof_table()`, `grade_table()` (both `"gradepro"` and `"bmj"` layouts) and
  `evidence_profile()` render those facts as numbered footnotes for the domains
  that pulled the rating down, with the marker on the certainty cell — after
  the symbol in the GRADEpro layouts, and beside the domain name inside the BMJ
  "Due to serious risk of bias [1] ..." sentence. A reader can now see *why* a
  rating fell without opening the notes. In `grade_table()` the domain-fact
  footnotes continue the same `[n]` register as the per-outcome analysis-set
  notes and name the outcome they belong to, so one footer never shows two
  different `[1]`s; the analysis-set and publication-bias sentences keep their
  existing numbering and wording.

* Both Summary of Findings layouts now fill **both arm-level columns for
  continuous outcomes** — Core GRADE 6's preferred presentation — instead of the
  difference alone: the control cell is the inverse-variance weighted mean of
  the control arms and the intervention cell is that value plus the pooled
  difference, with an SMD rescaled by the pooled within-arm SD of the control
  arms (Cochrane Handbook 15.5.3.2) first; both derivations are footnoted and
  binary tables are byte-for-byte unchanged.

* New exported `not_reported_outcome()` and `add_not_reported()`: a Summary of
  Findings table can now carry an outcome the review prespecified that **no
  included study reported**. Core GRADE 6 asks the table to cover every
  patient-important outcome the review addressed, including the ones the
  evidence base is silent on, but every row of `grade_table()` was derived from
  `x$meta`, so such an outcome could not be expressed at all. Its row names the
  outcome (and its follow-up), reads "Not reported" in the participants,
  effect, arm-level and Difference cells, and "Not rated" in the certainty
  cell — not blank, because a blank cell cannot be told apart from a forgotten
  one, which is the whole argument for showing the row. A supplied `reason`
  becomes a numbered footnote on the row, sharing the pool with the
  risk-of-bias analysis-set notes. Both table layouts are supported, as are
  `grade_report()` and `export_bundle()` on the set; `reorder_outcomes()` and
  `set_primary()` treat the outcome like any other. The row is deliberately
  *not* an `evidence_profile()` row — all five domain columns are judgments
  about a body of evidence, and there is none — so `evidence_profile()` and
  `sof_table()` refuse it with a message saying where it belongs instead.

* `export_bundle()` takes a `style` argument on both methods, so a caller can
  export the Summary of Findings layout it renders on screen. Previously
  `export_bundle.meta()` had no such argument and always wrote the GRADEpro
  layout; a host application that showed the BMJ Core GRADE table could only
  match it by withholding `"grade_table"` from `include` and writing
  `sof_table.docx` itself. `style` is forwarded to `sof_table()` for
  `sof_table.docx` and to `grade_report()` for the certainty appendix, so a
  bundle no longer mixes two layouts, and it is rendered into the generated
  `analysis.R` — the script now regenerates the table the bundle actually
  ships. The same fix applies to `grade_table()` in the multi-outcome script.
* `export_bundle.meta()` also takes `follow_up` and `unit`, the two
  presentation arguments of the BMJ layout ("Outcome and follow-up" is its
  first column). Both fall back to `grade$follow_up` / `grade$unit`, which is
  where `grade_meta_multi()` records them, so an outcome rated as part of a set
  keeps its follow-up line when exported on its own; both are rendered into
  `analysis.R`. The `pmatools_set` method needs no such argument:
  `grade_table()` reads them off the rated objects, and so does the generated
  script.

* New exported `sof_add_notes(x, notes)`: appends caller footnote lines to a
  `sof_table()` / `grade_table()` flextable, styled like the footnotes those
  functions write themselves. Both `export_bundle()` methods take the matching
  `sof_notes` argument — appended to `sof_table.docx` and to
  `summary_of_findings.docx` respectively, and rendered into `analysis.R` as a
  `sof_add_notes()` call, so the script still reproduces the table that was
  exported. This is the last thing that forced a host application to write the
  SoF .docx outside `export_bundle()`: an annotation pmatools cannot derive (a
  rare-event alert, a scope caveat, a registration number) can now be handed to
  the bundler. `sof_notes` does not reach the certainty appendix.

* **A certainty rating can now answer one of four clinical questions, and the
  reviewer says which.** Core GRADE 2 rates certainty *in a claim*, and until
  0.5.1 pmatools asked one claim of every analysis — is the effect clinically
  important? The Shiny app's Configuration tab opens with a **Clinical question**
  radio, and the choice drives the threshold that is read, the sides of it that
  are tested, the Next gate, the Summary of Findings sentence and the footnote
  under the table.

  Nothing in the mapping is a new methodological rule. Each question picks
  `grade_meta()` arguments that already existed, plus the two new ones below:

  | question | `threshold_type` | `rating_target` | `threshold_sides` | `plain_language_frame` | threshold required? |
  |---|---|---|---|---|---|
  | superiority | `"null"` | auto (Fig 2) | `"both"` | `NULL` | no |
  | clinically important superiority | `"mid"` | auto (Fig 2) | `"both"` | `NULL` | yes; `suggest_threshold()` may seed it |
  | equivalence | `"mid"` | pinned `"little_to_no_difference"` | `"both"` | `"equivalence"` | yes, and **no default** |
  | non-inferiority | `"mid"` | pinned `"little_to_no_difference"` | `"worse_only"` | `"non_inferiority"` | yes, and **no default** |

  **Clinically important superiority is the default and reproduces the old
  behaviour exactly** — `threshold_type = "mid"`, the target derived by Core
  GRADE 2 Fig 2 from the pooled point estimate, both sides of the threshold
  tested. A call that names none of the new arguments is byte-for-byte what it
  was, and a reviewer who never opens the radio gets the rating, the plain-
  language sentence and the footnotes they got before. To reproduce an old rating
  there is nothing to do.

  The two margin questions pin the rating target through the **existing** manual
  override path, not through a new derivation branch, so
  `.resolve_rating_target()` already writes *"Auto-derived target would have
  been: important\_effect"* into `rating_target_note` — a point estimate lying
  beyond the margin is therefore already recorded as a mismatch between the
  question asked and the evidence found, and that note already reaches the
  Imprecision domain notes, `evidence_profile()`, `grade_report()` and the
  exported bundle. The mandatory `rating_target_rationale` is a **constant** per
  question: the reviewer is not overruling a derivation on a hunch, they are
  answering a different question, and asking them to retype that per outcome
  trains them to type anything.

* **New `grade_meta(threshold_sides = c("both", "worse_only"))`: which sides of
  the threshold Imprecision tests.** `threshold_type` says *which* threshold the
  rating is anchored to; this says which of its two sides the test asks about.
  `"both"` is the default and is the two-sided question every release up to 0.5.1
  asked. `"worse_only"` is the non-inferiority question: a confidence interval
  running far past the **better**-side threshold is not evidence against
  non-inferiority and no longer rates the claim down.

  The argument is plural on purpose. `inconsistency_threshold_side` already
  exists in the same signature meaning something else entirely — which side of
  the threshold the study *point estimates* fall on, Core GRADE 3 Fig 2 Step 2 —
  and a singular `threshold_side` one word away from it is a trap.

  Which side is worse comes from `small_values` and from nothing else, through a
  new internal `.threshold_worse_sign()` that reads the same argument
  `.ois_target_increase()` reads — so an optimal information size powered for the
  benefit direction and a threshold tested on the worse side cannot end up being
  two different questions about one analysis. `"desirable"` (a small value is
  good) makes the worse side `+Threshold`; `"undesirable"` makes it
  `−Threshold`. `worse_only` **requires a threshold**: `.check_threshold_sides()`
  aborts with condition class `"pmatools_threshold_gate"`, with **no number in
  the message**, because a margin is a protocol design value and not a
  convention pmatools can suggest. There is no `require_threshold = FALSE`
  escape hatch here — the margin *is* the question, so the escape has nothing to
  mean.

  Only the one-level test becomes one-sided. `T` is the threshold on the TE
  scale and `W = sign · T`:

  | boolean | `"both"` (unchanged) | `"worse_only"` |
  |---|---|---|
  | `crosses_threshold` | `T` or `−T` lies inside the CI | **`W` lies inside the CI** |
  | `crosses_both_thresholds` | `−T` and `+T` both lie inside the CI | **unchanged — still two-sided** |
  | `within_thresholds` | `−T ≤ lower` ∧ `upper ≤ T` | the worse-side limit has not reached `W` |
  | `beyond_thresholds` | the CI lies wholly outside the band on one side | the CI lies wholly beyond `W` on the worse side |

  **Why the two-level `−2` branch is deliberately not restated one-sidedly.** It
  is tempting to make its two thresholds the null and the worse-side margin for a
  non-inferiority question, and it is wrong. Take a CI of `(−0.5T, +1.5T)` with
  the worse side positive. The two-sided definition gives *serious* (`−1`): only
  `+T` is crossed. The one-sided restatement would give *very serious* (`−2`):
  both `0` and `+T` lie inside the interval. But non-inferiority is a **strictly
  weaker claim about the same interval** than equivalence is, so switching the
  question from equivalence to non-inferiority must never *increase* the
  downgrade — and that interval shape, a CI straddling the null with its upper
  limit past the margin, is the single most common real non-inferiority result.
  So `crosses_both_thresholds` is computed identically on both settings, the set
  of intervals earning `−2` by crossing both thresholds is unchanged, and
  **wherever `worse_only` still crosses the threshold,
  `downgrade(worse_only) ≥ downgrade(both)`**. `test-imprecision.R` proves that
  over a grid of CI bounds × `sm` × `small_values` rather than by inspection,
  because it is the test that would have caught the rejected restatement.

  **The inequality is not global, and the two exceptions are Fig 4's own
  structure rather than a sidedness bug.** Ceasing to cross the threshold moves
  the interval onto Fig 4's non-crossing branch, which has two-level rules of its
  own — a binary CI ratio at or above the cut-off, a continuous `N < 30%` of the
  OIS — that the crossing branch never consults. A large, imprecise effect lying
  wholly on the *better* side of the margin can therefore rate `−2` under
  `worse_only` where it rated `−1` under `both`: for instance a CI of
  `(−1.5, −0.2)` on the log-RR scale with `T = 0.5` and
  `small_values = "desirable"`, which records zone `within`, finds a 57%
  relative effect, and meets the risk-ratio CI-ratio cut-off of 3 at 3.67. That
  is Fig 4 answering its own question correctly about an interval it was never
  asked about before. Both instances over the test grid are pinned by name in
  `test-imprecision.R` so the next reader knows the behaviour is known, and
  neither weakens the reductio above: the rejected restatement deepened the
  downgrade **on the crossing branch**, where Fig 4 offers no such escape.

  The null-to-margin region the rejected restatement was reaching for is not left
  silent. It is surfaced by the existing `two_level_manual` prompt, which fires on
  exactly `crosses_threshold && !crosses_both_thresholds` and now carries a
  `worse_only` arm saying that the CI is consistent with the intervention being
  better *and* with it being worse by more than the Threshold — Core GRADE 2 Fig
  4's own second two-level condition, surfaced for the reviewer rather than a
  rule Core GRADE 2 does not state, automated.

  **`.classify_imprecision()` is not modified**, and neither is the route through
  `inst/figures/impre.svg`. Its nine branches are Fig 4 and they stay Fig 4; all
  relabelling travels through the `threshold_label` and `two_level_label`
  parameters it already had. `.IMPRE_FIG4_NODE_IDS` gains **no new id** — what
  differs under `worse_only` is the *definition* of the threshold at the
  `node-crosses` box, which is caption-level, not a new branch — and
  `test-flowchart-nodes.R` carries a `worse_only` case whose whole assertion is
  that it emits only existing ids. See `SPEC.md` §4.5.1b.

* **New `grade_meta(plain_language_frame = )`: two plain-language families for a
  margin question, and neither of them is GRADE wording.** An equivalence or a
  non-inferiority rating is not a claim about a *direction* but a claim about a
  *boundary*, which is why the existing increase / decrease / little axis
  misfires on them — "increases mortality" answers a question nobody asked of an
  equivalence rating. `PLAIN_LANGUAGE_FRAMES` gains `equivalence` and
  `non_inferiority` beside the existing `null` and `mid`, keyed by the threshold
  zone rather than by the sign of the effect: `within` (the CI has not reached the
  margin), `crosses` (the margin lies inside the CI), `beyond` (the CI lies
  wholly past it). Three values, not two, and the third is the point of it — an
  interval lying *entirely* beyond an equivalence margin does not "may exceed" the
  margin, it exceeds it.

  **The provenance warning is part of the feature.** Core GRADE 6 Box 1 has **no
  counterpart for either question**: it writes exactly two columns, the null and
  the MID, and neither of them states a claim about *a margin having been
  respected*. So all 18 new cells carry a new tag,
  `[pmatools; no Box 1 counterpart]`, documented in the same comment block as
  `[Box 1]` / `[Table 3]` / `[composed]`, and no cell of either family may claim
  `[Box 1]` or `[composed]` — `[composed]` is reserved for a Box 1 qualifier
  applied to a Box 1 frame, and here there is no Box 1 frame to apply one to.
  What the two families take from Box 1 is its **grammar** — actor, one certainty
  adverb, predicate, outcome — and nothing else of it. **They must not be cited
  as GRADE wording.** `test-plain_language.R` audits the tag count, the absence
  of the other two tags, the single-adverb rule, and a standing guard that no
  cell anywhere in `PLAIN_LANGUAGE_FRAMES` contains the word "MID".

  `.plain_language()` gained exactly two named, defaulted parameters,
  `frame_family = NULL` and `threshold_zone = NULL`; `threshold_type` was
  deliberately **not** widened, because it is a value users pass to
  `grade_meta()` and adding `"equivalence"` to its enum would make a presentation
  choice look like a threshold choice. Resolution is `frame_family` when it names
  a family, else `threshold_type` exactly as before — so a pre-existing object,
  which carries none of the new fields, reaches the cell it read before. A
  missing or unrecognised zone returns `NULL` and drops the column, the same rule
  the missing-direction path already followed, and `Very low` is unaffected:
  `PLAIN_LANGUAGE_VERY_LOW` is already zone- and direction-neutral and its early
  return sits above all family resolution. `pmatools` does **not** infer
  `"equivalence"` from a pinned target alone — that is also what a legitimate
  pre-existing manual override looks like, and reinterpreting one would reword
  somebody's Summary of Findings sentence to a question they never asked. See
  `SPEC.md` §5.5c for the eighteen cells verbatim.

* **Three new fields on the rated object**, all additive: `$threshold_sides`
  (`"both"` / `"worse_only"`), `$plain_language_frame` (`NULL` /
  `"equivalence"` / `"non_inferiority"`, presentation only — nothing there
  reaches a judgment) and `$threshold_zone` (`"within"` / `"crosses"` /
  `"beyond"`). The zone is **lifted from the Imprecision `threshold_zone` fact
  rather than recomputed**, because a second derivation is a second chance to
  disagree, and it is `NULL` when the domain recorded no facts (the scalar
  `imprecision` override) or when no threshold zone applied. It travels as a
  machine-only fact so the plain-language families never parse
  `threshold_position`'s prose to find it. `print()` extends its existing
  parenthetical with `", worse side only"` and nothing more, so pre-existing
  output is byte-identical; it does not print the four-question name, because the
  package does not know it.

* **Shiny app: the Clinical question control, and a threshold box that follows
  it.** The radio is rendered first on the Configuration tab, above the Decision
  threshold section on both the binary and the continuous branch, because it is
  the question the threshold answers. The heading, the input label, the body copy,
  whether the box may be prefilled and whether a source badge belongs over it all
  follow the choice: the two superiority questions keep the existing per-measure
  label and help verbatim, while equivalence and non-inferiority get *"Equivalence
  threshold"* / *"Non-inferiority threshold"* headings, a scale phrase in the
  label, and — on non-inferiority — a sentence naming **which side is the worse
  one**, taken from the same `.threshold_worse_sign()` the rating asks. A
  one-sided test whose side the reviewer cannot see on screen is a silent exit. An
  amber banner says so when the pooled estimate already lies beyond the margin: a
  legitimate finding, and the one a reader is most likely to invert, since
  certainty is rated *in* the equivalence claim and a `Low` there means
  non-equivalence is reasonably clear rather than equivalence being uncertain. All
  five arguments the question picks are exported into the bundle's `analysis.R`,
  and the question is banked with the outcome, so a combined Summary of Findings
  carries one question footnote per row. `shiny/SPEC.md` §3.4.10b is the
  specification.

## Behaviour changes

* **Every heading in an exported .docx now starts its own page.** In
  `evidence_profile.docx` each outcome's profile opens a fresh page, and in
  `grade_report(format = "docx")` so do "Domain-by-Domain Rationale" and every
  per-outcome section after the first. Before this, a heading would strand
  itself at the foot of a page, under the *previous* table's footnotes, with
  the table it named beginning overleaf.

  **Keep-with-next was already on and was not enough.** officer's default
  template gives `heading 1/2/3` a `<w:keepNext/>`, but Word abandons
  keep-with-next when the block that follows cannot fit a page of its own —
  which an evidence profile carrying a full footnote block routinely cannot,
  so the pairing silently failed on exactly the tables that needed it.
  `flextable::body_add_flextable(keepnext = TRUE)` does not help either: in
  flextable 0.9.10 the argument is in the signature and never read. The break
  is therefore explicit, through a new internal `.docx_add_heading()` in
  `R/house_style.R` that every heading site in both writers goes through.

  **The cost is pages.** A document now runs at least one page per outcome, so
  a two-outcome bundle that was two pages is three or more, and a short
  profile leaves white space at the foot of its page. The trailing blank
  paragraph after each table is unchanged — it is what keeps two consecutive
  tables from merging, and replacing it with the break would put a blank page
  after the last outcome.

* **Three categories of footnote no longer appear under the exported tables.**
  All three described the tool or advised the reviewer rather than reporting
  anything about the evidence in the table, and all three were attached
  unconditionally:

  - the Core GRADE 6 "not implemented in this table" note, on every Summary of
    Findings the Shiny app rendered or exported. Its two remaining caveats are
    recorded in `README.md` under "Limitations and future work";
  - the "Recommended reading: Chinn S. Stat Med. 2000; Heimke F, et al. BMJ
    Ment Health. 2024" tail of the `*` responder footnote, and the app's
    standing CER/EER recommendation. Everything else in the Chinn note — the
    formula, the direction, the threshold, the "this is NOT Core GRADE 6's
    option 2" paragraph and the derived-quantity sentence — is unchanged, and
    both citations remain in `SPEC.md` §12 and `README.md`;
  - the sentence in `indirectness_table()`'s footer declaring the table
    layout, the 4-point scale and the header wording to be pmatools
    conventions. The attribution is stated in `?indirectness_table`,
    `SPEC.md` §4.13 and `README.md`; the footer keeps the provenance line the
    disclaimer hangs off, the mark key, the rate-down rule, the worst-case
    default and the Core GRADE 5 Table 2 gradient.

  Abbreviation and symbol legends, the numbered `[n]` domain-fact notes, the
  risk-of-bias analysis-set note, the "Not reported" explanation, the Core
  GRADE disclosure line and the rare-event caution are all untouched.

* **A bundle's generated `analysis.R` can now contain no `sof_add_notes()`
  call at all.** The Shiny app's exported SoF footnotes are down to the
  rare-event caution, which fires only when an outcome's event rate is below
  2%, so a set where none does produces a script with no annotation step. The
  script still reproduces the table that was exported; `sof_add_notes()` and
  the bundler's own handling of an empty note vector are unchanged.

* **A mean-difference forest plot's automatic x-axis is now bounded in
  standardised units, and both its ends are round numbers.** The range still
  starts as the 5th-to-95th percentile of the study confidence limits plus 10%
  padding, but that rule is scale-equivariant — it cannot tell a 40-point
  depression scale from a 4-point one — so one very wide trial used to drag the
  axis until the rest of the forest was a row of dots on the null line. The
  candidate range is now bounded to **±3 standardised units**: ±3 for
  `sm = "SMD"`, and ±3 × `compute_pooled_sd()` for `sm = "MD"`, which is the
  same bound expressed in the instrument's own units. Both ends are then
  rounded outward to multiples of a step drawn from `{1, 2, 2.5, 5} × 10^k`
  (4–8 intervals, 6 preferred), and the ticks are the multiples of that step,
  so the outermost ticks sit exactly on the two ends and the null line always
  carries one.

  **The bound never hides the result.** The range is widened, before rounding,
  to contain the pooled random-effects interval (falling back to the
  common-effect interval, then the point estimate), so a meta-analysis whose
  diamond runs past 3 SD gets a wider axis rather than a cropped one. Where no
  pooled SD can be derived — a `metacont` with no usable SDs, a `metagen`
  carrying only TE and seTE, any other continuous `sm` — the bound is skipped
  and the previous unbounded range is drawn, rounded; `plot_forest()` does not
  fail over a missing SD. An `xlim` the caller supplies, including the Shiny
  app's x-min / x-max fields, is untouched as before: only its ticks are
  chosen. Ratio scales (OR/RR/HR/RoM/IRR) keep the log-tick snapping they had.
  See `SPEC.md` §4.3.

* **The risk-of-bias figure's rate-down leaf reads "Rate down", and nothing
  else.** It carried "1 level, or 2 on rule 5 with a threshold supplied — Core
  GRADE 4 describes no two-level downgrade", which made the only coloured shape
  in the figure the wordiest one and named a rule the figure no longer draws.
  The source's two leaves are two phrases and pmatools' now match them. The
  two-level departure is stated in no fewer places than before: `.ROB_TWO_LEVEL_NOTE`,
  the notes of every judgment on that branch, the figure's `<desc>`,
  `?grade_flowcharts`, and the caption under the chart in the Shiny app.

* **Arm labels now reach the Summary of Findings footnotes, not just its column
  headers.** `label_intervention` / `label_control` are substituted into the
  base note, the BMJ absolute-effects note and the Chinn dichotomisation
  footnotes, so a review whose arms are "CBT-I" and "placebo" no longer reads
  *"Control event rate user-specified"* under a column headed *"Risk with
  placebo"*. `grade_report(format = "md")` receives them too — its markdown
  table printed *"Intervention rate (per 1,000)"* whatever it was asked for,
  while the `.docx` branch had threaded them from the start.

  **Output at the default labels is byte-identical to earlier releases**: the
  substitution is a no-op when nothing was named, so an existing script's
  tables do not move. Two rules keep free text readable in a sentence —
  `.arm_label_cap()` raises only the first character (so `"CBT-I"` is not
  shouted back), and `.arm_subject()` falls back to the generic word when the
  label is the package default, because *"OR > 1 = intervention better"* is not
  a sentence anyone writes.

  `export_bundle()` on a single outcome still takes no label arguments, by
  design: it calls `sof_table()` with the defaults so its shipped table and the
  `analysis.R` that rebuilds it cannot disagree.

* **Forest plots print `Mean` and `SD` to one decimal place, and the precision
  is now adjustable.** `plot_forest()` gains `digits_mean` and `digits_sd`,
  both defaulting to `1` and passed to `meta::forest()` as `digits.mean` /
  `digits.sd`. Nothing passed them before, so `{meta}`'s own defaults applied:
  `digits.mean = 2` and `digits.sd = 4`, i.e. an SD printed to twice the
  precision of the mean it belongs to, in a column wide enough to squeeze the
  forest itself. Neither is a precision any trial reports.

  **This changes the rendered output of every continuous forest plot** — the
  drawn one, the PDF in the export bundle and each of the Step 3 stratified
  copies. It is not a breaking API change: no argument changes meaning, no call
  has to be updated, and a caller who wants the old numbers passes
  `digits_mean = 2, digits_sd = 4`. `NA`, a negative value or anything not a
  length-1 finite number falls back to `1` rather than reaching
  `meta::forest()`, for the same reason the `addrow_*` arguments are sanitised:
  the retry that answers a `meta::forest()` error by stripping
  `leftcols`/`leftlabs` would delete the very columns these digits describe. A
  `digits.mean` / `digits.sd` passed through `...` still wins, and no longer
  collides with the argument. Both are exposed in the app's "Forest plot
  display" panel as **Mean decimals** and **SD decimals**.

* **The Shiny app defaults a continuous outcome to `SMD`, not `MD`.** A review
  pooling continuous outcomes at all is usually pooling several instruments
  (PHQ-9, HAMD, BDI), and a mean difference across two scales is not a
  quantity; `MD` remains one click away in the same radio. This is an app
  default only — no package function changes, and a saved outcome keeps the
  measure it was pooled with. Also fixes the neighbouring bug where changing
  the mean column rebuilt that radio from bare codes, silently collapsing
  `SMD (standardised mean difference)` back to `SMD`.

* **A Summary of Findings row converted with Chinn's formula now reports an
  absolute risk difference and a derived odds ratio.** This changes what two
  columns say for anyone using `convert_smd_to_or = TRUE`; no argument changed,
  so it is a behaviour change and not a breaking one.

  The **Difference** column used to keep the pooled estimate in standard
  deviation units — "0.49 fewer standard deviations (0.70 fewer to 0.27 fewer)"
  — on the reasoning that the risk difference the two rates imply is not the
  pooled continuous difference. It is not; but the column is headed "Absolute
  effects (95% CI) — Difference" and sat between two cells reading "300 per
  1000" and "772 per 1000", so an SD-unit string there was not an absolute
  effect at all and did not subtract to the two numbers beside it. It now reads
  "472 more per 1000 (393 more to 536 more)", built by the same formatter the
  binary rows use, so the direction words, the CI ordering and the "per 1000"
  label are identical for a converted row and a binary one.

  The **Effect** column gains a second line, "Derived odds ratio 1.41 (0.85 to
  2.35)" — `exp(SMD x pi / sqrt(3))`, which is what Chinn's formula emits. Not
  the risk ratio: that is `p1 / p0` and exists only once the assumed control
  proportion has been laid on top of the formula's output, so the odds ratio
  puts one fewer assumption between the pooled estimate and the number on the
  page. A second line and not a second column, because it is the same pooled
  estimate read on another scale and a column would present it as an
  independent result. It rides **under** the pooled estimate and never replaces
  it — the column header is built from the effect measure, so a cell holding
  only an odds ratio would sit beneath "Standardized mean difference", and the
  estimate every domain was rated on would be absent from the table reporting
  the certainty.

  Everything derived here is DERIVED, not fitted, and the Chinn footnote now
  says so and separates the two kinds: the odds ratio does not move with the
  assumed control proportion, while the two arm rates and the risk difference
  do, and it names that proportion.

  Internally the three proportions the conversion produces are computed once by
  a new internal `.chinn_rates()` rather than re-derived per cell, so the arm
  cells, the difference and the odds ratio cannot drift apart.
  `.format_ier_chinn()`'s output is byte-for-byte unchanged.

* **A continuous outcome no longer shows a pooled control-arm mean, and the
  Summary of Findings presented as "both" now takes two table rows.** This
  changes the table for **every** continuous outcome, including ones that never
  asked for the conversion.

  A continuous meta-analysis routinely pools endpoint scores together with
  change-from-baseline scores. The pooled contrast survives that; a pooled
  control-arm *mean* does not, and neither does anything built on one. So
  "With control" and "With intervention" are now **empty** for a continuous
  outcome unless the Chinn conversion is active, in which case they hold the
  responder rates and only those. The Difference column follows: for an SMD the
  standard-deviation string is gone — it restated the Effect column and rested
  on the same arm means — while for an MD the difference in the outcome's own
  units stays, because that is the pooled contrast itself.

  It also retires a mislabel. `pma_sof_unit()` returns "standard deviation
  units" for an SMD, which is right for the Difference column it was written
  for; the same value reached the arm cells, where a control mean already
  re-expressed on the outcome's own scale printed as "13.89 standard deviation
  units".

  With the mean-scale content gone, `keep_effect_scale = TRUE` would have
  rendered identically to the responder-only presentation, so it now splits the
  outcome across **two table rows** instead of stacking lines in one: the
  effect on its own scale above, the dichotomised reading below, with
  "Outcome and follow-up", "No of participants", "Certainty of evidence" and
  "Plain language summary" merged over the pair and a rule drawn between them.
  `grade_table()` renders such a pair beside single-row outcomes without
  disturbing the certainty colouring or the footnote markers, which are indexed
  by row.

* **Core GRADE 4 Fig 2's undominated branch now answers "similar or
  substantially different magnitudes of effect?" with the same five-rule check
  as the dominated one, which changes *which studies an analysis is run on*.**
  This is the largest-consequence change in this release. When the branch
  answers "substantially different", `grade_meta()` refits the meta-analysis on
  the low risk of bias subset (`rob_refit = TRUE`, the default), so the answer
  decides the pooled effect estimate, the rating target, the baseline risk,
  every other domain's judgment and the Summary of Findings table. **A stored
  analysis re-run under this release can therefore report a different pooled
  effect, a different certainty rating and a different set of included studies,
  with no change to the input data.** Compare `$rob_analysis_set` and
  `$meta$studlab` against an earlier run before comparing anything downstream
  of them.

  What moved: the branch used to judge **magnitude alone** — a zone change, or
  a relative change beyond `rob_inflation_threshold` in *either* direction,
  with rule 1's trivial-zone exemption. It now reads the five-rule verdict:
  rules 3, 4 and 5 (rate down) mean substantially different, rules 1 and 2 (do
  not rate down) mean similar. Rule 3 is gated on `small_values`, so **the
  direction gate now gates this branch too**: a shift past the inflation
  threshold that runs *away* from the bias-favouring direction reaches rule 2
  and is read as "similar". Fewer analyses are restricted to the low risk of
  bias studies than in 0.5.0, and the analyses that stop being restricted are
  exactly those whose *low*-RoB studies showed the larger effect.

  **This departs from the source, and pmatools says so on every judgment that
  answers the node.** Core GRADE 4 words that node symmetrically — "whether low
  and high risk of bias studies suggest similar or substantially different
  magnitudes of effect" — and names no direction, which is why 0.5.0 read it
  symmetrically. The symmetric reading turns out to be worse rather than merely
  different: under it one and the same pair of estimates is "substantially
  different" on this branch of Fig 2 and "not substantially different" one node
  away on the dominated branch, and nothing in the output says which answer the
  body of evidence has. `.ROB_DIRECTIONAL_NODE_NOTE` carries the reasoning into
  the domain `notes` on **both** leaves of the node, next to
  `.ROB_CAP_NOTE`'s and `.INCONSISTENCY_TWO_LEVEL_NOTE`'s disclosures. A
  reviewer who wants the symmetric reading can restrict the meta-analysis to
  the low risk of bias studies by hand and rate the restricted analysis.

  Rule 5's depth does not cross with its verdict: this branch rates down
  nothing, so a rating rule of any depth reaches the same leaf. The code tests
  the rule verdict against `"not_serious"` rather than enumerating rating
  levels, so a level added to the check later cannot leak a −2 into a branch
  whose leaves are "use all studies" and "use the low risk of bias studies".
  The internal `magnitude_substantial` field of `.assess_bias_direction()`,
  which existed only to hold the symmetric answer, is gone; `gate_note` is now
  returned separately, because the two branches draw a different consequence
  from a blocked direction gate. The `flow_path` vocabulary, the
  `pma-rob-edge-magnitude-similar` / `-different` edges and the two leaves are
  unchanged — the same picture, answered differently. See `SPEC.md` §5.1 Step
  2b.

* **The control-arm risk is supplied once, and `threshold_baseline`, `ois_p0`
  and `baseline_risk` now inherit it from one another.** All three name the
  same quantity — the control-arm event rate — and they feed three different
  calculations: converting an absolute (ARD) threshold to the analysis scale,
  powering the Optimal Information Size, and printing the Summary of Findings
  absolute-risk columns. Callers had to pass the same number to two or three of
  them, and the README's own worked example did exactly that. Now an argument
  left `NULL` takes the first value supplied to any of the others, in the order
  `threshold_baseline`, `ois_p0`, `baseline_risk`; an argument still `NULL`
  after that falls back to the pooled control event rate, as before. **A value
  you passed explicitly is never displaced by an inherited one**, because the
  three can legitimately differ — a Summary of Findings table drawn against a
  named risk group while the OIS is powered from the trials' own control arms.

  **Which calls now compute something different.** Nothing errors, and no call
  that already passed the same number to every argument it used changes at all.
  What changes is a call that supplied *one* of the three and let the others
  default:

  | you passed | what used to happen | what happens now |
  |---|---|---|
  | `baseline_risk` only, with `threshold_scale = "ard"` | the threshold was converted at the pooled control rate, and the OIS powered from it | both use your `baseline_risk` |
  | `threshold_baseline` only | the SoF printed the pooled control rate | the SoF prints your `threshold_baseline` |
  | `ois_p0` only, with `threshold_scale = "ard"` | the threshold was converted at the pooled control rate | it is converted at your `ois_p0` (the SoF already inherited `ois_p0`, and is unchanged) |

  The old numbers are recoverable by passing the pooled value explicitly to
  whichever argument should keep it. Two things are deliberately **not**
  inherited: a value of exactly `0` or `1` (`baseline_risk` accepts the closed
  interval and the other two do not, so donating one would turn a working call
  into an abort elsewhere), and a character `baseline_risk` (`"simple"` /
  `"metaprop"`), which names a computation rather than a value.

  **A silent fallback would be worse than asking twice, so it is not silent.**
  The new `$control_risk` field records the donor, the arguments that inherited
  and the number each of the three uses ended up with, and the same sentence is
  appended to the Imprecision domain notes — reaching `summary()`, the Evidence
  Profile, `grade_report()` and the exported bundle. `export_bundle()` now pins
  all three into the bundled `analysis.R`, `ois_p0` included, so a re-run
  reproduces the rating instead of inheriting a baseline the original never
  used. Nothing is appended and nothing is pinned differently when all three
  were supplied.

  The Shiny app already routed one control-group risk into both the threshold
  conversion and the OIS, so its output is unchanged. Collapsing the three
  arguments into one `baseline_risk` remains the eventual destination and is
  deliberately not in this release, which already carries a breaking rename;
  see `SPEC.md` §4.5.4.

* **The BMJ Summary of Findings header merges every column that is not an
  absolute effect.** The layout has two header rows, and only the three
  absolute-effect columns ever used both: the other five — outcome,
  participants, relative effect, certainty, plain language summary — left an
  empty cell above their label. The header background is one solid navy, so
  those blanks read as a full-width band with "Absolute effects (95% CI)"
  floating on it rather than as a heading over three columns. Each of the five
  is now merged vertically across both rows, with its label in the top row (a
  flextable span renders its top-left cell, so a blank top cell would have
  erased the label), and the header is bottom-aligned so all seven labels share
  a baseline. The merge reaches the exported `.docx` as `w:vMerge`. Cell
  contents are unchanged, in both the single- and multi-outcome tables.

* **An overridden domain's Summary of Findings footnote states the reviewer's
  reason.** The per-domain rate-down footnotes are built from `domain_facts`,
  which record what the *algorithm* found and are not rewritten when a reviewer
  overrides a judgment — they cannot be. So an override moved the certainty
  cell and the "Due to …" sentence while the footnote under them went on
  reciting the automatic reasoning, reading as the justification for a rating
  it had not produced. It was reported against publication bias and was never
  specific to it. `.domain_fact_note()` now leads with the override — *"Rated
  serious by the reviewer, not by the algorithm: `<rationale>`. The automatic
  assessment recorded: `<facts>`."* — for every domain, in `sof_table()`,
  `grade_table()` and the BMJ layout alike. Two consequences worth knowing:
  the signal is the `"Manual override (…)"` head that `make_domain_row()`
  writes and **not** `auto == FALSE`, which also marks a reviewer-supplied
  *input* the flowchart then acted on; and **Indirectness**, which emits no
  facts at all, gets a footnote for the first time when it is rated down by
  hand.

* **The publication-bias flowchart draws every box with a solid outline, and
  two of them say what kind of box they are.** The registry-coverage node was
  drawn dashed to mark it as a pmatools input that is not in Core GRADE 4
  Fig 5. On a chart whose whole job is to show which boxes an analysis went
  through, a dash reads as "provisional" or "not reached yet" instead. That box
  now says *"A pmatools input; Figure 5 has no such node."* on a third line, and
  the study-count box — computed from the analysis, never put to the reviewer —
  says *"Computed from the analysis, never asked."* on its own. The
  `.pma-fc-pmatools` class and its `stroke-dasharray` rule are deleted from
  `data-raw/build_figures.R`, along with `fc_box()`'s now-unused `extra_class`
  argument. **No node or edge id changed**, so no `flow_path` fact moved and
  nothing downstream needs updating; the SVG grew from 592 to 626 units and
  every coordinate below the registry box shifted down.

* **The app's publication-bias chart lights the study-count node and the edge
  out of it.** Following from the two-answer question above, a `"no"` now walks
  on to the k gate instead of ending the wizard, and
  `step3_pubias_flow_ids()` lights `pma-pubias-node-q2` together with
  `pma-pubias-edge-q2-yes` or `-q2-no`. That node is the one the reviewer is
  never asked about, so the edge is the only thing that says which branch the
  study count chose for them. `assess_pubias()`'s own `flow_path` already
  recorded both.

* **A forest plot's title moves out of the column-header row onto its own line
  above it.** `plot_forest(title =)` used to reach `meta::forest()` as `smlab`,
  which `{meta}` draws inside the header row, centred over the forest column. A
  title wider than that column overran its neighbours and rendered as
  `EvenDepression response (stratified by Risk of Bias)GR (95% CI)` — reported
  on the risk-of-bias stratified plot, where the outcome name is already a
  sentence before the plot appends its suffix, and reproducible from any long
  `forest_display$title`. The title is now word-wrapped to the device width and
  drawn above the headers, anchored to the top of the block `meta::forest()`
  reports, so it stays with the plot on any canvas. `plot_forest_rob()` and
  `plot_forest_indirectness()` inherit the fix; no suffix was shortened, and
  titles that already fitted are unmoved apart from sitting one line higher.

* **Every reference is written the same way, and none of them is a link.** The
  house style is now first author, `et al.`, journal abbreviation, year —
  `Furukawa Y, et al. J Affect Disord. 2024` — with no volume, no pages, no DOI
  and no hyperlink. It applies to everything either artifact renders: the
  flextable footnotes on the Evidence Profile, both Summary of Findings
  layouts, both `grade_table()` layouts and the Indirectness table; the `.docx`
  header paragraphs of `grade_report()` and `export_bundle()`; the caveat
  strings that reach `notes`; and, in the app, the reference line on all five
  Step 3 domain tabs, the Step 1 sample-dataset line, the Step 2 rare-events
  references, the RoB-ME notes and the Step 4 "How to cite" card. The six BMJ
  2025 Core GRADE papers are all Guyatt, all BMJ, all 2025, so the bare form
  collapses them into one indistinguishable string; a specific paper carries
  its series number as a prefix instead — `Core GRADE 4. Guyatt G, et al. BMJ.
  2025`. The phrase "BMJ 2025 Core GRADE series (Guyatt et al.)" existed as
  eight literals across seven files with four different lead-ins ("Reference:",
  "Based on the", "Assessment based on", "rated with the"); it is now one
  internal constant, `.PMA_CORE_GRADE_FOOTNOTE` in `R/utils.R`. Nothing about
  what any of these documents *says* changed, only how the citation in it is
  set. Short parentheticals that point at a figure — "(Core GRADE 4 Fig 2)" —
  are pointers rather than citations and are untouched. In the app,
  `pma_reference()` loses its `doi` argument, `EDU_COPY$domains$*$ref_text` and
  `$doi` collapse to a single `$ref`, and the unused `EDU_COPY$pmid_url()` is
  deleted; a regex test over every `$ref` now pins the format. See SPEC.md
  §"Citation style" and `shiny/SPEC.md` §3.4.11.

* **Every table is set in one font, and the app's tables are set in the app's
  font.** Two mismatches, one of them a live bug. (1) `add_footer_lines()`
  creates its rows *after* `font(part = "all")` has run, and a row added later
  does not inherit the table's family — it takes flextable's own default. So
  every footnote pmatools has ever rendered came out in Helvetica under an
  Arial body, in the Evidence Profile, both Summary of Findings layouts, both
  `grade_table()` layouts and the Indirectness table. The family is now
  re-applied to the footer once the notes are in place, by the shared
  `.style_table_footer()`, so it cannot drift from the body again whatever
  order the calls come in; the domain-detail table in `grade_report()`, which
  named no family at all, is set with the rest. The family itself is one
  internal constant. (2) The exported .docx keeps **Arial** — a word processor
  resolves a named face, and changing it would change every document pmatools
  has produced — but the app's *on-screen* copy of the same table now inherits
  the page's `--font-sans` through a CSS rule on flextable's `.tabwid`
  wrapper, so a Summary of Findings preview no longer sits in the page like a
  quotation from another document. Sizes, colours, borders and column widths
  are untouched in both media. Also in the app: the Core GRADE 6 "Not
  implemented in this table" statement was printed twice under every Summary of
  Findings — once as page text and once in the table footer, in two different
  fonts — and only the footer copy is kept, since that is the one that travels
  into the export. `--muted-foreground` is darkened from 47% to 40% lightness
  (4.72:1 to 6.08:1 on white); nearly everything it colours is set below
  0.875rem. See `SPEC.md` §4.6 and `shiny/SPEC.md` §4.1.

* **The Shiny app's Steps 1 and 2 stop lecturing and start fitting on a
  phone.** Three changes, all user-visible, none breaking. (1) Every step used
  to open with a paragraph describing the step, and Step 1 with a further note
  that pooling is only a small part of a systematic review — reprinted verbatim
  in Step 4's "How to cite" card. The paragraphs are deleted and the note is
  now a modal shown **once per session**, guarded by a session-scoped
  `reactiveVal` rather than `localStorage`, so a returning reviewer sees it
  again but a reviewer changing step does not. (2) Step 2's sidebar is four
  `bslib` accordion panels — Outcome, Data mapping, Model details, Subgroup —
  with only what needs an answer open, and the *Run analysis* button and
  *Auto-rerun* checkbox in a bar stuck to the bottom of the card instead of
  below a column of controls taller than the viewport. Every input id is
  unchanged. A blank required column select opens the panel hiding it, using
  the existing required-field message rather than a second mechanism. (3) Step
  2's two columns can now shrink: at a 375px viewport the document no longer
  scrolls sideways. Also: the right pane says "Press **Run analysis** to pool
  the studies" before the first run instead of showing three empty tabs, and
  the running pmatools version moved from inside Step 2's "Text results" tab to
  the page footer. See `shiny/SPEC.md` §3.1.1, §3.2.2, §3.3.1 and §3.3.3.

* **`inconsistency_subgroup_explained` now works on the automated path**, which
  is where the domain notes had been telling reviewers to use it all along.
  When `inconsistency_ci_diff` is `NULL` the automated zone tally runs, and its
  opposite-sides branch has always written "Supply
  `inconsistency_subgroup_explained = 'yes'` to override" — advice that was a
  no-op: answering it switched the domain onto the manual flowchart, which then
  aborted unless `inconsistency_threshold_side` was supplied too, and that is
  the very thing the automated tally had just derived. `.auto_inconsistency()`
  now takes the argument. On the opposite-sides branch `"yes"` returns `"no"`
  (do not rate down; present the subgroups separately) with
  Core GRADE 3's ICEMAN credibility caveat attached, `"no"` returns
  `"some_concerns"` saying so, and leaving it unanswered is unchanged. On the
  other two automated branches Core GRADE 3 never reaches Step 3, so an answer
  there changes nothing. The value is validated on both paths. Callers that do
  not pass it see no change at all. See SPEC.md §5.2.

* The default `style` of the single-outcome bundle changed from GRADEpro to
  `"bmj"`, matching `export_bundle.pmatools_set()`, which has defaulted to the
  BMJ layout since v0.5.0. One rule now holds for both: a bundle ships the
  Core GRADE layout unless asked otherwise. `sof_table()` and `grade_table()`
  are unchanged and still default to `"gradepro"`, so only the exported
  `sof_table.docx` (and the appendix's embedded table) moves. Pass
  `style = "gradepro"` to `export_bundle()` to keep the old layout.

* **Imprecision now knows which way the outcome runs.** `grade_meta()` forwards
  `small_values` to `assess_imprecision()` as well as to `assess_rob()`, and the
  binary OIS alternative rate follows it: Core GRADE 2's "modest relative risk
  reduction" is written for an undesirable event, so an outcome whose events are
  the desirable thing (`small_values = "undesirable"` — response, remission) is
  now powered against `ois_p0 * (1 + ois_rrr)` rather than
  `ois_p0 * (1 - ois_rrr)`. On the bundled
  CBT-I example that moves the OIS target rate from 125 to 187 per 1,000, which
  changes the OIS and can change the Fig 4 verdict. `ois_p1` is clamped into
  (0, 1) and the note says so if it clamps. **Callers that do not pass
  `small_values` are unaffected**: with `small_values = NULL` the reduction is
  used exactly as before. New fact key `ois_target_rate`; see SPEC.md §5.5.
* Continuous outcomes get an OIS. `ois_sd` now falls back to
  `compute_pooled_sd(meta_obj)` when the caller supplies none, instead of
  leaving `.calc_ois()` without a standard deviation. Previously every
  continuous outcome that reached Fig 4's large-effect path found no OIS and
  landed on "do not rate down" with no explanation. New fact key
  `ois_sd_source`; where the OIS is still unavailable, the Fig 4 path string
  now names the input that was missing.
* Shiny app: the **overall Indirectness rating ships preselected** to *Not
  serious*, alongside the four PICO radios that already did. Blank used to be
  how a reviewer accepted the worst case of those four, which meant the answer
  almost every reviewer gives was the one answer the screen refused to show.
  The blank was also doing a second, invisible job — it was the rationale gate,
  because "nothing selected" was a reliable proxy for "no override intended".
  That proxy is gone with it, so the gate now compares the rating against the
  fold itself and asks for a written reason only where the two genuinely
  differ. A note under the radio says which of the two is rating the domain,
  including the case preselection creates: a reviewer who downgrades one PICO
  element and leaves the overall rating alone is rated on the fold, not on the
  default, until they move the radio or explain it. **The certainty rating is
  unchanged** on the bundled CBT-I sample, and the export gate is untouched —
  a domain is confirmed by its checkbox and by nothing else, which is exactly
  why a preselected widget cannot open it.

* **The risk-of-bias figure follows Core GRADE 4 Fig 2's shape, and the
  five direction-of-bias rules are no longer drawn as leaves.** Below "check
  the direction of bias" the source has exactly two boxes and two leaves: risk
  of bias may be responsible for the apparent effect, or for the apparent lack
  of one, so rate down; there is an apparent effect and bias would have
  decreased it, or there is no apparent effect and bias would have increased
  it, so do not rate down. `inst/figures/rob.svg` now draws that structure,
  with the five rules above it as the mechanism deciding which box is reached —
  rules 1 and 2 the do-not-rate-down box, rules 3, 4, 5 and the unassessable
  case the rate-down box, the correspondence `R/domain_rob.R` has always
  documented. Enumerating the rules as six leaves, which the figure did up to
  0.5.1, erased the source's shape and left the reader without the two
  sentences that say what the branch means. Each rule box now states its
  condition only; the verdict, and its depth, live on the leaf.

  **No judgment, rule or threshold changed** — this is the drawing, the node
  vocabulary and the routes. What a consumer of `flow_path` sees:

  | id | change |
  |---|---|
  | `pma-rob-leaf-rule1`…`rule5`, `rulena` | unchanged, and still emitted; they are now the intermediate layer rather than leaves |
  | `pma-rob-node-bias-responsible`, `pma-rob-edge-rules-responsible`, `pma-rob-edge-responsible-ratedown`, `pma-rob-leaf-ratedown` | new; appended to a dominated route that rates down |
  | `pma-rob-node-bias-conservative`, `pma-rob-edge-rules-conservative`, `pma-rob-edge-conservative-noratedown`, `pma-rob-leaf-noratedown` | new; appended to a dominated route that does not |
  | `pma-rob-edge-magnitude-notassessable` | new; the route for a comparison that could not be made |
  | `pma-rob-edge-appreciable-no` | **deleted**, and never emitted again |

  A dominated route therefore names both the rule that fired and the leaf it
  reached, which is more than Fig 2 itself records. Rule 5's second level is
  annotated on the single rate-down leaf rather than split off into a leaf of
  its own: the source has two leaves, and splitting one to carry pmatools' −2
  would move the drawing away from the source in the act of moving it closer.
  `.ROB_TWO_LEVEL_NOTE` remains the full statement, in the notes a reader acts
  on.

  **The deleted edge was unreachable, and one of the two paths on it was
  mislabelled.** "Is there appreciable evidence from the low risk of bias
  studies?" can only be answered yes below the dominance gate: not dominating
  leaves the low-risk studies more than 45% of the weight at the default gate
  and more than 35% at the strictest gate Core GRADE 4 discusses, at or above
  the "35 to 45%" the same paragraph calls appreciable. Both paths that used
  the edge now take the yes edge to the same green leaf. `n_high == 0` was the
  mislabelled one — evidence with no high-risk study is *entirely* low risk of
  bias, the strongest possible yes — and it reaches the leaf through
  `pma-rob-edge-magnitude-similar`, which is exact rather than convenient:
  with nothing to exclude the restricted estimate *is* the pooled estimate. The
  not-assessable path keeps a distinct id, because "the question could not be
  asked" and "the question was asked and the answer was similar" are not the
  same finding. Its domain note no longer opens "Low-RoB studies do not provide
  appreciable evidence", a claim the dominance arithmetic contradicts; the rest
  of the note, and the judgment, are unchanged.

  **The figure carries no footnote any more.** "pmatools' operationalisation,
  not a reproduction" was the only place *in the drawing* that said the five
  rules and the −2 are pmatools' own, and the closer the figure gets to the
  source the more that claim is needed — so it moved to the prose beside the
  figure, in `?grade_flowcharts`, rather than disappearing. The `<desc>` still
  carries it for a reader who meets the file alone. **The Shiny app's caption
  does not carry it yet** — `pma_algorithm_source()` names the source figure
  and the implementing function only — so an app reader currently meets the
  redrawn chart with no disclosure beside it; that caption is a follow-up in
  `shiny/`.
  `.ROB_DIRECTIONAL_NODE_NOTE` and `.ROB_TWO_LEVEL_NOTE` are untouched: they
  are in the exported judgment notes and were never what the footnote
  duplicated. See `SPEC.md` §5.1a.

* **The rare-event sensitivity suite now asks the primary's question
  one-sidedly too.** `.rare_crosses_threshold()` and the two
  `rare_suite_crossing*` helpers gain a trailing `worse_side` argument: `NULL`
  asks the two-sided question, `+1` / `−1` asks the one-sided question on that
  side, and the note's label then reads *"the chosen threshold on the worse
  side"*.

  The helper exists so that *"the sensitivity answer and the rated answer cannot
  come from two different rules"* — that is its own header, and `shiny/SPEC.md`
  §3.4.14 promises the same. It was hard-coded two-sided, and the moment
  `threshold_sides = "worse_only"` let the primary be asked a one-sided question,
  a suite still asked the two-sided one became exactly two different rules: it
  would report a disagreement the rating never had, or miss one it did, printed
  directly under the rating it contradicted. The Shiny app threads the side from
  the **rated object** through one derivation, never from the live control, and
  passes it at both call sites.

  **`worse_side = NULL` is identical to the old behaviour over a grid**, which
  `test-rare_step3.R` asserts, so an existing caller that does not pass it is
  unaffected. `.rated_threshold_for_imprecision()` is deliberately unchanged: it
  returns a magnitude, and `thr <= 0` is already its "the threshold is the null"
  sentinel.

* **Shiny app: the Configuration tab no longer prefills a threshold for the two
  margin questions, and switching into one clears the box.** A threshold of
  clinical importance belongs to the *outcome*, so `suggest_threshold()` offering
  one saves the reviewer a lookup; an equivalence or non-inferiority margin
  belongs to the *review's own protocol*, so offering one does not save a lookup
  — it answers the question. Neither margin box arrives with a value, and neither
  carries the source badge, because there is no source when there is no value and
  a badge reading *"source: pmatools convention"* over an empty box invites the
  reviewer to believe the app has an opinion about their protocol's margin. The
  Next gate blocks until a margin is entered, with wording that says where the
  number comes from rather than leaving the reviewer to wonder why nothing was
  offered. `suggest_threshold()` itself is unchanged and deliberately: teaching it
  the four questions would put them inside the package, and it has a second caller
  that must keep working.

  **Suppressing the prefill was not enough, which is why switching clears the
  box.** The seed runs when the analysis arrives, long before the radio is
  clicked, so a reviewer who starts on the default and then picks non-inferiority
  would have **inherited a number the app made up as their protocol margin** — in
  a box labelled *Non-inferiority threshold*, already ticked past by a
  confirmation given for a different configuration. So the switch clears both
  threshold values on the way in and re-offers a suggestion on the way out, and
  unticks the confirmation either way. The **control-group risk is carried
  across** the reseed rather than cleared with them: it is a property of the
  outcome's data, not of the question asked about it, and a reviewer who replaced
  the pooled value and justified the replacement in writing must not lose that to
  a click on a radio one section above it.

  Superiority is exempt from the gate entirely — it rates against the null, so it
  needs no threshold, and the Next stays open and the rating is still computed
  with the box empty. A threshold entered there is still read: when the pooled
  estimate sits very near the null, Core GRADE 2 Fig 2 switches the target to
  little or no difference and Imprecision is judged against it after all.

## Bug fixes

* **Shiny app: switching the clinical question left the threshold box showing
  the previous question's number.** Picking Equivalence or Non-inferiority on
  the Configuration tab cleared the threshold server-side and unticked the
  confirmation, exactly as intended — but the numeric input went on
  *displaying* the suggested value for the question before it. The reviewer
  was left looking at a filled box above a status line reading *"No
  non-inferiority threshold is set, so no certainty rating is computed"*,
  beside a disabled Next, with nothing on screen to say what the app wanted.

  **The rating was never affected.** The margin `grade_meta()` received was
  `NA`, not the stale suggestion, and the Next gate held — so the failure this
  guards against, a placeholder silently becoming somebody's protocol margin,
  did not happen. What was wrong was that the tab contradicted itself.

  The cause was a flush-order race, and the mistaken premise behind it is
  worth recording because two comments asserted it: that an observer created
  earlier in `step3_server()` than an output therefore runs before it. It does
  not — Shiny invalidates dependents in lexicographic order of context id, so
  `"1739" < "470"`. `output$threshold_panel` read the stored threshold under
  `isolate()`, won the race against the observer that was about to clear it,
  and nothing invalidated the render a second time. `threshold_seed_key` now
  records which analysis **and which question** the stored thresholds belong
  to, and the render refuses to display a value belonging to another, so the
  panel is correct whatever the flush order. A margin typed against the
  current question still survives an unrelated re-render.

  Found by driving the deployed app rather than by either suite: all 1802 app
  tests passed over it, because none of them drove a question change through
  the *rendered* panel — the pure helpers and the server state were both
  already right. `test-step3-question-panel.R` closes that gap, and its header
  is candid that `MockShinySession` settles observers too eagerly to lose the
  race the way production did, so the regression is pinned by putting the
  render in front of the seeder with an observer priority instead.


* **The Chinn footnote said "MID" where every other sentence in the same
  footer said "Threshold".** `SPEC.md` §4.5.1 settles the vocabulary: "MID"
  names an internal quantity, and "Threshold" is the word a reader sees. The
  Chinn/responder footnote had escaped it, and visibly so — it described Core
  GRADE 6's option 2 as computing "the proportion in each arm improving by
  more than the MID" two sentences after its own "Threshold definition:"
  clause, in the same footer, on the same table. It now says Threshold in both
  places.

  Only the footnote text changes; no number, judgment or column moves. Two
  occurrences of the word survive in the package, both in roxygen, and both
  are **verbatim quotations** from Core GRADE 6 and 7 (*"whether the MID for
  mortality is 2%, 1%, or less than 1%, the CI does not cross the MID
  threshold"*). Editing a quotation to satisfy a house style is misquoting the
  source, so those stay, and the guard that now enforces the rule excludes
  comments and roxygen for exactly that reason. That guard is a source scan in
  `test-plain_language.R` rather than a call to every builder: a string
  literal cannot be reached by a test that does not know which argument
  combination renders it, and a rule about a forbidden word has to fail where
  the word is typed.


* **Shiny app: "Auto-rerun on change" stopped meaning anything the moment Run
  analysis was pressed once.** `input$run_ma` is an actionButton counter — it
  only ever increases, and nothing in the app resets it — but the Step 2
  analysis reactive read it as `> 0L`, which latches `TRUE` at the first press
  and stays that way. From then on every change to the debounced input bundle
  re-ran the analysis whether or not the checkbox was ticked. That checkbox
  defaults to OFF on rare-event data for one reason: a re-run there is
  `run_rare_ma()`'s whole multi-method suite, which is minutes on the shared
  shinyapps.io tier. The reviewer got that cost back, silently, from their
  first click onwards — the leading suspect whenever Step 2 was reported as
  slow on sparse data. The press is now a one-shot request, spent by the run it
  asks for (`step2_run_request()`), so with auto-rerun off nothing re-runs
  until Run analysis is pressed again. A press blocked by a missing required
  field or by stale arm labels is held, not discarded, and served as soon as
  the blocker clears; the counter's reset on a Step 2 → 3 → 2 round trip is
  tracked too, so the next press is never swallowed. Behaviour with auto-rerun
  left ON — the common path — is unchanged, warning toasts included.
* **The Shiny app's Run analysis button did nothing at all.** On a fresh
  session the reviewer could load data, reach Step 2 with every required field
  already filled from the sample defaults, press Run analysis, and get no
  result, no message, no spinner and nothing in the log. `arm_assignment_ui` is
  the only source of `experimental_label` and `control_label`, and it lives
  inside the "Data mapping" accordion panel, which has been closed on build
  since the sidebar began asking one question at a time. Shiny suspends a
  hidden output, so the two selects were never created, `input$experimental_
  label` stayed `NULL`, and the analysis reactive hit the one exit in it that
  returned `NULL` without saying anything. Opening the panel by hand was the
  only way through, and nothing on screen suggested it. The output now renders
  regardless of visibility, and that exit reports unset or duplicated arms
  instead of returning in silence.
* Imprecision's large-effect note called every ratio-scale effect a "relative
  risk reduction", so a pooled odds ratio of 2.33 — an increase — was reported
  as "relative risk reduction 57%". The magnitude was right (the statistic is
  symmetric) but the wording was direction-blind; an effect above the null is
  now labelled a relative risk increase, given as the equivalent reduction with
  the arms exchanged.
* Three places still stated that risk-of-bias rule 5 (the pooled estimate's
  zone flipping across the null) rates down **two** levels. It has been capped
  at one level since v0.5.0, which `.assess_bias_direction()` implements and
  `.ROB_CAP_NOTE` explains. SPEC.md §5.1's rule table, the duplicated table in
  the `R/domain_rob.R` block comment, and the Shiny app's own "How is this
  judged?" copy are corrected.
* Shiny app: an analysis could be withdrawn silently and never come back.
  Editing a per-study risk-of-bias or indirectness cell in Step 3 re-ran Step
  1's commit observer, which nulled `state$ma` and `state$grade`
  unconditionally; nothing restored them, because `observeEvent(ma())` returns
  early on `NULL` and a Step 3 → Step 2 → Step 3 round trip resets the "Run
  analysis" button to 0. The commit now nulls them only when the dataset
  signature actually changes — a risk-of-bias relabel is a property of the
  studies, not of the outcome. Alongside it: clearing a required Step 2 field
  now records what is missing, so the Final certainty tab, the SoF preview, the
  incomplete banner and the outcome-name echo say *which* field instead of
  printing "Run analysis and configure domains." (or a bare `"..."`) at a
  reviewer who had run one; the outcome type is sticky across step changes
  rather than silently reverting to Binary, which used to send a continuous
  analysis into the binary OIS branch; and the five domain panels no longer
  keep a stale evaluation painted while a later tab is on screen.
* Two internal helpers were both named `.total_n()`, one in
  `R/domain_imprecision.R` and one in `R/sof_table.R`. Because R collates
  `R/*.R` alphabetically, the `sof_table.R` definition silently won
  package-wide and the imprecision one never ran. The two differ on single-arm
  meta-analyses: the display version falls back to `meta_obj$n` (the total a
  `metaprop()` or `metamean()` records), whereas the imprecision version
  deliberately returns `NA` there. `assess_imprecision()` was therefore
  applying Core GRADE 2 Fig 4's "total N >= 800 (400 per group)" rule of thumb
  to single-arm meta-analyses, where no per-group total exists at all. The
  imprecision helper is now called `.total_n_strict()`, so each call site gets
  the semantics it needs. In the affected cases the certainty *judgment* is
  unchanged — those analyses now fall through to the "OIS could not be
  computed -> do not rate down" branch, which is also `"no"` — but the
  imprecision **note text** changes, since it no longer reports a rule of thumb
  that was never applicable. The Summary of Findings and evidence profile
  N columns are untouched and still show the real N for single-arm analyses.
* `export_bundle()` read its `grade_args` and `ma_args` specifications with
  `$`, which partial-matches: a bundle carrying only an
  `inconsistency_ci_diff` spec had that spec answer for `inconsistency` as
  well, so the generated `analysis.R` issued a manual Inconsistency override
  the reviewer never made — and re-running the "reproducible" script could
  return a different certainty than the bundle it came in. Every one of the
  ~40 affected lookups (`rob`/`rob_rationale`, `imprecision`/
  `imprecision_rationale`, `threshold`/`threshold_scale`,
  `rating_target`/`rating_target_rationale`, `run_ma()`'s `method`/
  `method.tau`, and the rest) now uses exact `[[` indexing. `grade_args`
  names are additionally checked against `grade_meta()`'s formals at render
  time: an unknown name — a typo such as `inconsistancy`, or an argument
  belonging to another function — now aborts with the closest legal name
  rather than being silently dropped from the script.
* The single-outcome `analysis.R` template had no `threshold_baseline` slot,
  so a rating made with an absolute (ARD) threshold anchored to a
  reviewer-supplied baseline generated a script that re-derived the baseline
  from the pooled control-arm risk instead. On a meta-analysis whose pooled
  control risk is 0.33 and whose reviewer-set baseline was 0.12, the
  regenerated rating used a threshold on the internal scale of 0.22 where the
  bundle's was 0.41. The generated call now passes the resolved
  `threshold_baseline` the rating was actually made with. The multi-outcome
  template was never affected: it literalises `common`/`per_outcome`
  wholesale.
* Baseline (control-arm) risk: `event.c` and `n.c` were filtered with different
  predicates, so a study reporting a denominator but no event count — one that
  contributed a continuous outcome only, say — was dropped from the numerator
  while its controls stayed in the denominator. Two consequences, both silent.
  The crude pooled proportion was diluted by controls that could never
  contribute an event; and the two vectors reached `meta::metaprop()` at
  different lengths, so `baseline_risk = "metaprop"` errored, warned, and
  returned that same crude proportion in place of the random-effects estimate
  it advertises. On the bundled `cbti_depression` dataset the pooled baseline
  risk was reported as 173.8 per 1,000 where the metaprop estimate is 155.6 and
  the crude proportion is 175.5 — a gap wide enough to move the absolute-risk
  column of a Summary of Findings table. Both vectors now use one complete-case
  filter (`!is.na(event.c) & !is.na(n.c) & n.c > 0`), and a meta object with no
  complete control arm returns `NULL` rather than `NaN`. Analyses that left
  `baseline_risk` at its default and had at least one such study will see the
  absolute risks move.
* `suggest_threshold()` returned `NULL` for a risk-difference meta-analysis:
  its `switch` handled the internal scale name `"ARD"` but not `"RD"`, which is
  what `meta::metabin(sm = "RD")` actually reports (`"ARD"` is not a {meta}
  effect measure, so that branch was unreachable). `"RD"` now yields the
  absolute 0.05 suggestion, and `threshold_to_te_scale(threshold_scale =
  "auto")` resolves it to the `"ard"` scale instead of aborting. Note that
  `run_ma()` does not emit `sm = "RD"`; this affects meta objects built
  directly with {meta}, which the risk-difference paths in the SoF and
  Imprecision code already support.
* Risk of bias: the whole flowchart works in "estimable study" space (length
  `meta_obj$k`), but the refit on the low risk of bias subset and the
  study-level `rob_overrides` work in study-label space (length
  `meta_obj$studlab`). The two differ whenever {meta} drops a study from the
  pool — a trial with missing results, or a double-zero trial under
  `method = "Inverse"` — and both collaborators then refused to run: the
  Core GRADE 4 Fig 2 "use low risk of bias studies only" leaf came back with
  `rob_refit = FALSE` and a "does not align with the meta object" warning, and
  `rob_overrides` aborted with a study-label count that could never match. The
  two spaces are now mapped onto each other explicitly, so the refit happens
  and the overrides apply. `attr(<rob domain row>, "high_idx")` is
  consequently study-label aligned, which is also what `update.meta(subset = )`
  needs; when the alignment genuinely cannot be established (no study labels,
  or no rule that reproduces `k` rows) nothing is guessed and the previous
  skip-with-a-warning behaviour stands.
* `assess_rob()` now accepts a per-study `rob` vector of length `k` **or** of
  length `length(meta_obj$studlab)`; the second form lets a reviewer keep one
  row per study in the data even when {meta} could not pool them all, and it is
  what a `rob` column name in `meta_obj$data` yields. The length-mismatch error
  names both accepted lengths. A study {meta} could not pool never counts as
  high risk of bias unless the reviewer rated (or overrode) it as such.
* The multi-outcome bundle's `analysis.R` dropped the arm labels.
  `export_bundle()` passed `label_intervention` / `label_control` to
  `grade_table()` for `summary_of_findings.docx` but rendered no such arguments
  into the script, so a bundle from a review of CBT-I against placebo shipped a
  table headed "With placebo" / "With CBT-I" alongside a script that rebuilt
  every number of it under "With control" / "With intervention", with
  "Treatment" as the plain-language subject. The labels are now rendered onto
  the script's `grade_table()` call; ones left at their defaults are omitted, so
  a bundle that named no arms gets the script it always did.
* Shiny app: accepting the automated Egger test left the publication-bias
  flowchart looking unfinished. The chart above the wizard is lit from the live
  answers rather than from the rated `flow_path`, and "Accept the automated
  Egger test" carries an explicit sentinel value that matched neither `"yes"`
  nor `"no"`, so the lit trail stopped dead at the funnel-asymmetry node and no
  leaf ever lit — for the rest of the assessment. Egger's regression is now
  computed once and read by both the callout and the chart, which lights the
  leaf the p value chose. A test that could not run still stops the trail at
  the node, because that leaf genuinely is undecided. Nothing that reaches
  `grade_meta()` changes: the sentinel still means "let `assess_pubias()`
  decide". Alongside it, the same callout is now rendered inside the wizard
  question that asks about the p value, not only in the Funnel sub-tab two
  clicks away.
* Shiny app: the Indirectness worst-case fold ranked its levels against the
  `"no"` / `"some_concerns"` / `"serious"` vocabulary that 0.5.1 replaced. Every
  level the four PICO answers actually produce except `"serious"` missed that
  table, so a set of answers containing a *No* (very serious indirectness)
  folded to nothing and was reported as *not serious* when the app compared an
  overall rating against it.
* **Shiny app: a confirmation the reviewer has to tick now looks like one.**
  The Configuration tab has two confirmations that gate its Next button, and
  only one of them was boxed — `responder_p0_confirm` was a bare checkbox in a
  column of numeric inputs and notes, so reviewers could not tell a click was
  required of them. All seven Step 3 confirmations are now built by one shared
  helper and carry a `REQUIRED` mark and a lifted border until they are ticked,
  after which the box settles back to the muted treatment it always had.
  **No gate moved**: the same boxes gate the same buttons under the same
  conditions, and no judgment, note or export changes.
* **Shiny app: the block that must be answered is now the heaviest one on its
  tab.** The `REQUIRED` mark above did not settle the complaint it was meant
  to, because the ranking was the problem and not the wording: measured on the
  deployed app, the read-only threshold-equivalence summary sat on a solid
  ground behind a 4px left accent while the confirmation gating the same tab's
  Next carried a 1px translucent outline and a near-transparent wash — the
  heaviest block on the Configuration tab was the one with nothing to answer.
  A left accent on a filled ground now means "answer this" and nothing else
  wears it: the confirmation boxes take the wizard question's own weight and
  ground, and the two derived read-only blocks that borrowed it — the
  threshold-equivalence summary and the Imprecision tab's absolute-scale
  reading of the relative risk reduction — become body copy under the input
  they are derived from, distinguished by position rather than by decoration.
  Presentation only: no gate, no id and nothing that blocks Next changes.
* Shiny app: the orientation modal expands the abbreviation before it uses it —
  "a systematic review and meta-analysis (SR&MA)". The sentence after it has
  always said `SR&MA`, which until now arrived undefined.

## Documentation and provenance

* **`cbti_depression` is real extracted data, not a synthetic dataset.** The
  documentation (`R/data.R`, `README.md`, `data-raw/cbti_depression.R`,
  `sample.R`) described the study names, sample sizes and event counts as
  synthetic values reproducing only the structure of the source review. They
  are the values the trials actually reported, as extracted for Furukawa Y,
  et al. J Affect Disord. 2024 (doi:10.1016/j.jad.2024.09.017). `Lopez2019`
  carries `d_r = NA` because that trial did not report the outcome, so the
  missing-results example the publication-bias / ROB-ME workflow uses is a
  real one rather than a constructed one. Wording only: the data files are
  unchanged.

# pmatools 0.5.0

0.5.0 rebuilds all five certainty domains on the BMJ 2025 Core GRADE flowcharts
(Core GRADE 2–5), adds the Core GRADE 2 entry gate and rating target, a
multi-outcome workflow, and the BMJ Summary of Findings layout with Core GRADE 6
plain language summaries. Several domains rate down **less** often than in
0.4.0; re-running an existing analysis can therefore change its certainty
rating without any change to the input data. Read the breaking changes first.

## Breaking changes

* Core GRADE 2 entry gate: `grade_meta()` gains `threshold_type`, which
  defaults to `"mid"` and makes a `threshold` (minimal important difference)
  mandatory. Calls without a MID now abort; the error quotes the value
  `suggest_threshold()` recommends for that effect measure. Use
  `threshold_type = "null"` to rate certainty in a true underlying effect, or
  `require_threshold = FALSE` to keep the previous MID-free behaviour.
* Imprecision now follows the Core GRADE 2 Fig 4 flowchart. The optimal
  information size is consulted only when the CI does **not** cross the chosen
  threshold and the effect is implausibly large; previously the
  "N <= 30% of OIS" rule forced a two-level rate-down regardless of where the
  CI sat. Analyses with a moderate effect, a CI clear of the threshold and a
  small sample size no longer rate down.
* Imprecision can reach two levels on the **null-threshold** path as well. Core
  GRADE 2 (p6): "The two considerations also apply to imprecision judgments
  when Core GRADE users choose the null as the threshold of interest ... The
  finding that the CI is consistent with both benefit and important harm
  motivates a plain language summary stating that the intervention 'may' result
  in a benefit, and rating down two levels for imprecision." The −1 / −0
  decision still turns on the null; only the two-level branch consults the MID,
  so without a MID the judgment stops at −1.
* The **binary** optimal information size is no longer parameterised from the
  MID. Core GRADE 2 reserves the MID for continuous outcomes and asks binary
  OIS for "a modest relative risk reduction, typically 20% or 25%": the new
  `ois_rrr` (default `0.20`) gives `ois_p1 = ois_p0 * (1 - ois_rrr)`. An
  explicit `ois_p1` still wins. The comparison is now in **participants**
  (`sum(n.e) + sum(n.c)`) rather than events, following the Fig 4 caption
  ("N=number of participants"); the implied event count is reported in the
  notes, and supplying `ois_events` explicitly keeps the event-based
  comparison. Continuous outcomes are unchanged and still use the MID
  (`ois_delta`).
* Risk of bias now follows the Core GRADE 4 Fig 2 flowchart literally, and the
  **weight-share dominance gate is reinstated**. `rob_dominant_threshold` was
  deprecated in v0.3.1 ("accepted but ignored") on the reasoning that the
  zone-and-magnitude comparison subsumed it; **that decision is retracted**,
  because the gate is the first decision node of Fig 2 and the two branches
  below it are not interchangeable. The direction-of-bias check now runs only
  when high-RoB studies carry at least `rob_dominant_threshold` of the
  inverse-variance weight. The default is **0.55**, compared with `>=` — the
  conservative of the two candidates in the Fig 2 footnote (">65% weight or
  >=55% weight=possibly dominating"); pass `0.65` for the stricter reading.
  The non-dominated branch of the figure **never rates the domain down**; it
  decides which studies the analysis should use. Risk of bias therefore rates
  down noticeably less often than in v0.3.1–v0.4.0, and a body of evidence in
  which a minority of the weight is at high risk of bias can no longer be
  downgraded for it.
* On that non-dominated branch, "substantially different magnitudes of effect"
  is judged on **magnitude alone**. Core GRADE 4 (p6) words the node
  symmetrically, so the `small_values` direction gate is not applied there; it
  stays on the dominated branch, whose node is explicitly "Check direction of
  bias". A body of evidence whose low-risk-of-bias studies show the *larger*
  effect no longer reads as "no substantial difference".
* When the flowchart reaches "use low risk of bias studies only", the
  meta-analysis is **refitted on the low-RoB subset** by default
  (`rob_refit = TRUE`). Every downstream domain, the rating target, the
  baseline risk and the SoF table then use the restricted estimate, so pooled
  numbers can change without any change to the input data. The refit is
  announced with a message, recorded in the Risk-of-bias notes, shown by
  `print()`, and footnoted in `sof_table()`. Set `rob_refit = FALSE` to keep
  the full analysis and receive the recommendation only.
* **Automated risk-of-bias judgments now cap at one level.** The sign-flip rule
  and the all-studies-high-RoB case used to return `"serious"` (−2). Core
  GRADE 4 describes no automatic two-level risk-of-bias downgrade — every leaf
  of Fig 2 reads "rate down" / "do not rate down", and the paper's only "two
  levels" is about rating *up* observational evidence. −2 stays reachable
  through the scalar override `rob = "serious"` with `rob_rationale`.
* **Inconsistency: the automated Step 1 cut-off moves from `I² > 25%` to
  `I² > 30%`** — the only number Core GRADE 3 puts on paper ("one will seldom
  see serious inconsistency with I2 values <30%"). 25% had no source. Analyses
  with 25% < I² ≤ 30% now stop at Step 1 and are not rated down.
* Inconsistency now evaluates point estimates against the **chosen threshold**
  rather than the raw MID. Core GRADE 3 Fig 2 node 2 reads "Evaluate point
  estimates of studies in relation to chosen threshold", and that is the value
  the rating target resolved for Imprecision: ±MID for an important-effect or
  little-to-no-difference target, the null for a non-null-effect target.
  Previously the two domains could judge the same analysis against different
  boundaries, which Core GRADE 3 Fig 4 shows can reverse the verdict.
* **Automated inconsistency judgments now cap at one level.** Opposite-sided
  point estimates with no credible subgroup explanation used to return
  `"serious"` (−2). Core GRADE 3: "we have found compelling reason to rate down
  twice for inconsistency sufficiently unusual that it need not concern users
  of Core GRADE." −2 requires `inconsistency = "serious"` with
  `inconsistency_rationale`.
* **Publication bias: the `p < 0.01 → "serious" (−2)` tier is removed.** Core
  GRADE 4 Fig 5 never rates down two levels for publication bias, and its
  asymmetry node is qualitative ("strongly suggests publication bias") with no
  significance threshold attached. The surviving `p < 0.05` cut-off is labelled
  a pmatools operational convention in the domain notes.
* `pubias_registry_complete` is now consumed **after** the "most or all studies
  small and industry sponsored" question, not as an entry-level rule-out. Fig 5
  has no such node; evaluating the flag first let a body of small
  industry-sponsored trials escape the Q1 downgrade on the user's assertion
  alone. The note states that the rule-out is that assertion, not a figure node.
* **Indirectness: per-study vectors and column names are aggregated by weight
  share, not worst case.** A single indirect study out of twenty used to rate
  the whole body of evidence down, which is the opposite of Core GRADE 5's
  framing ("all or almost all evidence comes from younger people"). The share
  of weight rated `"serious"` is tested first, then the share rated
  `"some_concerns"` or `"serious"`, each against the new
  `indirectness_dominant_threshold` (default `0.55`, matching
  `rob_dominant_threshold`). Core GRADE 5 gives **no** numeric threshold, so
  this one is a pmatools convention and every aggregated note says so. Weights
  come from the inverse-variance study weights, with a count-share fallback.
  The `indirectness_subdomains` table keeps its worst-case fold — subdomains
  are facets of one judgment, not units of evidence.
* `suggest_threshold()` gains a **`source`** field (`"core_grade_6"` or
  `"package_convention"`), and for binary outcomes the **absolute** candidate
  (ARD 0.05) is now the first candidate, with the ratio value moved to
  `$threshold_ratio`. The Core GRADE series contains no ratio-scale MID, and
  every binary MID it discusses is on the absolute scale. SMD 0.20 is the only
  default with a source, and Core GRADE 6 hedges it. The entry-gate error
  message says all of this. `threshold_scale = "auto"` in `grade_meta()` is
  unaffected.
* `export_bundle()` is now an S3 generic, so its **first argument is named
  `x`** rather than `ma`. Positional calls (`export_bundle(m, g, ...)`) are
  unaffected. Legacy named calls (`export_bundle(ma = m, grade = g, ...)`)
  still work but emit a deprecation warning once per session and will be
  removed in a future release; pass the object positionally or as `x =`.
* `grade_args$origin` in `export_bundle()` must now be one of `"null"`,
  `"column"`, `"scalar"` or `"vector"`. Any other value aborts instead of
  silently rendering the argument as `NULL` in the reproducibility script.

## New features

* Multi-outcome workflow: `run_ma_multi()` splits long-format data on its
  `outcome` column and runs one `run_ma()` per outcome (`sm` and
  `outcome_type` may be single values or named by outcome, so binary and
  continuous outcomes can share one session); `grade_meta_multi()` runs one
  `grade_meta()` per outcome from a `common` argument list plus per-outcome
  overrides, and returns the new `pmatools_set`. `run_ma()` itself is
  unchanged and still refuses data holding more than one outcome.
  An outcome that fails is recorded as `NULL` with a warning so the rest of
  the batch completes — **except** for the Core GRADE 2 entry gate
  (`threshold_type = "mid"` without a MID), which now aborts with condition
  class `"pmatools_threshold_gate"` and is re-raised unchanged, so a batch run
  cannot become a way around the gate.
* New `pmatools_set` class with `print()` / `summary()` methods listing each
  outcome's certainty, rating target and analysis set (a low-risk-of-bias
  refit is called out per outcome, and a set mixing analysis sets says so).
  `reorder_outcomes()` and `set_primary()` set the order and grouping, which
  drive both the Summary of Findings row order and the numbering of the export
  sub-directories.
* `grade_table()` and `grade_report()` accept a `pmatools_set` directly, using
  its order and primary outcomes; the named-list API is unchanged.
  `grade_report()` gains `style` (`"gradepro"` / `"bmj"`). In the BMJ style,
  per-outcome `follow_up` / `unit` recorded by `grade_meta_multi()` are picked
  up automatically, and a table mixing effect measures keeps a generic Effect
  header with a footnote pointing at the per-cell measure names.
* `export_bundle()` is now an S3 generic. The single-outcome ZIP is unchanged
  (`export_bundle(ma, grade, ...)`, flat layout — see Breaking changes for the
  first argument's rename); passing a `pmatools_set`
  writes the multi-outcome layout instead: `summary_of_findings.docx`/`.csv`,
  `evidence_profile.docx`, `analysis.R`, `data_long.csv` and `README.txt` at
  the top level, plus one `outcomes/NN_name/` directory per outcome (forest,
  RoB-stratified forest and funnel plots, results.txt, that outcome's data,
  its evidence profile, and `indirectness_table.docx` when subdomains were
  recorded; `forest_plot_full.*` only when the outcome was refitted on
  low-risk-of-bias studies). Directory names carry the set order as a numeric
  prefix; non-ASCII outcome names fall back to `outcome_NN`.
* The bundled `analysis.R` has a multi-outcome form that re-issues the
  `run_ma_multi()` / `grade_meta_multi()` / `reorder_outcomes()` /
  `set_primary()` calls with the arguments actually used, including every
  Phase A-C argument, and is syntax-checked before it is written.
* BMJ Core GRADE Summary of Findings layout: `sof_table()` and `grade_table()`
  gain `style = "bmj"` (the GRADEpro layout stays the default and is
  unchanged). The BMJ style presents outcome and follow-up, participants with
  the study design spelled out, the relative effect with its measure spelled
  out, a spanning "Absolute effects (95% CI)" block (control arm, intervention
  arm and a new **Difference** column, e.g. "88 fewer per 1000 (129 fewer to
  42 fewer)"), certainty with the domains that pulled it down, and a plain
  language summary. New arguments `follow_up` and `unit` supply the time frame
  and the unit of a continuous difference.
* Plain language summaries (**Core GRADE 6 Box 1**): the statements are chosen
  from the certainty level, `threshold_type`, `rating_target` and the
  **direction of the pooled point estimate**. Box 1 is the canonical source for
  summary of findings tables — it summarises the earlier Core GRADE 2 Table 1
  guidance and adds the guidance specific to the null and MID thresholds.
  Because Box 1's qualifiers name the direction of the effect on the outcome
  (`reduces` / `increases` / `has little to no effect`, e.g. "Treatment
  increases serious adverse events"), the statement reads correctly for harms;
  Core GRADE 2 Table 1's fixed "benefit" wording would have summarised an RR of
  2.42 for serious adverse events as "Treatment likely has an important
  benefit". Very low certainty uses the Core GRADE 6 Table 1 sentence, "We are
  very uncertain about the effect of X on Y". Box 1's qualifier list offers two
  adverbs per certainty level ("probably (likely)", "may (possibly)"); pmatools
  emits the **first word of each pair**, so a cell reads "Treatment probably
  results in an important increase in serious adverse events" and "Treatment
  may reduce mortality" rather than carrying the parenthesised alternative into
  the table. No summary of findings table in Core GRADE 6 prints both words
  either — Table 1 has "may decrease mortality", Table 3 has "possibly
  increases", and Box 1's own MID example has "probably has little to no
  important effect" — so the parenthesis reads as an editorial "either word
  will do". The single-adverb rendering is a pmatools choice, not a quotation,
  and is recorded as such: the verbatim Box 1 transcription is kept in the
  source of `R/plain_language.R`, and every frame is tagged with its provenance
  (quoted, composed, or quoted-minus-the-parenthesis). Box 1 leaves several
  cells without a worked example; those statements are composed by applying its
  qualifier list to the frame of the verbatim example in the same column.
  Objects created before the Core GRADE 2 entry gate (no `$rating_target`)
  simply omit the column, as do rows with no usable pooled estimate to take a
  direction from.
* Three helpers that were previously internal are now part of the public API,
  so a front end can depend on pmatools instead of reaching into it:
  `combine_arms()` merges the arms of a multi-arm trial into one row per study
  unit (Cochrane Handbook 6.5.2.10) — the step `ingest_data()` already applies,
  exported for callers assembling their own long data frame; `format_effect()`
  renders a pooled estimate as the exact string the SoF and evidence-profile
  tables print, back-transforming ratio measures and picking the same model the
  tables do; and `rob_strata()` normalises risk-of-bias labels onto the
  `"low"` / `"some"` / `"high"` / `"unknown"` strata, which is how a caller that
  edits or imports RoB judgments of its own can share pmatools' label
  vocabulary rather than keeping a second copy of it. `rob_strata()` warns and
  returns `"unknown"` for an unrecognised label instead of aborting, since it
  feeds plots. The internal `.combine_arms()` / `.format_effect()` /
  `.rob_plot_strata()` names still work as thin aliases.
* The Core GRADE 4 analysis-set note now travels with every output. In
  `grade_table()` the refitted outcome's row carries a numbered footnote
  marker, so a table mixing analysis sets says which rows were restricted; the
  `grade_report()` outcome sections state it too.
* `grade_meta()` gains `rob_some_concerns` (`"low"`, default, or `"high"`):
  which side of the binary low/high classification studies rated "some
  concerns" are folded into. It changes the high-RoB weight share and
  therefore the dominance gate.
* `grade_meta()` gains `rob_overrides` / `rob_override_rationale`, named
  character vectors keyed on `studlab`, for correcting a single study's
  risk-of-bias level without rebuilding the whole vector. Every override needs
  a rationale and is recorded in the domain notes; a key that matches no study
  label aborts rather than being silently ignored.
* `grade_meta()` returns `$meta_full` (the all-studies analysis),
  `$rob_analysis_set` (`"all"` / `"low_only"`) and `$rob_refit`. `$meta` is now
  the analysis every domain was assessed on, which is the refitted one when a
  refit happened.
* Rating target (Core GRADE 2 Fig 2): `grade_meta()` derives the target of the
  certainty rating from the pooled point estimate
  (`"important_effect"` / `"little_to_no_difference"` / `"non_null_effect"`)
  and exposes it as `$rating_target`, `$rating_target_note`,
  `$rating_target_auto` and `$threshold_type`; `print()` shows it. The target
  decides which threshold Imprecision evaluates the CI against. Supplying
  `rating_target` manually overrides the derivation and requires
  `rating_target_rationale`.
* Indirectness subdomains (Core GRADE 5): `grade_meta()` gains
  `indirectness_subdomains`, a Population / Intervention / Comparison /
  Outcome table judged on the 4-point scale `"yes"` / `"probably_yes"` /
  `"probably_no"` / `"no"` (aliases such as `"Probably No"` accepted).
  `yes`/`probably_yes` do not rate down, `probably_no` rates down 1 level and
  `no` rates down 2; the domain judgment defaults to the worst case across
  subdomains, and a scalar `indirectness` may still override it with
  `indirectness_rationale`. The normalised table is returned as
  `$indirectness_subdomains` (`domain_assessments` keeps its one-row-per-domain
  schema).
* New `indirectness_table()` renders those subdomain judgments as a flextable:
  target question, evidence found, a colour-graded 4-option judgment row with
  the recorded answer ticked, and a merged "Judgment across subdomains" row
  carrying the overall judgment. The layout is a pmatools implementation of
  Core GRADE 5's per-PICO reasoning, **not** a Core GRADE 5 publication format:
  no table of that shape appears in the article body, and the table footer and
  the documentation say so.
* Imprecision notes record which Fig 4 path produced the judgment, including
  the CI ratio rule for binary outcomes (relative risk CI ratio >= 3, odds
  ratio CI ratio >= 2.5) and the continuous 400-per-group (total N 800) rule
  of thumb.
* The reproducibility script in `export_bundle()` renders the new arguments,
  including the rationale for a manual target override, the risk-of-bias
  settings (`rob_some_concerns`, `rob_overrides`, `rob_override_rationale`,
  `rob_dominant_threshold`, `rob_refit`), and the full
  `indirectness_subdomains` table (with the scalar override only when it
  actually replaced the worst-case default).

## Bug fixes

* `results.txt` in an exported bundle headed its pooled estimate
  `[ Meta-analysis summary ]` even after a Core GRADE 4 Fig 2 low-risk-of-bias
  refit, so the block could report the all-studies analysis while the certainty
  assessment printed below it was computed on the low-RoB subset. The heading
  now names the analysis set (`- all studies (4 studies; NOT the analysis rated
  below)` / `- low risk of bias studies only (3 of 4 studies; rated below)`),
  and when the caller passes the all-studies object the rated analysis is
  printed as a second, separately headed block. Without a refit the heading is
  unchanged.
* `grade_meta()` decided whether a supplied `indirectness` was a manual
  override of the subdomain worst case with `missing()`, which is `FALSE`
  whenever the caller passes every argument — exactly what the Shiny app and
  any `do.call()` wrapper do. The formal now defaults to `NULL` and the check
  is `is.null()`. An explicit `"no"` is still an override, and the error says
  to omit the argument (or pass `NULL`) when that was not the intent.
* Imprecision: the OIS note read `<= 30%` while the decision used `< 30%`; the
  display now matches the Fig 4 node "N<30% of OIS".
* The bundled `sample.R` passed `outcome_favors =`, which stopped being a
  `grade_meta()` formal when it was renamed to `small_values`, so the worked
  example had not run for some time. It now also demonstrates the entry gate, a
  rating-target override, indirectness subdomains and `rob_some_concerns`.

## Documentation and provenance

A line-by-line comparison against the published Core GRADE 1–7 articles turned
up places where pmatools presented its own operational choices as if they came
from the source. The judgments those readings changed are listed under Breaking
changes above; the items below change wording only.

* The count-share fallbacks (Risk of bias and Indirectness), the 80% majority
  share (CINeMA) and 20% each-side share used by the inconsistency zone tally,
  the `p < 0.05` publication-bias cut-off, both dominance thresholds, and the
  extension of the CI-ratio cut-off of 3 to HR / IRR are now flagged as
  pmatools conventions in the domain notes.
* The inconsistency notes state that the I² gate is an automation surrogate for
  a Step 1 that Core GRADE 3 describes as visual ("Core GRADE relies on the
  visual inspection of forest plots"), and point at `plot_forest()` plus the
  manual flowchart inputs as the faithful route.
* `rob_some_concerns` no longer implies Core GRADE 4 defines the fold. The
  phrase "some concerns" does not occur in that article; it sets the binary
  boundary by counting high-risk items and explicitly declines to settle the
  count.
* `TE_low` in the risk-of-bias direction check is documented as **always a
  fixed-effect estimate**, even under a random-effects parent model.
* `chinn_smd_to_or()` and the SoF footnotes now state that Chinn's formula is
  **not** Core GRADE 6's option 2 (normal distribution, MID-based, per study
  before pooling), which is not implemented.
* Indirectness domain notes use the Core GRADE wording ("not serious" /
  "serious" / "very serious") instead of the risk-of-bias-derived "some
  concerns". The stored level names are unchanged.
* `?grade_meta` and the README gain an **internal-name vs Core GRADE wording
  table** (`"some_concerns"` = the source's "serious"; `"serious"` = its "very
  serious"), and the README documents what Core GRADE covers that pmatools
  does not: rating up non-randomised evidence for large effects and
  dose-response, "extremely serious" (−3), the cross-domain gestalt step, and
  four summary of findings features Core GRADE 6 asks for.
* The README indirectness section gains the guideline / health technology
  assessment distinction, the indirectness-vs-inconsistency test, the two
  search scenarios, and the surrogate-outcome basis for rating down two levels
  — all with the source's own wording.
* The inconsistency documentation points at ICEMAN for subgroup credibility and
  notes that pmatools is more permissive than Core GRADE 3, which asks for
  separate PICO questions once credibility is moderate or high.
* SPEC §5.2 rewritten to match the code (it still described a `≥ 0.75`
  cut-off and a `(n_above + n_trivial)/k` formula the code no longer uses).
* Imprecision: the unused `rating_target` / `threshold_type` arguments are
  documented as unused, and the notes now say that Fig 4's *second* two-level
  condition (the plain language description suggesting "may" rather than
  "likely") is not auto-assessed.

# pmatools 0.4.0

## Breaking changes

* Manual domain-judgment overrides now require a rationale. Supplying a
  scalar `rob`, `indirectness` other than `"no"`, `inconsistency`,
  `imprecision`, or `pubias_funnel_asymmetry` to `grade_meta()` without the
  matching `*_rationale` argument is an error. Rationales are recorded in the
  domain notes and surfaced in `sof_table()`, `grade_report()`, and
  `export_bundle()` outputs (Core GRADE transparency principle).
* Summary of Findings vocabulary aligned with GRADEpro: column headers are now
  "Risk with <control>" / "Risk with <intervention>" (was "Control rate" /
  "Exp. rate") and "Certainty of the evidence (Core GRADE series)". String
  matching against the old headers will break.

## New features

* Absolute-scale clinical decision Threshold: `threshold_scale = "ard"` plus
  the new `threshold_baseline` argument convert an absolute risk difference
  Threshold to the ratio scale at a specified (or pooled) baseline risk, for
  OR/RR/HR/RoM effect measures.
* Manual `imprecision` override: a scalar imprecision judgment now bypasses
  the automated CI-vs-Threshold/OIS assessment entirely (with mandatory
  `imprecision_rationale`).
* Risk-of-bias direction-gate transparency: when the sensitivity shift
  exceeds the inflation threshold but the direction gate (bias-favouring
  shift check) blocks the downgrade, the RoB domain notes now say so
  explicitly, including the direction reasoning, so readers do not conclude
  the threshold was ignored.
* Forest plots use dynamic bottom spacing, eliminating overlap between the
  heterogeneity/test text and the x-axis band, "favors" labels, and axis
  titles; trim-and-fill and Peto annotations now render on dedicated rows.

## Branding

* Package-wide rebranding: titles, table footnotes, report headings, and
  documentation now describe the implementation as following the BMJ 2025
  Core GRADE series (Guyatt et al.). pmatools implements the Core GRADE
  series, which summarizes GRADE guidance; it is not an official GRADE
  Working Group tool. Function and argument names are unchanged.

# pmatools 0.3.4 and earlier

See the git history (<https://github.com/ykfrkw/pmatools>) for changes in
0.3.4 and earlier releases.
