# test-domain-evidence.R - section 2 of the Step 3 domain page: the models in
# R/step3_evidence.R and R/step3_evidence_answers.R, and the tiles and
# pictures R/step3_evidence_ui.R paints from them. All pure. The template
# itself and the glossary are tested in test-domain-page.R.

library(testthat)

.facts <- function(...) {
  rows <- list(...)
  data.frame(key = names(rows),
             label = names(rows),
             value = vapply(rows, function(r) as.character(r[[1]]), ""),
             numeric = vapply(rows, function(r) {
               if (length(r) > 1L) as.numeric(r[[2]]) else NA_real_
             }, 0),
             stringsAsFactors = FALSE)
}
.tile <- function(model, label) {
  Filter(function(t) identical(t$label, label), model$tiles)[[1L]]
}

# ----- Section 2 models -------------------------------------------------------

test_that("the Risk of bias model reads shares and the cut-off off the facts", {
  f <- .facts(
    high_rob_studies = list("2 of 11 (18% by count, 13% by weight)", 2),
    high_rob_weight_share =
      list("13% (dominance threshold 55%; dominated: no)", 0.125),
    subgroup_test = list("Q = 0.22, df = 1, p = 0.640", 0.64))
  m <- step3_evidence_rob(f, analysis_set = "all")
  expect_identical(.tile(m, "High risk of bias studies")$value, "2 of 11")
  expect_identical(.tile(m, "Share of the weight")$value, "12%")
  expect_identical(.tile(m, "Share of the weight")$note, "dominance cut-off 55%")
  expect_identical(.tile(m, "Subgroup test, high vs low")$value, "p = 0.640")
  expect_identical(.tile(m, "Analysis set")$value, "All studies")
  expect_identical(m$visual$type, "weight_bar")
  expect_equal(m$visual$gate, 0.55)
  expect_false(m$visual$dominated)
})

test_that("Risk of bias shows the dash, with a reason, when nothing is recorded", {
  m <- step3_evidence_rob(.facts(high_rob_studies = list("0 of 5", 0)),
                          analysis_set = "low_only")
  share <- .tile(m, "Share of the weight")
  expect_identical(share$value, STEP3_EVIDENCE_DASH)
  expect_identical(share$note, "no high risk of bias studies")
  expect_identical(.tile(m, "Subgroup test, high vs low")$note,
                   "nothing to compare")
  expect_identical(.tile(m, "Analysis set")$value, "Low risk of bias only")
  expect_identical(m$visual$type, "none")
  expect_true(nzchar(m$visual$reason))
  expect_identical(step3_evidence_rob(NULL)$visual$type, "none")

  # "not computable" wins over the "count share" the same sentence names.
  m2 <- step3_evidence_rob(.facts(
    high_rob_studies = list("2 of 4", 2),
    high_rob_weight_share = list(paste0("not computable, and neither is a ",
                                        "count share"), NA)))
  expect_identical(.tile(m2, "Share of the weight")$note,
                   "weights could not be computed")
  expect_identical(m2$visual$type, "none")
})

test_that("the Inconsistency model reads the zone tally and the meta fields", {
  f <- .facts(i2 = list("62.0%", 62), tau2 = list("0.0400", 0.04),
              zone_counts = list(
                "9 above, 5 within, 3 below (threshold SMD 0.2, k = 17)", 17))
  meta <- list(sm = "SMD", k = 17L, lower.predict = -1.1, upper.predict = 0.2)
  m <- step3_evidence_incon(f, meta)
  expect_identical(.tile(m, "I\u00b2")$value, "62.0%")
  expect_identical(.tile(m, "Prediction interval")$value, "-1.10 to 0.20")
  expect_null(.tile(m, "I\u00b2")$note)
  expect_identical(m$visual$type, "zone_bar")
  expect_identical(unname(m$visual$counts), c(9L, 5L, 3L))
  # Ratio measures are shown back-transformed.
  m_rr <- step3_evidence_incon(f, list(sm = "RR", k = 3L,
                                       lower.predict = log(0.5),
                                       upper.predict = log(2)))
  expect_identical(.tile(m_rr, "Prediction interval")$value, "0.50 to 2.00")
})

test_that("Inconsistency without a zone tally says why instead of drawing", {
  m <- step3_evidence_incon(.facts(
    i2 = list("0.0%", 0),
    flow_path = list("pma-incon-node-step1 pma-incon-edge-step1-no")),
    list(sm = "RR", k = 2L))
  expect_identical(m$visual$type, "none")
  expect_match(m$visual$reason, "did not show important heterogeneity")
  # Only when that is the route: a missing tally otherwise says so plainly.
  other <- step3_evidence_incon(.facts(i2 = list("70.0%", 70)),
                                list(sm = "RR", k = 12L))
  expect_false(grepl("Not needed", other$visual$reason, fixed = TRUE))
  pi <- .tile(m, "Prediction interval")
  expect_identical(pi$value, STEP3_EVIDENCE_DASH)
  expect_true(nzchar(pi$note))
})

test_that("the Imprecision model puts the rated interval on a number line", {
  f <- .facts(confidence_interval = list("RR [0.69, 0.93]"),
              ois = list("not applied on this Fig 4 path; not specified"),
              ois_used = list("no"))
  g <- list(meta = list(sm = "RR", random = TRUE, TE.random = log(0.8)),
            threshold_internal = log(1.1), rating_target = "mid")
  m <- step3_evidence_impre(f, g)
  expect_identical(m$visual$type, "number_line")
  expect_equal(c(m$visual$lower, m$visual$upper), c(0.69, 0.93))
  expect_equal(m$visual$null, 1)
  expect_equal(m$visual$band, c(1 / 1.1, 1.1))
  expect_true(m$visual$log)
  expect_identical(.tile(m, "Threshold")$value, "0.91 and 1.10")
  expect_identical(.tile(m, "Participants vs OIS")$value, STEP3_EVIDENCE_DASH)
  expect_identical(.tile(m, "Participants vs OIS")$note,
                   "not computed on this route")

  f2 <- .facts(confidence_interval = list("SMD [-0.50, -0.10]"),
               ois = list("observed 820 / target 400 N = 205%"),
               ois_used = list("yes"))
  g2 <- list(meta = list(sm = "SMD", TE.random = -0.3),
             threshold_internal = 0.2)
  m2 <- step3_evidence_impre(f2, g2)
  expect_identical(.tile(m2, "Participants vs OIS")$value, "820 of 400")
  expect_null(.tile(m2, "Participants vs OIS")$note)
  expect_false(m2$visual$log)
  expect_identical(step3_evidence_impre(NULL, NULL)$visual$type, "none")

  # Large counts keep their separators (format() would give "3e+05").
  f3 <- .facts(confidence_interval = list("SMD [-0.50, -0.10]"),
               ois = list("observed 300000 / target 1200000 N = 25%"),
               ois_used = list("yes"))
  expect_identical(.tile(step3_evidence_impre(f3, g2),
                         "Participants vs OIS")$value, "300,000 of 1,200,000")

  # A ratio lower bound printed as 0.00 is drawn from the unrounded bound.
  f4 <- .facts(confidence_interval = list("OR [0.00, 3.20]"))
  g4 <- list(meta = list(sm = "OR", random = TRUE, TE.random = log(0.1),
                         lower.random = log(0.004)),
             threshold_internal = log(1.25))
  m4 <- step3_evidence_impre(f4, g4)
  expect_identical(m4$visual$type, "number_line")
  expect_equal(m4$visual$lower, 0.004)
})

test_that("the Indirectness model lists P, I, C and O with their leaves", {
  answers <- data.frame(subdomain = c("Population", "Intervention",
                                      "Comparison", "Outcome"),
                        judgment = c("no_difference", "dissimilar",
                                     "similar", "surrogate_far"),
                        stringsAsFactors = FALSE)
  m <- step3_evidence_indir(answers)
  rows <- m$visual$rows
  expect_identical(vapply(rows, `[[`, "", "letter"), c("P", "I", "C", "O"))
  expect_identical(vapply(rows, `[[`, "", "leaf"),
                   c("Do not rate down", "Rate down once", "Do not rate down",
                     "Rate down twice"))
  none <- step3_evidence_indir(NULL)
  expect_identical(none$visual$rows[[1]]$answer, "Not answered")
})

test_that("the Publication bias model shows k against 10 and the dashes", {
  meta <- list(sm = "OR", TE = log(c(0.5, 0.8, 1.1)), seTE = c(0.3, 0.2, 0.4),
               TE.random = log(0.8))
  m <- step3_evidence_pubias(k = 3, egger = list(feasible = FALSE),
                             meta = meta)
  expect_identical(.tile(m, "Studies (k)")$note,
                   "10 or more needed for a funnel test")
  expect_identical(.tile(m, "Egger's test")$value, STEP3_EVIDENCE_DASH)
  expect_identical(.tile(m, "Egger's test")$note,
                   "not computed: too few studies")
  expect_identical(.tile(m, "Unpublished studies documented")$note,
                   "not asked on this route")
  # Below k = 10 no funnel is drawn: the figure never asks its question.
  expect_identical(m$visual$type, "none")
  expect_match(m$visual$reason, "needs 10 or more studies (k = 3)",
               fixed = TRUE)

  m2 <- step3_evidence_pubias(k = 12, egger = list(feasible = TRUE, p = 0.0462),
                              unpublished = "no", meta = meta)
  # Three decimals: 0.046 must not print as "p = 0.05".
  expect_identical(.tile(m2, "Egger's test")$value, "p = 0.046")
  expect_identical(m2$visual$type, "funnel")
  expect_length(m2$visual$te, 3L)
  expect_identical(.ev_p(0.0004), "p < 0.001")
  expect_identical(.ev_p(0.003), "p = 0.003")
  expect_identical(.tile(m2, "Unpublished studies documented")$value, "No")
  expect_identical(step3_funnel_model(NULL)$type, "none")

  # Trim-and-fill names both numbers; with nothing imputed, a gap is the refit.
  tf0 <- list(TE = meta$TE, TE.random = log(0.78))
  m3 <- step3_evidence_pubias(k = 12, meta = meta, trimfill = tf0)
  expect_identical(.tile(m3, "Trim-and-fill")$value,
                   "0 added; pooled 0.80 → adjusted 0.78")
  expect_match(.tile(m3, "Trim-and-fill")$note, "refitting the model",
               fixed = TRUE)
  tf2 <- list(TE = c(meta$TE, 0.1, 0.2), TE.random = log(0.9))
  m4 <- step3_evidence_pubias(k = 12, meta = meta, trimfill = tf2)
  expect_match(.tile(m4, "Trim-and-fill")$value, "^2 added; pooled 0.80")
  expect_identical(.tile(m4, "Trim-and-fill")$note, "reference only")
})

test_that("the number line's axis covers the CI, the band and the null", {
  # The reviewed case: an OR interval wholly above a 0.71-1.40 band.
  v <- list(lower = 1.62, upper = 3.34, estimate = 2.33, null = 1,
            band = c(1 / 1.4, 1.4), log = TRUE)
  s <- step3_number_line_scale(v)
  for (val in c(v$lower, v$upper, v$null, v$band, v$estimate)) {
    expect_gte(val, s$domain[1])
    expect_lte(val, s$domain[2])
    px <- s$x(val)
    expect_gte(px, STEP3_NUMBER_LINE_PX[["left"]])
    expect_lte(px, STEP3_NUMBER_LINE_PX[["right"]])
  }
  expect_true(all(c(1.62, 3.34) %in% s$ticks))
  expect_true(1 %in% s$ticks)
  expect_false(is.unsorted(s$ticks))
  # Labels never sit closer than the minimum gap.
  expect_true(all(diff(s$x(s$ticks)) >= STEP3_NUMBER_LINE_MIN_TICK_GAP))
  html <- as.character(step3_evidence_visual_ui(c(list(type = "number_line",
                                                        sm = "OR"), v)))
  expect_match(html, ">3.34</text>", fixed = TRUE)
  # A linear measure crossing zero.
  lin <- step3_number_line_scale(list(lower = -0.5, upper = 0.1, null = 0,
                                      band = c(-0.2, 0.2), log = FALSE))
  expect_true(lin$domain[1] < -0.5 && lin$domain[2] > 0.2)
})

# ----- Section 2 pictures -------------------------------------------------------

test_that("every picture is labelled and paints no colour of its own", {
  models <- list(
    list(type = "weight_bar", share = 0.38, gate = 0.55, dominated = FALSE,
         basis = "weight"),
    list(type = "zone_bar", counts = c(above = 9L, within = 5L, below = 3L),
         has_band = TRUE),
    list(type = "number_line", lower = 0.69, upper = 0.93, estimate = 0.8,
         null = 1, band = c(1 / 1.1, 1.1), log = TRUE, sm = "RR"),
    list(type = "funnel", te = c(-0.2, 0.1), se = c(0.2, 0.3), pooled = 0,
         se_max = 0.3, log = FALSE))
  for (v in models) {
    html <- as.character(step3_evidence_visual_ui(v))
    expect_match(html, 'role="img"', fixed = TRUE, info = v$type)
    expect_match(html, "aria-label=", fixed = TRUE, info = v$type)
    expect_false(grepl("#[0-9a-fA-F]{3,6}\\b", html), info = v$type)
  }
  expect_match(as.character(step3_evidence_visual_ui(models[[1]])),
               "cut-off 55%", fixed = TRUE)
  none <- as.character(step3_evidence_visual_ui(list(type = "none",
                                                     reason = "Why not.")))
  expect_match(none, "Why not.", fixed = TRUE)
})

test_that("tiles carry the dash and the reason when a value is missing", {
  html <- as.character(step3_evidence_tiles_ui(
    list(list(label = "Egger's test", value = STEP3_EVIDENCE_DASH,
              note = "not computed: too few studies", available = FALSE)),
    "s"))
  expect_match(html, "pma-ev-na", fixed = TRUE)
  expect_match(html, "not computed: too few studies", fixed = TRUE)
})
