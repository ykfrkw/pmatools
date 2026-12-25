# test-statistics_audit.R - regression tests for the 0.13.0 statistics audit
#
# An independent recomputation of pmatools' numbers found cases where a table,
# a rating or an interval was wrong, almost always with no warning. Each test
# below states one of them on simulated data, with the expected value worked
# out from a published formula or by hand rather than copied from the package's
# own output.
#
# It reads the package namespace and {meta}; it produces nothing. The numbering
# in the test names is the numbering of the 0.13.0 entry in NEWS.md.
#
# A test belongs here when it pins a number the audit found wrong. A test of a
# feature belongs in that feature's own file.

bin <- function(ee, ne, ec, nc, sm = "RR", ...) {
  suppressWarnings(meta::metabin(
    ee, ne, ec, nc, sm = sm, studlab = paste0("s", seq_along(ee)), ...))
}

cont <- function(diff = -4, sd = 8, n = 100, sm = "MD", k = 4) {
  base <- c(14, 15, 13, 14, 16, 12)[seq_len(k)]
  meta::metacont(rep(n, k), base + diff, rep(sd, k),
                 rep(n, k), base, rep(sd, k),
                 sm = sm, studlab = letters[seq_len(k)])
}

rate <- function(m, ...) {
  args <- utils::modifyList(
    list(meta_obj = m, small_values = "undesirable",
         rob = rep("low", length(m$TE)),
         threshold_type = "null", pubias_unpublished = "no",
         outcome_name = "Outcome"),
    list(...))
  suppressMessages(suppressWarnings(do.call(grade_meta, args)))
}

judgment <- function(g, domain) {
  d <- g$domain_assessments
  d$judgment[d$domain == domain]
}

fact <- function(g, domain, key) {
  f <- domain_facts(g, domain)
  as.character(f$value[f$key == key])
}

table_text <- function(ft) {
  unlist(lapply(c("body", "footer", "header"), function(part) {
    vapply(ft[[part]]$content$data, function(x) {
      paste(x$txt[!is.na(x$txt)], collapse = "")
    }, character(1))
  }))
}

m_binary <- bin(c(20, 25, 30, 22, 28), rep(200, 5),
                c(30, 33, 41, 29, 40), rep(200, 5))

# ---- Core GRADE rules ------------------------------------------------------

test_that("1: the evidence profile starts a non-randomized body at Low", {
  g  <- rate(m_binary, study_design = "obs")
  ft <- evidence_profile(g)
  expect_identical(g$certainty, "Low")
  expect_match(paste(table_text(ft), collapse = " "), "Low")
  # The legend names every level, so read the row itself.
  row <- vapply(ft$body$content$data, function(x) {
    paste(x$txt[!is.na(x$txt)], collapse = "")
  }, character(1))
  expect_false(any(grepl("High", row)))
  expect_match(paste(table_text(ft), collapse = " "),
               "non-randomized studies", fixed = TRUE)
})

test_that("2: dominance is judged on the weights of the rated model", {
  # One large low-RoB trial, five small high-RoB ones. The high-RoB share is
  # 6% of a common-effect pool and most of a random-effects one.
  n  <- c(5000, 60, 60, 60, 60, 60)
  ee <- c(300, 8, 2, 9, 3, 10)
  ec <- c(400, 2, 9, 3, 10, 2)
  rob <- c("low", rep("high", 5))
  common <- bin(ee, n, ec, n, random = FALSE, common = TRUE)
  share  <- 100 * sum(common$w.common[-1]) / sum(common$w.common)
  expect_lt(share, 10)
  expect_match(fact(rate(common, rob = rob), "Risk of bias",
                    "high_rob_studies"),
               sprintf("%.0f%% by weight", share), fixed = TRUE)

  random <- bin(ee, n, ec, n, random = TRUE, common = FALSE)
  share  <- 100 * sum(random$w.random[-1]) / sum(random$w.random)
  expect_match(fact(rate(random, rob = rob), "Risk of bias",
                    "high_rob_studies"),
               sprintf("%.0f%% by weight", share), fixed = TRUE)
})

test_that("4: an absolute threshold is converted separately on each side", {
  rr <- threshold_to_te_scale(0.05, "ard", sm = "RR",
                              threshold_baseline = 0.06)
  expect_equal(exp(rr$threshold_bounds), c(0.01 / 0.06, 0.11 / 0.06))
  expect_equal(rr$threshold_internal, log(0.11 / 0.06))

  odds <- function(p) p / (1 - p)
  or <- threshold_to_te_scale(0.05, "ard", sm = "OR",
                              threshold_baseline = 0.18)
  expect_equal(exp(or$threshold_bounds),
               odds(c(0.13, 0.23)) / odds(0.18))

  none <- threshold_to_te_scale(0.05, "ard", sm = "RR",
                                threshold_baseline = 0.05)
  expect_equal(none$threshold_bounds[1], -Inf)
  expect_match(none$threshold_note, "no decrease can reach it", fixed = TRUE)

  # Other scales stay symmetric.
  expect_equal(threshold_to_te_scale(1.25, sm = "OR")$threshold_bounds,
               c(-1, 1) * log(1.25))
})

test_that("4: a reduction smaller than the absolute threshold is not important", {
  # RR 0.45 at a control risk of 6% is 33 fewer per 1,000, below a threshold
  # of 50. Against the mirrored bound (RR 0.55) it counted as important.
  m <- bin(rep(54, 4), rep(2000, 4), rep(120, 4), rep(2000, 4))
  g <- rate(m, threshold_type = "mid", threshold = 0.05,
            threshold_scale = "ard", small_values = "desirable")
  expect_equal(exp(.pooled_te(m)), 0.45, tolerance = 1e-6)
  expect_identical(g$rating_target, "little_to_no_difference")
  expect_identical(fact(g, "Imprecision", "threshold_zone"), "within")
  expect_equal(g$threshold_bounds, log(c(0.01, 0.11) / 0.06))

  # Study by study: RR 0.125, 0.45, 0.75 and 0.48. Only the first is beyond.
  mixed <- bin(c(15, 54, 90, 57), rep(2000, 4), rep(120, 4), rep(2000, 4))
  expect_match(
    fact(rate(mixed, threshold_type = "mid", threshold = 0.05,
              threshold_scale = "ard", small_values = "desirable"),
         "Inconsistency", "zone_counts"),
    "0 above, 3 within, 1 below", fixed = TRUE)

  # An increase of 60 per 1,000 is beyond it on the other side.
  up <- bin(rep(240, 4), rep(2000, 4), rep(120, 4), rep(2000, 4))
  expect_identical(
    rate(up, threshold_type = "mid", threshold = 0.05,
         threshold_scale = "ard")$rating_target, "important_effect")
})

test_that("4: every reader of the band asks for its own side", {
  band <- .threshold_band(log(1.83), c(log(0.17), log(1.83)))
  expect_identical(.rob_zone_of(log(0.45), band), "trivial")
  expect_identical(.rob_zone_of(log(0.10), band), "below")
  expect_identical(.rob_zone_of(log(1.90), band), "above")
  expect_false(.rare_crosses_threshold(log(0.45), log(0.65), band))
  expect_true(.rare_crosses_threshold(log(0.10), log(0.65), band))
  expect_equal(.threshold_line_positions(c(log(0.17), log(1.83)), TRUE),
               c(0.17, 1.83))
  expect_equal(.threshold_line_positions(c(-Inf, log(1.83)), TRUE), 1.83)
  expect_equal(.threshold_line_positions(0.2, FALSE), c(-0.2, 0.2))
  expect_length(.threshold_line_positions(NULL, TRUE), 0L)
})

test_that("5: the RoM information size uses the coefficient of variation", {
  # n = 2 * 2 * (z_a + z_b)^2 * CV^2 / log(T)^2 with CV 0.3 and T = 1.1.
  ratio <- 1.35
  m <- meta::metacont(rep(300, 4), c(100, 101, 99, 102) * ratio,
                      rep(30, 4) * ratio, rep(300, 4), c(100, 101, 99, 102),
                      rep(30, 4), sm = "ROM", studlab = letters[1:4])
  cv <- weighted.mean(30 / c(100, 101, 99, 102), rep(600, 4))
  expect_equal(.compute_log_scale_sd(m), cv)
  target <- 4 * (qnorm(0.975) + qnorm(0.8))^2 * cv^2 / log(1.1)^2
  ois <- fact(rate(m, threshold_type = "mid", threshold = 1.1,
                   threshold_scale = "ratio"), "Imprecision", "ois")
  shown <- as.numeric(sub(".*target ([0-9]+) .*", "\\1", ois))
  expect_equal(shown, target, tolerance = 0.01)
})

test_that("6: a mean difference is standardized before Chinn's conversion", {
  # MD -4 on an SD of 8 is SMD -0.5; OR = exp(0.5 * pi / sqrt(3)) = 2.48.
  g    <- rate(cont())
  text <- paste(table_text(sof_table(g, convert_smd_to_or = TRUE,
                                     baseline_risk = 0.3,
                                     chinn_invert = TRUE)), collapse = " ")
  expect_match(text, sprintf("%.2f", exp(0.5 * pi / sqrt(3))), fixed = TRUE)
  expect_match(text, "divided by the pooled within-group SD (8)", fixed = TRUE)

  no_sd <- meta::metagen(rep(-4, 4), rep(1, 4), sm = "MD",
                         studlab = letters[1:4])
  expect_error(sof_table(rate(no_sd), convert_smd_to_or = TRUE,
                         baseline_risk = 0.3),
               class = "pmatools_no_pooled_sd")
})

test_that("8: the outcome type follows the effect measure", {
  expect_identical(rate(cont(sm = "SMD"))$outcome_type, "absolute")
  expect_identical(rate(m_binary)$outcome_type, "relative")
  expect_warning(
    expect_identical(.resolve_grade_outcome_type("relative", cont()),
                     "absolute"),
    class = "pmatools_outcome_type_mismatch")
  expect_silent(.resolve_grade_outcome_type("absolute", cont()))
  expect_silent(.resolve_grade_outcome_type(c("relative", "absolute"), cont()))
})

# ---- Pooling ---------------------------------------------------------------

test_that("3: k counts the studies that are pooled, not the rows", {
  d <- data.frame(studlab = rep(paste0("s", 1:4), each = 2),
                  treat = rep(c("experimental", "control"), 4), n = 100,
                  event = c(0, 0, 0, 0, 10, 20, 12, 19))
  expect_warning(m <- run_ma(d, "binary"),
                 class = "pmatools_studies_not_pooled")
  expect_equal(m$k, 2)
  # Two studies: Hartung-Knapp has one degree of freedom, so it stays off.
  expect_identical(m$method.random.ci, "classic")
})

test_that("7 and 22: the rare-event suite fits and names what it says", {
  d <- data.frame(studlab = rep(paste0("s", 1:6), each = 2),
                  treat = rep(c("experimental", "control"), 6),
                  n = rep(c(200, 210), 6),
                  event = c(0, 3, 1, 4, 2, 5, 0, 0, 3, 1, 1, 2))
  r  <- suppressWarnings(run_rare_ma(d, effect_scale = "RR"))
  mh <- r$method_table[r$method_table$method_id == "MH_no_cc_RR", ]
  ee <- d$event[d$treat == "experimental"]
  ec <- d$event[d$treat == "control"]
  # Mantel-Haenszel risk ratio by hand.
  expect_equal(mh$estimate, sum(ee * 210 / 410) / sum(ec * 200 / 410))
  expect_identical(mh$model, "common")

  expect_error(suppressWarnings(run_rare_ma(d, primary_method = "TYPO")),
               "TYPO")
})

test_that("16: a study set aside with exclude = is not counted", {
  m <- bin(c(5, 6, 7, 50), rep(100, 4), c(10, 11, 12, 60), rep(100, 4),
           exclude = c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(.total_n(m), 600)
  expect_equal(.compute_control_risk(m, method = "simple"), 33 / 300)
  expect_equal(nrow(.reconstruct_long_from_ma(m)), 6L)
})

# ---- Data intake -----------------------------------------------------------

test_that("10 and 11: combining arms keeps n and flags a doubled control", {
  arms <- data.frame(studlab = "A",
                     treat = c("experimental", "experimental", "control"),
                     n = c(30, 70, 50), mean = c(5, 6, 7), sd = c(2, NA, 2))
  expect_warning(out <- combine_arms(arms),
                 class = "pmatools_incomplete_arm_rows")
  expect_equal(out$n[out$treat == "experimental"], 30)
  expect_equal(out$mean[out$treat == "experimental"], 5)

  shared <- data.frame(studlab = "A",
                       treat = rep(c("experimental", "control"), each = 2),
                       n = c(30, 28, 60, 60), event = c(12, 10, 15, 15))
  expect_warning(combine_arms(shared), class = "pmatools_identical_arm_rows")
})

test_that("12, 13 and 14: intake reads the columns and labels it was given", {
  wide <- data.frame(studlab = c("A", "B"), event_e = 1:2, n_e = c(10, 20),
                     event_c = 3:4, n_c = c(11, 21), n = c(21, 41))
  expect_warning(long <- ingest_data(wide, "wide"),
                 class = "pmatools_wide_column_clash")
  expect_equal(long$n, c(10, 20, 11, 21))

  pasted <- ingest_data(paste0(
    "studlab,treat,n,event\nO'Brien,experimental,10,1\nO'Brien,control,10,2\n",
    "D'Souza,experimental,20,1\nD'Souza,control,20,2"))
  expect_equal(nrow(pasted), 4L)
  expect_setequal(pasted$studlab, c("O'Brien", "D'Souza"))

  three <- data.frame(studlab = rep(c("A", "B"), each = 3),
                      treat = rep(c("experimental", "control", "placebo"), 2),
                      n = 50, event = c(5, 10, 20, 6, 11, 21))
  m <- suppressWarnings(run_ma(three, "binary", control_label = "placebo"))
  expect_equal(m$event.c, c(20, 21))
})

# ---- Publication bias ------------------------------------------------------

test_that("9: Egger's test runs on the pooled studies whatever the fit", {
  set.seed(1)
  k  <- 12
  n  <- round(seq(40, 400, length.out = k))
  ec <- rbinom(k, n, 0.3)
  ee <- pmax(1, rbinom(k, n, pmin(0.9, 0.3 * exp(-0.1 - 6 / sqrt(n)))))
  plain <- bin(ee, n, ec, n, "OR")
  # Egger's regression by hand.
  by_hand <- summary(lm(I(TE / seTE) ~ I(1 / seTE), data = plain))
  p_hand  <- by_hand$coefficients["(Intercept)", "Pr(>|t|)"]
  expect_equal(unname(.egger_test(plain)$p.value), p_hand)

  grouped <- bin(ee, n, ec, n, "OR", subgroup = rep(c("a", "b"), 6))
  expect_equal(unname(.egger_test(grouped)$p.value), p_hand)
  peto <- bin(replace(ee, 1, 0), n, ec, n, "OR", method = "Peto",
              random = FALSE, common = TRUE)
  expect_true(is.finite(.egger_test(peto)$p.value))
})

test_that("19: trim-and-fill across the null is not called a percentage", {
  toward_harm <- .pubias_trimfill_inflation(-0.1, 0.3, "desirable")
  expect_true(toward_harm$exaggerated)
  expect_true(is.na(toward_harm$ratio))
  line <- .pubias_trimfill_line(toward_harm, -0.1, 0.3)
  expect_match(line, "other side of the null", fixed = TRUE)
  expect_no_match(line, "%")
  # The same crossing in the other direction flatters nothing.
  expect_false(.pubias_trimfill_inflation(0.3, -0.1, "desirable")$exaggerated)
})

test_that("20: both tipping points of a spanning interval are judged", {
  r <- .pubias_missing_tipping(
    results_known = rep("Yes, assumed P > 0.05", 5), n_missing = rep(400, 5),
    te_obs = -0.1, se_pooled = 0.13, tau2 = 0.02,
    ci_lower = -0.355, ci_upper = 0.155, pi_lower = -0.56, pi_upper = 0.36,
    se_studies = rep(0.3, 8), n_studies = rep(60, 8), k = 8)
  # The nearer point (-0.15) is ruled out by the suspected direction; the
  # farther one (+0.23) is not, and lies inside the prediction interval.
  expect_identical(r$state, "amber")
  expect_gt(r$delta_star, 0)
})

# ---- Tables and bundles ----------------------------------------------------

test_that("17: no absolute risk is printed from a control risk of zero", {
  g <- rate(bin(c(2, 3, 1), rep(100, 3), c(0, 0, 0), rep(100, 3)))
  for (style in c("bmj", "gradepro")) {
    text <- paste(table_text(sof_table(g, style = style)), collapse = " ")
    expect_match(text, "no events in the control arms", fixed = TRUE)
    expect_no_match(text, "0 per 1,?000 \\(0")
  }
})

test_that("18: the continuity-correction sentence follows the method", {
  expect_identical(.rare_cc_note("MH_no_cc"), PMA_RARE_NO_CC_NOTE)
  expect_match(.rare_cc_note("REIV_CC"), "WAS applied", fixed = TRUE)
  expect_match(.rare_cc_note("REIV_CC", "RR"), "0.5", fixed = TRUE)
  expect_true(is.na(.rare_cc_note("unknown")))
})

test_that("15: a bundled script replays the call without grade_args", {
  expect_identical(.arg_lit(c("low", "high")), "c('low', 'high')")
  expect_identical(.arg_lit(c(a = 1)), "1")
  for (v in c("it's", "a\\b", "two\nlines", 'say "x"', "it's \"y\"")) {
    expect_identical(eval(parse(text = .arg_lit(v))), v)
  }
  expect_identical(eval(parse(text = .arg_lit(1 / 3))),
                   as.numeric(format(1 / 3, digits = 15)))

  g <- rate(m_binary, rob = c("low", "high", "low", "high", "low"),
            inconsistency = "very_serious", inconsistency_rationale = "It's judged.")
  out <- withr::local_tempdir()
  zip <- suppressWarnings(suppressMessages(
    export_bundle(g, output_dir = out, bundle_name = "b",
                  include = "script")))
  utils::unzip(zip, exdir = out)
  script <- paste(readLines(list.files(out, "analysis.R$", full.names = TRUE,
                                       recursive = TRUE)), collapse = "\n")
  expect_match(script, "c('low', 'high', 'low', 'high', 'low')", fixed = TRUE)
  expect_match(script, "\"It's judged.\"", fixed = TRUE)
})

test_that("21: the trim-and-fill forest quotes the model on display", {
  code <- paste(deparse(body(plot_trimfill_forest)), collapse = " ")
  expect_no_match(code, "TE.random", fixed = TRUE)
  m <- bin(c(20, 25, 30), rep(200, 3), c(30, 33, 41), rep(200, 3),
           random = FALSE, common = TRUE)
  expect_identical(.pooled_te(m), m$TE.common)
})

# ---- The low risk of bias refit --------------------------------------------

test_that("23: the footnote says why the restriction was not applied", {
  args <- list(rob_dominated = FALSE, rob_substantial_difference = TRUE,
               rob_flowchart_rationale = "Test.")
  one_low <- do.call(rate, c(list(m_binary, rob = c("low", rep("high", 4))),
                             args))
  expect_false(one_low$rob_refit)
  expect_match(.rob_analysis_set_note(one_low), "cannot be pooled",
               fixed = TRUE)
  declined <- do.call(rate, c(list(
    m_binary, rob = c("low", "low", "low", "high", "high"),
    rob_refit = FALSE), args))
  expect_match(.rob_analysis_set_note(declined), "rob_refit = FALSE",
               fixed = TRUE)
})

test_that("24: per-study indirectness follows the studies the refit kept", {
  g <- rate(m_binary, rob = c("low", "high", "low", "low", "high"),
            indirectness = c("no", "very_serious", "no", "very_serious", "no"),
            indirectness_dominant_threshold = 0.2,
            rob_dominated = FALSE, rob_substantial_difference = TRUE,
            rob_flowchart_rationale = "Test.")
  expect_true(g$rob_refit)
  expect_equal(g$meta$k, 3)
  d <- g$domain_assessments
  # Studies 1, 3, 4 stay: exactly one of them is indirect.
  expect_match(d$notes[d$domain == "Indirectness"],
               "Aggregated from 3 studies", fixed = TRUE)
  expect_match(d$notes[d$domain == "Indirectness"], "very_serious: n=1",
               fixed = TRUE)
})
