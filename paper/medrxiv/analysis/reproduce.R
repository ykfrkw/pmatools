# Reproduction script for the medRxiv manuscript on pmatools
#
# This file regenerates every number, table and figure in the manuscript that
# comes from running the software. It reads only the sample data shipped with
# the package (inst/extdata/cbti_depression.csv: aggregate, published trial
# data from Furukawa et al., J Affect Disord 2024) and writes to
# paper/medrxiv/analysis/output/ and paper/medrxiv/figures/.
#
# It produces four things: (1) a concordance table comparing the pooled
# estimates pmatools returns with those of {meta} called directly and of an
# independent implementation, {metafor}; (2) the Core GRADE domain judgements
# for three outcomes; (3) a sensitivity table showing how the certainty rating
# of the primary outcome responds to the threshold and to the risk-of-bias
# dominance cut-off; (4) the risk-of-bias forest plot and the summary of
# findings figure (Figures 3 and 4; Figures 1 and 2 come from
# capture_screens.R). A SHA-256 manifest of the CSV outputs lets two runs be
# compared byte for byte (see run_twice.sh).
#
# Depends on the package sources at the repository root (loaded with
# pkgload::load_all, so the analysed code is the commit being checked out),
# {meta}, {metafor}, {flextable} and {ragg}. Run from the repository root:
#   Rscript paper/medrxiv/analysis/reproduce.R
#
# Admission rule: anything the manuscript reports as a software output belongs
# here; prose-only numbers (word counts, test counts) do not.

suppressPackageStartupMessages({
  pkgload::load_all(".", quiet = TRUE)
  library(meta)
  library(metafor)
  library(flextable)
})

DATA_PATH <- "inst/extdata/cbti_depression.csv"
OUTPUT_DIR <- "paper/medrxiv/analysis/output"
FIGURE_DIR <- "paper/medrxiv/figures"
EXPERIMENTAL_LABEL <- "CBT-I"
CONTROL_LABEL <- "Control"
CONTINUITY_INCREMENT <- 0.5
OR_THRESHOLD <- 1.25
SMD_THRESHOLD <- 0.2
CONTROL_RISK_RESPONSE <- 0.25
ROB_LABELS <- c(L = "Low risk of bias", S = "Some concerns",
                H = "High risk of bias", `*` = "Some concerns")
FIGURE_DPI <- 300

# --- data -----------------------------------------------------------------

read_trials <- function(path) {
  read.csv(path, stringsAsFactors = FALSE)
}

build_binary_long <- function(trials, event_column) {
  reported <- trials[!is.na(trials[[event_column]]), ]
  data.frame(studlab = reported$study, treat = reported$treatment,
             n = reported$n_randomized, event = reported[[event_column]],
             rob = reported$rob_d, stringsAsFactors = FALSE)
}

build_continuous_long <- function(trials) {
  reported <- trials[!is.na(trials$severity_endpoint_mean), ]
  data.frame(studlab = reported$study, treat = reported$treatment,
             n = reported$severity_endpoint_n,
             mean = reported$severity_endpoint_mean,
             sd = reported$severity_endpoint_sd,
             rob = reported$rob_d, stringsAsFactors = FALSE)
}

rob_per_study <- function(long_data, meta_obj) {
  experimental_rows <- long_data[long_data$treat == EXPERIMENTAL_LABEL, ]
  codes <- experimental_rows$rob[match(meta_obj$studlab,
                                       experimental_rows$studlab)]
  unname(ROB_LABELS[codes])
}

# --- concordance ----------------------------------------------------------

fit_direct_meta <- function(meta_obj) {
  update(meta_obj)
}

fit_metafor <- function(meta_obj) {
  is_binary <- inherits(meta_obj, "metabin")
  effect_sizes <- if (is_binary) {
    escalc(measure = "OR", ai = meta_obj$event.e, n1i = meta_obj$n.e,
           ci = meta_obj$event.c, n2i = meta_obj$n.c,
           add = CONTINUITY_INCREMENT, to = "only0")
  } else {
    escalc(measure = "SMD", m1i = meta_obj$mean.e, sd1i = meta_obj$sd.e,
           n1i = meta_obj$n.e, m2i = meta_obj$mean.c, sd2i = meta_obj$sd.c,
           n2i = meta_obj$n.c)
  }
  rma(yi = effect_sizes$yi, vi = effect_sizes$vi, method = "REML",
      test = "knha")
}

concordance_rows <- function(outcome_name, pmatools_fit) {
  direct_fit <- fit_direct_meta(pmatools_fit)
  metafor_fit <- fit_metafor(pmatools_fit)
  data.frame(
    outcome = outcome_name,
    implementation = c("pmatools::run_ma", "meta (direct call)",
                       "metafor::rma"),
    k = c(pmatools_fit$k, direct_fit$k, metafor_fit$k),
    estimate = c(pmatools_fit$TE.random, direct_fit$TE.random,
                 as.numeric(metafor_fit$beta)),
    lower = c(pmatools_fit$lower.random, direct_fit$lower.random,
              metafor_fit$ci.lb),
    upper = c(pmatools_fit$upper.random, direct_fit$upper.random,
              metafor_fit$ci.ub),
    tau2 = c(pmatools_fit$tau2, direct_fit$tau2, metafor_fit$tau2),
    i2 = c(pmatools_fit$I2 * 100, direct_fit$I2 * 100,
           q_based_i2(metafor_fit$QE, metafor_fit$k)),
    stringsAsFactors = FALSE
  )
}

# {metafor} reports I2 from the estimated tau2; {meta} reports Higgins'
# Q-based I2. Recomputing the latter from metafor's Q compares like with like.
q_based_i2 <- function(q_statistic, k) {
  max(0, (q_statistic - (k - 1)) / q_statistic) * 100
}

max_differences <- function(concordance) {
  numeric_columns <- c("estimate", "lower", "upper", "tau2", "i2")
  per_outcome <- split(concordance, concordance$outcome)
  rows <- lapply(names(per_outcome), function(outcome_name) {
    block <- per_outcome[[outcome_name]]
    reference <- block[1, numeric_columns]
    against <- function(row) max(abs(unlist(block[row, numeric_columns]) -
                                       unlist(reference)))
    data.frame(outcome = outcome_name,
               max_abs_diff_meta = against(2),
               max_abs_diff_metafor = against(3))
  })
  do.call(rbind, rows)
}

# --- certainty ratings ----------------------------------------------------

rate_binary <- function(meta_obj, rob, outcome_name, threshold = OR_THRESHOLD,
                        threshold_type = "mid", rob_cutoff = 0.55) {
  threshold_args <- if (threshold_type == "null") {
    list(threshold_type = "null")
  } else {
    list(threshold_type = "mid", threshold = threshold,
         threshold_scale = "ratio")
  }
  do.call(grade_meta, c(list(
    meta_obj = meta_obj, study_design = "RCT", rob = rob,
    rob_dominant_threshold = rob_cutoff, small_values = "undesirable",
    indirectness = "not_serious", ois_p0 = CONTROL_RISK_RESPONSE,
    pubias_small_industry = "no", outcome_name = outcome_name
  ), threshold_args))
}

rate_continuous <- function(meta_obj, rob, outcome_name) {
  grade_meta(meta_obj, study_design = "RCT", rob = rob,
             small_values = "desirable", indirectness = "not_serious",
             threshold_type = "mid", threshold = SMD_THRESHOLD,
             pubias_small_industry = "no", outcome_name = outcome_name)
}

domain_rows <- function(rating) {
  assessments <- rating$domain_assessments
  data.frame(outcome = rating$outcome_name %||% NA_character_,
             domain = assessments$domain,
             judgment = assessments$judgment,
             downgrade = assessments$downgrade,
             computed = assessments$auto,
             certainty = rating$certainty,
             stringsAsFactors = FALSE)
}

sensitivity_rows <- function(meta_obj, rob) {
  scenarios <- data.frame(
    label = c("Null threshold", "MID OR 1.25 (base case)", "MID OR 1.5",
              "MID OR 2.0", "MID OR 1.25, dominance cut-off 0.65"),
    threshold_type = c("null", "mid", "mid", "mid", "mid"),
    threshold = c(NA, 1.25, 1.5, 2.0, 1.25),
    rob_cutoff = c(0.55, 0.55, 0.55, 0.55, 0.65),
    stringsAsFactors = FALSE
  )
  rows <- lapply(seq_len(nrow(scenarios)), function(i) {
    rating <- rate_binary(meta_obj, rob, "Depression response",
                          threshold = scenarios$threshold[i],
                          threshold_type = scenarios$threshold_type[i],
                          rob_cutoff = scenarios$rob_cutoff[i])
    judgments <- setNames(rating$domain_assessments$downgrade,
                          rating$domain_assessments$domain)
    data.frame(scenario = scenarios$label[i],
               rating_target = rating$rating_target %||% NA_character_,
               rob = judgments[["Risk of bias"]],
               inconsistency = judgments[["Inconsistency"]],
               imprecision = judgments[["Imprecision"]],
               publication_bias = judgments[["Publication bias"]],
               certainty = rating$certainty, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# --- figures --------------------------------------------------------------

save_base_plot <- function(path, width_in, height_in, draw) {
  ragg::agg_png(path, width = width_in, height = height_in, units = "in",
                res = FIGURE_DPI)
  on.exit(grDevices::dev.off())
  draw()
}

# Forest plots are drawn on a fixed canvas; trimming the margin keeps the
# figure legible at manuscript width.
trim_margins <- function(path) {
  magick::image_write(magick::image_border(
    magick::image_trim(magick::image_read(path)), "white", "40x40"), path)
}

write_outputs <- function(concordance, ratings, sensitivity) {
  write.csv(concordance, file.path(OUTPUT_DIR, "concordance.csv"),
            row.names = FALSE)
  write.csv(max_differences(concordance),
            file.path(OUTPUT_DIR, "concordance_max_diff.csv"),
            row.names = FALSE)
  write.csv(do.call(rbind, lapply(ratings, domain_rows)),
            file.path(OUTPUT_DIR, "domain_judgements.csv"), row.names = FALSE)
  write.csv(sensitivity, file.path(OUTPUT_DIR, "sensitivity.csv"),
            row.names = FALSE)
  csv_files <- sort(list.files(OUTPUT_DIR, pattern = "\\.csv$",
                               full.names = TRUE))
  hashes <- vapply(csv_files, function(f) digest_file(f), character(1))
  writeLines(paste(hashes, basename(csv_files)),
             file.path(OUTPUT_DIR, "SHA256SUMS.txt"))
  writeLines(capture.output(sessionInfo()),
             file.path(OUTPUT_DIR, "sessionInfo.txt"))
}

digest_file <- function(path) {
  out <- system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE)
  strsplit(out, " ")[[1]][1]
}

# --- run ------------------------------------------------------------------

main <- function() {
  dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
  dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
  trials <- read_trials(DATA_PATH)

  response_long <- build_binary_long(trials, "d_r")
  remission_long <- build_binary_long(trials, "n_remission")
  severity_long <- build_continuous_long(trials)

  fit_binary <- function(long_data) {
    run_ma(long_data, outcome_type = "binary", sm = "OR",
           incr = CONTINUITY_INCREMENT,
           experimental_label = EXPERIMENTAL_LABEL,
           control_label = CONTROL_LABEL)
  }
  response_fit <- fit_binary(response_long)
  remission_fit <- fit_binary(remission_long)
  severity_fit <- run_ma(severity_long, outcome_type = "continuous",
                         sm = "SMD", experimental_label = EXPERIMENTAL_LABEL,
                         control_label = CONTROL_LABEL)

  concordance <- rbind(
    concordance_rows("Depression response", response_fit),
    concordance_rows("Depression remission", remission_fit),
    concordance_rows("Depression severity (SMD)", severity_fit)
  )

  response_rob <- rob_per_study(response_long, response_fit)
  ratings <- list(
    `Depression response` = rate_binary(response_fit, response_rob, "Depression response"),
    `Depression remission` = rate_binary(remission_fit, rob_per_study(remission_long, remission_fit),
                "Depression remission"),
    `Depression severity` = rate_continuous(severity_fit, rob_per_study(severity_long, severity_fit),
                    "Depression severity")
  )
  sensitivity <- sensitivity_rows(response_fit, response_rob)
  write_outputs(concordance, ratings, sensitivity)

  save_base_plot(file.path(FIGURE_DIR, "fig3_forest_rob.png"),
                 10, 9, function() plot_forest_rob(response_fit,
                                                   rob = response_rob))
  trim_margins(file.path(FIGURE_DIR, "fig3_forest_rob.png"))
  sof <- grade_table(ratings, primary = "Depression response")
  flextable::save_as_image(sof, path = file.path(FIGURE_DIR,
                                                 "fig4_sof.png"),
                           res = FIGURE_DPI)
  invisible(list(concordance = concordance, ratings = ratings,
                 sensitivity = sensitivity))
}

main()
