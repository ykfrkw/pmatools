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
# for four outcomes; (3) a sensitivity table showing how the certainty rating
# of the primary outcome responds to the threshold and to the risk-of-bias
# dominance cut-off; (4) the risk-of-bias forest plot and the summary of
# findings figure (Figures 3 and 4; Figures 1 and 2 come from
# capture_screens.R). A SHA-256 manifest of the CSV outputs lets two runs be
# compared byte for byte (see run_twice.sh).
#
# The sample data hold two constructs in similarly named columns: `d_r` and
# `d_ep_*` are depression response and depression severity, `n_remission` and
# `severity_endpoint_*` are insomnia remission and insomnia severity. Each has
# its own RoB 2 rating (`rob_d`, `rob_i`). OUTCOME_COLUMNS below is the one
# place that mapping is written down.
#
# Depends on the package sources at the repository root (loaded with
# pkgload::load_all, so the analysed code is the commit being checked out),
# {meta}, {metafor}, {flextable}, {magick} and {ragg}. Run from the repository root:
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
                H = "High risk of bias")
OUTCOME_COLUMNS <- list(
  `Depression response` = list(event = "d_r", rob = "rob_d"),
  `Depression severity` = list(n = "d_ep_n", mean = "d_ep_m", sd = "d_ep_sd",
                               rob = "rob_d"),
  `Insomnia remission`  = list(event = "n_remission", rob = "rob_i"),
  `Insomnia severity`   = list(n = "severity_endpoint_n",
                               mean = "severity_endpoint_mean",
                               sd = "severity_endpoint_sd", rob = "rob_i")
)
PRIMARY_OUTCOME <- "Depression response"
FIGURE_DPI <- 300

# --- data -----------------------------------------------------------------

read_trials <- function(path) {
  read.csv(path, stringsAsFactors = FALSE)
}

is_binary_outcome <- function(columns) !is.null(columns$event)

# One row per arm, reported arms only, in the shape run_ma() takes.
build_long <- function(trials, columns) {
  key_column <- if (is_binary_outcome(columns)) columns$event else columns$mean
  reported <- trials[!is.na(trials[[key_column]]), ]
  long <- data.frame(studlab = reported$study, treat = reported$treatment,
                     rob = reported[[columns$rob]], stringsAsFactors = FALSE)
  if (is_binary_outcome(columns)) {
    long$n <- reported$n_randomized
    long$event <- reported[[columns$event]]
  } else {
    long$n <- reported[[columns$n]]
    long$mean <- reported[[columns$mean]]
    long$sd <- reported[[columns$sd]]
  }
  long
}

rob_per_study <- function(long_data, meta_obj) {
  experimental_rows <- long_data[long_data$treat == EXPERIMENTAL_LABEL, ]
  codes <- experimental_rows$rob[match(meta_obj$studlab,
                                       experimental_rows$studlab)]
  unname(ROB_LABELS[codes])
}

# --- concordance ----------------------------------------------------------

fit_pmatools <- function(long_data) {
  is_binary <- "event" %in% names(long_data)
  args <- list(long_data,
               outcome_type = if (is_binary) "binary" else "continuous",
               sm = if (is_binary) "OR" else "SMD",
               experimental_label = EXPERIMENTAL_LABEL,
               control_label = CONTROL_LABEL)
  if (is_binary) args$incr <- CONTINUITY_INCREMENT
  do.call(run_ma, args)
}

# {meta} called on the arm-level data, without going through pmatools: a
# refit of the pmatools object would inherit any error in how pmatools paired
# the arms or set the arguments.
fit_direct_meta <- function(long_data) {
  experimental <- long_data[long_data$treat == EXPERIMENTAL_LABEL, ]
  control <- long_data[long_data$treat == CONTROL_LABEL, ]
  control <- control[match(experimental$studlab, control$studlab), ]
  if ("event" %in% names(long_data)) {
    metabin(event.e = experimental$event, n.e = experimental$n,
            event.c = control$event, n.c = control$n,
            studlab = experimental$studlab, sm = "OR", method = "Inverse",
            incr = CONTINUITY_INCREMENT, method.tau = "REML",
            method.random.ci = "HK", random = TRUE)
  } else {
    metacont(n.e = experimental$n, mean.e = experimental$mean,
             sd.e = experimental$sd, n.c = control$n, mean.c = control$mean,
             sd.c = control$sd, studlab = experimental$studlab, sm = "SMD",
             method.smd = "Hedges", method.tau = "REML",
             method.random.ci = "HK", random = TRUE)
  }
}

# `smd_variance` picks {metafor}'s sampling-variance formula for the SMD: "LS",
# its default, or "UB", the formula {meta} uses. The effect sizes are the same.
fit_metafor <- function(meta_obj, smd_variance = "LS") {
  is_binary <- inherits(meta_obj, "metabin")
  effect_sizes <- if (is_binary) {
    escalc(measure = "OR", ai = meta_obj$event.e, n1i = meta_obj$n.e,
           ci = meta_obj$event.c, n2i = meta_obj$n.c,
           add = CONTINUITY_INCREMENT, to = "only0")
  } else {
    escalc(measure = "SMD", m1i = meta_obj$mean.e, sd1i = meta_obj$sd.e,
           n1i = meta_obj$n.e, m2i = meta_obj$mean.c, sd2i = meta_obj$sd.c,
           n2i = meta_obj$n.c, vtype = smd_variance)
  }
  rma(yi = effect_sizes$yi, vi = effect_sizes$vi, method = "REML",
      test = "knha")
}

meta_row <- function(implementation, fit) {
  data.frame(implementation = implementation, k = fit$k,
             estimate = fit$TE.random, lower = fit$lower.random,
             upper = fit$upper.random, tau2 = fit$tau2, i2 = fit$I2 * 100)
}

metafor_row <- function(implementation, fit) {
  data.frame(implementation = implementation, k = fit$k,
             estimate = as.numeric(fit$beta), lower = fit$ci.lb,
             upper = fit$ci.ub, tau2 = fit$tau2,
             i2 = q_based_i2(fit$QE, fit$k))
}

concordance_rows <- function(outcome_name, long_data, pmatools_fit) {
  rows <- rbind(
    meta_row("pmatools::run_ma", pmatools_fit),
    meta_row("meta (direct call)", fit_direct_meta(long_data)),
    metafor_row("metafor::rma", fit_metafor(pmatools_fit)),
    if (inherits(pmatools_fit, "metacont")) {
      metafor_row("metafor::rma (vtype UB)",
                  fit_metafor(pmatools_fit, smd_variance = "UB"))
    }
  )
  cbind(outcome = outcome_name, rows)
}

# {metafor} reports I2 from the estimated tau2; {meta} reports Higgins'
# Q-based I2. Recomputing the latter from metafor's Q compares like with like.
q_based_i2 <- function(q_statistic, k) {
  max(0, (q_statistic - (k - 1)) / q_statistic) * 100
}

max_differences <- function(concordance) {
  numeric_columns <- c("estimate", "lower", "upper", "tau2", "i2")
  per_outcome <- split(concordance,
                       factor(concordance$outcome, names(OUTCOME_COLUMNS)))
  rows <- lapply(names(per_outcome), function(outcome_name) {
    block <- per_outcome[[outcome_name]]
    reference <- block[1, numeric_columns]
    compared <- block[-1, ]
    differences <- abs(sweep(as.matrix(compared[, numeric_columns]), 2,
                             unlist(reference)))
    data.frame(outcome = outcome_name, implementation = compared$implementation,
               differences, row.names = NULL)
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
    rating <- rate_binary(meta_obj, rob, PRIMARY_OUTCOME,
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

rate_outcome <- function(outcome_name, long_data, meta_obj) {
  rob <- rob_per_study(long_data, meta_obj)
  rate <- if (inherits(meta_obj, "metabin")) rate_binary else rate_continuous
  rate(meta_obj, rob, outcome_name)
}

# --- figures --------------------------------------------------------------

save_base_plot <- function(path, width_in, height_in, draw) {
  ragg::agg_png(path, width = width_in, height = height_in, units = "in",
                res = FIGURE_DPI)
  on.exit(grDevices::dev.off())
  draw()
}

# medRxiv does not accept transparent backgrounds, and whether {flextable}
# writes one depends on the graphics stack.
flatten_on_white <- function(path) {
  magick::image_write(magick::image_background(
    magick::image_read(path), "white", flatten = TRUE), path)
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
  # Library paths name the machine, not the software: keep the file names only.
  session <- gsub("/[^ ;]*/", "", capture.output(sessionInfo()))
  writeLines(session, file.path(OUTPUT_DIR, "sessionInfo.txt"))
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

  outcome_names <- setNames(names(OUTCOME_COLUMNS), names(OUTCOME_COLUMNS))
  long_data <- lapply(OUTCOME_COLUMNS, build_long, trials = trials)
  fits <- lapply(long_data, fit_pmatools)

  concordance <- do.call(rbind, Map(concordance_rows, outcome_names,
                                    long_data, fits))
  ratings <- Map(rate_outcome, outcome_names, long_data, fits)
  primary_fit <- fits[[PRIMARY_OUTCOME]]
  primary_rob <- rob_per_study(long_data[[PRIMARY_OUTCOME]], primary_fit)
  sensitivity <- sensitivity_rows(primary_fit, primary_rob)
  write_outputs(concordance, ratings, sensitivity)

  forest_path <- file.path(FIGURE_DIR, "fig3_forest_rob.png")
  save_base_plot(forest_path, 10, 9, function() {
    plot_forest_rob(primary_fit, rob = primary_rob)
  })
  trim_margins(forest_path)
  sof <- grade_table(ratings, primary = PRIMARY_OUTCOME)
  sof_path <- file.path(FIGURE_DIR, "fig4_sof.png")
  flextable::save_as_image(sof, path = sof_path, res = FIGURE_DPI)
  flatten_on_white(sof_path)
  invisible(list(concordance = concordance, ratings = ratings,
                 sensitivity = sensitivity))
}

main()
