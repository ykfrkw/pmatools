# forest_accessibility.R - a forest plot said in words: alt text and the
# study-level table behind it
#
# A forest plot reaches a screen-reader user, or anyone who needs the numbers
# rather than the picture, only through what is written beside it. This file
# turns the `meta` object a forest was drawn from into the two text forms of
# that forest: one sentence-level summary for an <img alt=""> (the study count,
# the pooled estimate and its CI, heterogeneity, the prediction interval and,
# for a stratified forest, each subgroup's pool), and a data.frame with one row
# per study (arm data, effect and CI, weight) for a "Show data as table" block.
#
# It reads a fitted `meta` object -- plain or with a subgroup, as
# plot_forest_rob() / .rob_subgroup_meta() build it -- and returns a character
# string and a data.frame. It draws nothing and builds no HTML: the Shiny app
# wraps both (shiny/R/plot_panels.R, pma_forest_a11y_table()) and is the only
# caller today. Effect scale names come from .sm_of() in R/sm_names.R and the
# arm names from .resolve_arm_labels() in R/plot_forest.R, so the words here
# match the forest's own header.
#
# The admission rule: a helper belongs here when it renders what a forest SHOWS
# as text. Deciding how the forest is laid out belongs in R/forest_layout.R or
# R/plot_forest.R; deciding what a pooled number is belongs in
# R/meta_quantities.R.

PMA_FOREST_A11Y_DIGITS <- 2L

# Spelled-out names for the measures a reader may not know by abbreviation.
PMA_FOREST_A11Y_SM_NAMES <- c(
  OR = "odds ratio", RR = "risk ratio", HR = "hazard ratio",
  RoM = "ratio of means", IRR = "incidence rate ratio",
  RD = "risk difference", MD = "mean difference",
  SMD = "standardised mean difference"
)

# Format a TE-scale value for display: back-transformed for a ratio measure,
# fixed decimals, "NA" for a missing one.
.a11y_number <- function(te, is_ratio, digits = PMA_FOREST_A11Y_DIGITS) {
  te <- suppressWarnings(as.numeric(te))
  shown <- if (isTRUE(is_ratio)) exp(te) else te
  ifelse(is.finite(shown),
         formatC(shown, format = "f", digits = digits),
         "NA")
}

# "1.92 (95% CI 0.68 to 5.45)" -- or just the point estimate when the CI is
# missing.
.a11y_estimate <- function(te, lower, upper, is_ratio, with_ci_label = TRUE) {
  point <- .a11y_number(te, is_ratio)
  ci_missing <- !is.finite(suppressWarnings(as.numeric(lower))) |
    !is.finite(suppressWarnings(as.numeric(upper)))
  ci <- paste0("(", if (with_ci_label) "95% CI " else "",
               .a11y_number(lower, is_ratio), " to ",
               .a11y_number(upper, is_ratio), ")")
  ifelse(ci_missing, point, paste(point, ci))
}

# The model the forest pools with: random effects unless the object draws only
# the common-effect model.
.a11y_model <- function(meta_obj) {
  random <- meta_obj$random
  if (is.null(random) || isTRUE(as.logical(random)[1])) "random" else "common"
}

# "p = 0.406", or "p < 0.001" where three decimals would print zero.
.a11y_p <- function(p) {
  if (p < 0.001) "p < 0.001" else paste0("p = ", formatC(p, format = "f", digits = 3))
}

.a11y_read <- function(meta_obj, name) {
  if (!name %in% names(meta_obj)) return(NA_real_)
  suppressWarnings(as.numeric(meta_obj[[name]]))
}

# Alt text for a forest drawn from `meta_obj`. `title`, when given, opens it.
.forest_alt_text <- function(meta_obj, title = NULL) {
  if (!inherits(meta_obj, "meta")) return("Forest plot.")
  sm <- .sm_of(meta_obj) %||% ""
  is_ratio <- .forest_is_ratio(sm)
  sm_label <- if (nzchar(sm)) sm else "effect"
  measure  <- if (sm %in% names(PMA_FOREST_A11Y_SM_NAMES)) {
    paste0(PMA_FOREST_A11Y_SM_NAMES[[sm]], " (", sm, ")")
  } else {
    sm_label
  }
  model <- .a11y_model(meta_obj)
  k <- meta_obj$k %||% length(meta_obj$studlab)

  opening <- if (.nzchar1(title)) paste0("Forest plot: ", title, ". ") else
    "Forest plot. "
  sentences <- paste0(
    opening, k, if (identical(as.integer(k), 1L)) " study" else " studies",
    ", ", measure, ", ",
    if (model == "random") "random-effects" else "common-effect", " model.")

  pooled <- .a11y_estimate(.a11y_read(meta_obj, paste0("TE.", model)),
                           .a11y_read(meta_obj, paste0("lower.", model)),
                           .a11y_read(meta_obj, paste0("upper.", model)),
                           is_ratio)
  sentences <- c(sentences, paste0("Pooled ", sm_label, " ", pooled, "."))

  i2 <- .a11y_read(meta_obj, "I2")
  if (is.finite(i2[1])) {
    het <- paste0("Heterogeneity: I-squared ",
                  formatC(100 * i2[1], format = "f", digits = 0), "%")
    tau2 <- .a11y_read(meta_obj, "tau2")
    if (is.finite(tau2[1])) {
      het <- paste0(het, ", tau-squared ",
                    formatC(tau2[1], format = "f", digits = 3))
    }
    p_q <- .a11y_read(meta_obj, "pval.Q")
    if (is.finite(p_q[1])) {
      het <- paste0(het, ", ", .a11y_p(p_q[1]))
    }
    sentences <- c(sentences, paste0(het, "."))
  }

  lower_pi <- .a11y_read(meta_obj, "lower.predict")
  upper_pi <- .a11y_read(meta_obj, "upper.predict")
  if (model == "random" && is.finite(lower_pi[1]) && is.finite(upper_pi[1])) {
    sentences <- c(sentences, paste0(
      "95% prediction interval ", .a11y_number(lower_pi[1], is_ratio), " to ",
      .a11y_number(upper_pi[1], is_ratio), "."))
  }

  paste(c(sentences,
          .a11y_subgroup_sentence(meta_obj, model, sm_label, is_ratio)),
        collapse = " ")
}

# One sentence listing each subgroup's pool, or character(0) for an
# unstratified forest.
.a11y_subgroup_sentence <- function(meta_obj, model, sm_label, is_ratio) {
  levels <- meta_obj$subgroup.levels
  if (is.null(meta_obj$subgroup) || !length(levels)) return(character(0))
  read_w <- function(name) {
    values <- .a11y_read(meta_obj, name)
    if (length(values) != length(levels)) rep(NA_real_, length(levels)) else values
  }
  k_w <- read_w("k.w")
  pooled_w <- .a11y_estimate(read_w(paste0("TE.", model, ".w")),
                             read_w(paste0("lower.", model, ".w")),
                             read_w(paste0("upper.", model, ".w")),
                             is_ratio, with_ci_label = FALSE)
  study_count <- ifelse(
    is.finite(k_w),
    paste0(k_w, ifelse(k_w == 1, " study", " studies"), ", "),
    "")
  parts <- paste0(levels, ", ", study_count, sm_label, " ", pooled_w)
  name <- meta_obj$subgroup.name %||% "subgroup"
  out <- paste0("Subgroups by ", name, ": ", paste(parts, collapse = "; "), ".")
  p_between <- .a11y_read(meta_obj, paste0("pval.Q.b.", model))
  if (is.finite(p_between[1])) {
    out <- paste0(out, " Test for subgroup differences ",
                  .a11y_p(p_between[1]), ".")
  }
  out
}

# Alt text for plot_rare_sensitivity_forest(): one clause per method row of a
# pma_rare_meta object, with its estimate and CI on the ratio scale it is
# stored on (method_table holds back-transformed values already).
.rare_sensitivity_alt_text <- function(rare) {
  table <- tryCatch(as.data.frame(rare$method_table, stringsAsFactors = FALSE),
                    error = function(e) NULL)
  if (is.null(table) || !nrow(table)) {
    return("Forest plot of the rare-event method sensitivity analysis.")
  }
  sm <- rare$effect_scale %||% "effect"
  shown <- function(value) {
    value <- suppressWarnings(as.numeric(value))
    ifelse(is.finite(value), formatC(value, format = "f",
                                     digits = PMA_FOREST_A11Y_DIGITS), "NA")
  }
  rows <- paste0(table$label, ": ", sm, " ", shown(table$estimate), " (",
                 shown(table$ci_low), " to ", shown(table$ci_high), ")")
  paste0("Forest plot of the rare-event method sensitivity analysis, ",
         nrow(table), " methods. ", paste(rows, collapse = "; "), ".")
}

# One sentence telling the reader that a typed x-range was widened to keep a
# pooled diamond whole (.forest_resolve_xlim() in R/forest_layout.R), or NULL
# when it was used as typed. Without it a reviewer who typed 0.3 to 10 sees an
# axis to 20 and no reason.
.forest_xlim_note <- function(meta_obj, xlim) {
  if (!inherits(meta_obj, "meta") || is.null(xlim) || length(xlim) != 2L ||
      !all(is.finite(xlim)) || xlim[1] >= xlim[2]) {
    return(NULL)
  }
  resolved <- tryCatch(.forest_resolve_xlim(xlim, meta_obj),
                       error = function(e) NULL)
  if (is.null(resolved) || !isTRUE(resolved$widened)) return(NULL)
  shown <- function(x) format(signif(x, 3), trim = TRUE)
  paste0("The x-axis was widened from ", shown(xlim[1]), " to ",
         shown(xlim[2]), " to ", shown(resolved$xlim[1]), " to ",
         shown(resolved$xlim[2]),
         " so the pooled estimate is not clipped.")
}

# One row per study: label, optional subgroup, per-arm data, effect with its
# CI, and the percentage weight in the pooled model. Every column is character,
# formatted the way the forest prints it, so the table reads like the plot.
.forest_study_table <- function(meta_obj) {
  if (!inherits(meta_obj, "meta")) return(data.frame())
  sm <- .sm_of(meta_obj) %||% ""
  is_ratio <- .forest_is_ratio(sm)
  arms <- .resolve_arm_labels(NULL, NULL, meta_obj)
  n_studies <- length(meta_obj$studlab)
  column <- function(name) {
    values <- meta_obj[[name]]
    if (is.null(values) || length(values) != n_studies) return(NULL)
    values
  }
  table <- data.frame(Study = as.character(meta_obj$studlab),
                      stringsAsFactors = FALSE, check.names = FALSE)
  if (!is.null(meta_obj$subgroup) && length(meta_obj$subgroup) == n_studies) {
    table[[meta_obj$subgroup.name %||% "Subgroup"]] <-
      as.character(meta_obj$subgroup)
  }

  for (arm in c("e", "c")) {
    arm_label <- if (arm == "e") arms$e else arms$c
    n <- column(paste0("n.", arm))
    events <- column(paste0("event.", arm))
    mean <- column(paste0("mean.", arm))
    sd <- column(paste0("sd.", arm))
    if (!is.null(events) && !is.null(n)) {
      table[[paste0(arm_label, " events/N")]] <- paste0(events, "/", n)
    } else if (!is.null(mean) && !is.null(sd)) {
      cell <- paste0(formatC(as.numeric(mean), format = "f", digits = 1), " (",
                     formatC(as.numeric(sd), format = "f", digits = 1), ")")
      header <- paste0(arm_label, " mean (SD)")
      if (!is.null(n)) {
        cell   <- paste0(cell, ", ", n)
        header <- paste0(header, ", N")
      }
      table[[header]] <- cell
    } else if (!is.null(n)) {
      table[[paste0(arm_label, " N")]] <- as.character(n)
    }
  }

  effect <- .a11y_estimate(meta_obj$TE, meta_obj$lower, meta_obj$upper,
                           is_ratio, with_ci_label = FALSE)
  table[[paste0(if (nzchar(sm)) sm else "Effect", " (95% CI)")]] <- effect

  weights <- suppressWarnings(as.numeric(
    meta_obj[[paste0("w.", .a11y_model(meta_obj))]]))
  if (length(weights) == n_studies && any(is.finite(weights))) {
    percent <- 100 * weights / sum(weights[is.finite(weights)])
    table[["Weight (%)"]] <- ifelse(is.finite(percent) & percent > 0,
                                    formatC(percent, format = "f", digits = 1),
                                    "")
  }
  table
}
