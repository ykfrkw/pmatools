# plot_trimfill_forest.R - Forest plot of meta-analysis after trim-and-fill
#
# Trim-and-fill no longer drives the GRADE judgment (the 2-tier Egger rule
# in assess_pubias() supersedes it), but the imputed studies and the
# adjusted random-effects summary remain useful diagnostics. This helper
# renders them as a forest plot for the Reporting bias tab.

#' Forest plot of trim-and-fill imputed meta-analysis
#'
#' Runs \code{meta::trimfill()} on the supplied meta-analysis and renders the
#' augmented object as a forest plot, so observed and imputed (filled) studies
#' are shown together with the adjusted random-effects summary.
#'
#' @param x Either a \code{meta} object or a \code{pmatools} object returned by
#'   \code{\link{grade_meta}}. For \code{pmatools} objects the embedded `meta`
#'   field is extracted.
#' @param ... Additional arguments passed to \code{\link[meta]{forest.meta}}.
#'
#' @return Invisibly the trim-and-fill object (invisibly NULL if trim-and-fill
#'   could not be computed).
#'
#' @export
plot_trimfill_forest <- function(x, ...) {
  if (inherits(x, "pmatools")) {
    meta_obj <- x$meta
  } else {
    meta_obj <- x
  }
  if (!inherits(meta_obj, "meta")) {
    rlang::abort("plot_trimfill_forest: x must be a 'meta' or 'pmatools' object.")
  }

  k <- meta_obj$k
  if (is.null(k) || is.na(k) || k < 2) {
    rlang::abort(sprintf(
      "plot_trimfill_forest: trim-and-fill needs k >= 2 (got k = %s).",
      if (is.null(k)) "NULL" else as.character(k)
    ))
  }

  tf <- tryCatch(
    suppressWarnings(meta::trimfill(meta_obj)),
    error = function(e) NULL
  )
  if (is.null(tf)) {
    rlang::abort("plot_trimfill_forest: trim-and-fill failed to run on the supplied meta object.")
  }

  k_filled <- if (!is.null(tf$k0)) tf$k0 else 0L
  # Both numbers from the model on display, not always the random-effects one.
  te_orig  <- .pooled_te(meta_obj)
  te_adj   <- .pooled_te(tf)
  is_ratio <- .forest_is_ratio(.sm_of(meta_obj))
  fmt_te <- function(v) {
    if (is.null(v) || is.na(v)) return("NA")
    if (is_ratio) sprintf("%.3f", exp(v)) else sprintf("%.3f", v)
  }
  sub_label <- sprintf(
    "Trim-and-fill: %d imputed stud%s; pooled %s = %s -> %s after adjustment.",
    k_filled, if (k_filled == 1L) "y" else "ies",
    if (!is.null(.sm_of(meta_obj))) .sm_of(meta_obj) else "TE",
    fmt_te(te_orig), fmt_te(te_adj)
  )

  # meta::forest() is grid-based: mtext() on the base-graphics layer either
  # errors on a fresh device (so the annotation silently vanished) or lands
  # at stale base coordinates on top of the heterogeneity band. Route the
  # annotation through text.addline1 instead, which meta lays out on its own
  # row below the heterogeneity statistics.
  #
  # Type sizes, row height and the rows kept clear under the axis are the
  # ones every pmatools forest uses (R/forest_layout.R); anything passed
  # through `...` replaces the default of the same name.
  dots <- list(...)
  args <- c(list(x = tf), .forest_style_args(
    long_labels = .forest_has_long_labels(tf)))
  for (name in setdiff(names(dots), "")) args[name] <- list(dots[[name]])
  args$addrows.below.overall <- .resolve_addrow_below(
    args$addrows.below.overall,
    has_favors = .nzchar1(args$label.left) || .nzchar1(args$label.right),
    has_xlab   = .nzchar1(args$xlab))
  if (is.null(args$text.addline1)) args$text.addline1 <- sub_label
  tryCatch(
    do.call(meta::forest, args),
    error = function(e) {
      args$text.addline1 <- NULL
      tryCatch(do.call(meta::forest, args), error = function(e2) NULL)
    }
  )

  invisible(tf)
}
