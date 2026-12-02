# forest_layout.R - the type sizes, row geometry and summary-covering x-range
# every forest in the package is drawn with
#
# Every forest pmatools draws -- plot_forest() and the variants that route
# through it (plot_forest_rob(), plot_forest_indirectness(), the low-RoB
# sensitivity forest), and the three that call meta::forest() themselves
# (plot_forest_pubias_subgroup(), plot_trimfill_forest(),
# plot_rare_sensitivity_forest()) -- reads its fonts, its row height and its
# blank-row count below the pooled result from here, so the seven cannot drift
# apart again.
#
# It reads a `meta` object (for the summary spans) and the device's own font
# size through grid, and it hands back plain values: a named list of
# meta::forest() arguments, a row count, an x-range. Nothing here draws.
# R/plot_forest.R owns the x-axis derivation (.auto_xlim(), the snapping and
# tick helpers) and calls .forest_resolve_xlim() from here last, so a range it
# derived or a caller typed still shows the pooled diamonds in full (within
# the bound described at .cover_summary_xlim()).
#
# Why the geometry is computed rather than tuned. {meta} lays the forest out on
# a grid of rows each `spacing` lines of the DEVICE font tall, but it places
# the "Favors ..." labels a fixed 2.5 lines of the LABEL font (fs.lr) below the
# lowest row, and the tick labels 1.5 lines of the AXIS font below the axis.
# When a row and a label line differ in height the labels drift relative to the
# axis by that difference times the number of rows below the forest -- with the
# old spacing of 0.9 on a 12 pt device and the 12 pt default fs.lr, the Favors
# row climbed onto the tick labels as soon as the heterogeneity block grew a
# second line. Sizing the row to the label line (.forest_spacing()) removes the
# drift, after which the clearance below is a fixed number of rows.
#
# The admission rule: a helper belongs here when it decides a size or a
# position that more than one forest has to agree on. A helper that decides
# where the axis ends or which ticks it carries belongs in R/plot_forest.R; one
# that decides what the forest says in words (alt text, the study table)
# belongs in R/forest_accessibility.R.

# --------------------------------------------------------------------------
# Type sizes, in points
# --------------------------------------------------------------------------
# One size for every row -- studies, subgroup headings, pooled rows -- so the
# pooled rows read as part of the table rather than as a headline. They stay
# bold (meta's default ff.common / ff.random), which is emphasis enough. The
# statistics block under the forest is a point smaller, as {meta} draws it by
# default.
PMA_FOREST_FONTSIZE       <- 10
PMA_FOREST_STATS_FONTSIZE <- 9
# Long study labels (more than PMA_FOREST_LONG_LABEL_CHARS characters) are
# drawn this much smaller so the left columns do not push the forest off the
# device.
PMA_FOREST_LONG_LABEL_SCALE <- 0.85
PMA_FOREST_LONG_LABEL_CHARS <- 30

# The device font {meta}'s rows are measured in when grid cannot report one
# (no device open yet), and grid's own default line height.
PMA_FOREST_FALLBACK_DEVICE_FONTSIZE <- 12
PMA_FOREST_FALLBACK_LINEHEIGHT      <- 1.2

# --------------------------------------------------------------------------
# The band under the axis, in label lines (one line = one row, see above)
# --------------------------------------------------------------------------
# Tick labels are centred PMA_FOREST_TICK_LABEL_LINES below the axis, the
# "Favors" labels PMA_FOREST_FAVORS_LINES below it, and an xlab one line under
# those (meta::forest() source, forest.meta: y.bottom.lr and xlab.ypos). A text
# line reaches PMA_FOREST_HALF_GLYPH of its font size above and below its
# centre, and PMA_FOREST_CLEARANCE_LINES is the white space kept between the
# lowest of those and the top of the heterogeneity text.
PMA_FOREST_TICK_LABEL_LINES <- 1.5
PMA_FOREST_FAVORS_LINES     <- 2.5
PMA_FOREST_HALF_GLYPH       <- 0.35
PMA_FOREST_CLEARANCE_LINES  <- 0.25

# Font size and line height of the device the forest is about to be drawn on.
# {meta} measures its rows in "lines" of whatever font is current at the top of
# the grid tree, which is the device's own pointsize unless someone pushed a
# viewport with another.
.forest_device_font <- function() {
  gp <- tryCatch(grid::get.gpar(c("fontsize", "lineheight")),
                 error = function(e) list())
  fontsize   <- suppressWarnings(as.numeric(gp$fontsize %||% NA_real_))[1]
  lineheight <- suppressWarnings(as.numeric(gp$lineheight %||% NA_real_))[1]
  if (is.na(fontsize) || !is.finite(fontsize) || fontsize <= 0) {
    fontsize <- PMA_FOREST_FALLBACK_DEVICE_FONTSIZE
  }
  if (is.na(lineheight) || !is.finite(lineheight) || lineheight <= 0) {
    lineheight <- PMA_FOREST_FALLBACK_LINEHEIGHT
  }
  list(fontsize = fontsize, lineheight = lineheight)
}

# The meta::forest() `spacing` that makes one row exactly one line of the
# label font: rows are `spacing` device lines tall and a label line is
# fs.lr / device-fontsize device lines tall, so the two agree at the ratio.
.forest_spacing <- function(device_fontsize = .forest_device_font()$fontsize) {
  PMA_FOREST_FONTSIZE / device_fontsize
}

# The meta::forest() arguments every pmatools forest is drawn with. `long_labels`
# shrinks the study rows only; the pooled rows keep the common size.
#
# Side effect: reading the device font (.forest_device_font() ->
# grid::get.gpar()) opens the default device when none is open, as any grid
# call does. Call it with the target device already open -- every forest here
# does, since it runs just before meta::forest() draws.
.forest_style_args <- function(long_labels = FALSE) {
  study_size <- PMA_FOREST_FONTSIZE *
    if (isTRUE(long_labels)) PMA_FOREST_LONG_LABEL_SCALE else 1
  list(
    fontsize         = PMA_FOREST_FONTSIZE,
    fs.study         = study_size,
    fs.study.labels  = study_size,
    fs.heading       = PMA_FOREST_FONTSIZE,
    fs.axis          = PMA_FOREST_FONTSIZE,
    fs.lr            = PMA_FOREST_FONTSIZE,
    fs.xlab          = PMA_FOREST_FONTSIZE,
    fs.hetstat       = PMA_FOREST_STATS_FONTSIZE,
    fs.test.overall  = PMA_FOREST_STATS_FONTSIZE,
    fs.test.subgroup = PMA_FOREST_STATS_FONTSIZE,
    fs.addline       = PMA_FOREST_STATS_FONTSIZE,
    spacing          = .forest_spacing()
  )
}

# TRUE when any study label is long enough to call for the smaller study font.
.forest_has_long_labels <- function(meta_obj) {
  studlab <- meta_obj$studlab
  !is.null(studlab) &&
    any(nchar(as.character(studlab)) > PMA_FOREST_LONG_LABEL_CHARS, na.rm = TRUE)
}

# --------------------------------------------------------------------------
# Blank rows between the pooled result and the statistics block
# --------------------------------------------------------------------------
# The statistics block (overall heterogeneity, the test for subgroup
# differences, any text.addline) sits `addrows.below.overall` rows under the
# lowest pooled row, and the axis band hangs below that same row. This is the
# fewest rows that keep the block's first line clear of the band: the tick
# labels always, the Favors labels when there are any, and an xlab when there
# is one.
#
# Everything is in label lines, which are rows (see .forest_spacing()), so the
# answer does not depend on the device. The first statistics line is centred
# in its row, so its glyphs start half a row less half a glyph below the row's
# top edge; that much of the clearance comes free.
.auto_addrow_below <- function(has_favors = FALSE, has_xlab = FALSE) {
  lowest_line <- if (isTRUE(has_xlab)) {
    PMA_FOREST_FAVORS_LINES + 1
  } else if (isTRUE(has_favors)) {
    PMA_FOREST_FAVORS_LINES
  } else {
    PMA_FOREST_TICK_LABEL_LINES
  }
  band_depth <- lowest_line + PMA_FOREST_HALF_GLYPH
  stats_glyph_offset <- (1 - 2 * PMA_FOREST_HALF_GLYPH *
                           PMA_FOREST_STATS_FONTSIZE / PMA_FOREST_FONTSIZE) / 2
  as.integer(ceiling(band_depth + PMA_FOREST_CLEARANCE_LINES -
                       stats_glyph_offset))
}

# The row count a forest is actually drawn with: what the caller asked for, but
# never fewer than .auto_addrow_below() -- fewer puts the heterogeneity text on
# the tick labels, which no setting should be able to ask for. NULL, NA and any
# value that is not one finite non-negative number mean "the minimum".
.resolve_addrow_below <- function(requested, has_favors = FALSE,
                                  has_xlab = FALSE) {
  minimum <- .auto_addrow_below(has_favors = has_favors, has_xlab = has_xlab)
  is_usable <- !is.null(requested) && length(requested) == 1L &&
    is.numeric(requested) && !is.na(requested) && is.finite(requested) &&
    requested >= 0
  if (!is_usable) return(minimum)
  max(minimum, as.integer(ceiling(requested)))
}

# --------------------------------------------------------------------------
# An x-range that shows the pooled diamonds whole -- within reason
# --------------------------------------------------------------------------
# {meta} draws a study CI that runs past the axis with an arrow, but it clips a
# summary diamond flat at the axis end with no mark at all, so a reader cannot
# tell a clipped pooled CI from a short one. The OVERALL diamond is therefore
# always kept on the axis, for whichever of the common and random models the
# object draws.
#
# A subgroup diamond is kept on only when that costs at most
# PMA_FOREST_MAX_SUBGROUP_WIDENING times the axis width (log width for a ratio
# measure). A two-study stratum under Hartung-Knapp can have a CI of 0.0004 to
# 7873; covering it took the axis to 0.001-1000, collapsed every study CI to a
# dot and still clipped the diamond at the end of the tick ladder. Past the
# bound the subgroup diamond is left clipped, as {meta} draws it, and the
# studies stay readable. Prediction intervals are never covered -- they are
# routinely wide and {meta} draws arrows on them.
PMA_FOREST_MAX_SUBGROUP_WIDENING <- 3

# The ratio measures, pooled on the log scale and drawn on a log axis. Every
# forest file reads this one list.
PMA_FOREST_RATIO_SM <- c("OR", "RR", "HR", "RoM", "IRR")

.forest_is_ratio <- function(sm) {
  !is.null(sm) && length(sm) >= 1L && !is.na(sm[1]) &&
    as.character(sm[1]) %in% PMA_FOREST_RATIO_SM
}

# Summary-diamond CIs on the TE scale: `overall`, a length-2 range or NULL,
# and `subgroups`, a list of length-2 ranges (one per stratum with a finite
# CI).
.forest_summary_spans <- function(meta_obj) {
  read_finite <- function(name) {
    if (!name %in% names(meta_obj)) return(numeric(0))
    suppressWarnings(as.numeric(meta_obj[[name]]))
  }
  draws <- function(flag) {
    value <- meta_obj[[flag]]
    is.null(value) || isTRUE(as.logical(value)[1])
  }
  models <- c(if (draws("random")) "random", if (draws("common")) "common")
  if (!length(models)) models <- c("random", "common")

  overall <- unlist(lapply(models, function(model) {
    c(read_finite(paste0("lower.", model)), read_finite(paste0("upper.", model)))
  }), use.names = FALSE)
  overall <- overall[is.finite(overall)]

  subgroups <- list()
  for (model in models) {
    lower <- read_finite(paste0("lower.", model, ".w"))
    upper <- read_finite(paste0("upper.", model, ".w"))
    if (!length(lower) || length(lower) != length(upper)) next
    for (i in seq_along(lower)) {
      if (is.finite(lower[i]) && is.finite(upper[i])) {
        subgroups[[length(subgroups) + 1L]] <- c(lower[i], upper[i])
      }
    }
  }
  list(overall = if (length(overall)) range(overall) else NULL,
       subgroups = subgroups)
}

# Widen `xlim` (on the plotted scale: exp() of TE for a ratio measure) to cover
# the overall diamond, then each subgroup diamond whose cover keeps the axis
# within PMA_FOREST_MAX_SUBGROUP_WIDENING times the width it had after the
# overall cover. Attribute "widened" is TRUE when anything moved, so a caller
# can re-snap the ends and tell the reader.
.cover_summary_xlim <- function(xlim, meta_obj, is_ratio = FALSE) {
  if (is.null(xlim) || length(xlim) != 2L || !all(is.finite(xlim)) ||
      xlim[1] >= xlim[2] || (isTRUE(is_ratio) && xlim[1] <= 0)) {
    return(xlim)
  }
  spans <- .forest_summary_spans(meta_obj)
  to_plot <- function(span) if (isTRUE(is_ratio)) exp(span) else span
  width <- function(limits) {
    if (isTRUE(is_ratio)) diff(log(limits)) else diff(limits)
  }
  usable <- function(span) {
    length(span) == 2L && all(is.finite(span)) && (!isTRUE(is_ratio) ||
                                                      all(span > 0))
  }
  cover <- function(limits, span) {
    c(min(limits[1], span[1]), max(limits[2], span[2]))
  }

  covered <- as.numeric(xlim)
  if (!is.null(spans$overall)) {
    overall <- to_plot(spans$overall)
    if (usable(overall)) covered <- cover(covered, overall)
  }
  max_width <- PMA_FOREST_MAX_SUBGROUP_WIDENING * width(covered)
  for (span in spans$subgroups) {
    span <- to_plot(span)
    if (!usable(span)) next
    candidate <- cover(covered, span)
    if (width(candidate) <= max_width) covered <- candidate
  }
  attr(covered, "widened") <- !isTRUE(all.equal(as.numeric(covered),
                                                as.numeric(xlim)))
  covered
}

# The x-range and ticks plot_forest() hands meta::forest(), from the range it
# derived or the caller typed: summary diamonds covered (above), then snapped
# -- to the log tick ladder for a ratio measure, to round steps for a linear
# range that had to widen. Attribute "widened" says whether the cover moved
# the range; the Shiny app reads it to tell the reader a typed range changed.
# Returns list(xlim, at, widened); `xlim` NULL passes through.
.forest_resolve_xlim <- function(xlim, meta_obj, auto_layout = TRUE) {
  if (is.null(xlim)) return(list(xlim = NULL, at = NULL, widened = FALSE))
  is_ratio <- .forest_is_ratio(.sm_of(meta_obj))
  covered <- .cover_summary_xlim(xlim, meta_obj, is_ratio = is_ratio)
  widened <- isTRUE(attr(covered, "widened"))
  covered <- as.numeric(covered)
  if (widened && !is_ratio) covered <- .snap_lin_xlim(covered)

  if (isTRUE(auto_layout) && is_ratio) {
    snapped <- .snap_log_xlim(covered)
    return(list(xlim = snapped, at = .nice_log_ticks(snapped),
                widened = widened))
  }
  at <- if (isTRUE(auto_layout) && !is_ratio) .nice_lin_ticks(covered) else NULL
  list(xlim = covered, at = at, widened = widened)
}
