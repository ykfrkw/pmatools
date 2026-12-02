# test-forest_layout.R - the layout every forest is drawn with (R/forest_layout.R)
#
# The defect these guard against was reported from a screenshot of the
# RoB-stratified forest: three studies, OR, REML + Hartung-Knapp, two strata.
# The heterogeneity p-value printed on top of the tick labels, the Favors row
# crowded the ticks, the pooled rows were set larger than the study rows, and
# the low-RoB diamond (CI to 15.11) ran off an axis ending at 10 without an
# arrow. The drawing is a grid device whose positions cannot be read back, so
# the tests assert the arguments meta::forest() receives and the pure helpers
# that compute them.

library(testthat)

skip_if_not_installed("meta")

make_repro_meta <- function() {
  meta::metabin(
    event.e = c(18, 14, 22), n.e = c(60, 45, 80),
    event.c = c(9, 6, 17),   n.c = c(58, 47, 78),
    studlab = c("A", "B", "C"), sm = "OR", method = "Inverse",
    common = FALSE, random = TRUE,
    method.tau = "REML", method.random.ci = "HK"
  )
}
REPRO_ROB <- c("low", "low", "high")

# Arguments of the last meta::forest() call made while running `code`.
capture_forest_args <- function(code) {
  seen <- NULL
  with_null_device(
    testthat::with_mocked_bindings(
      code,
      forest = function(...) { seen <<- list(...); invisible(NULL) },
      .package = "meta"
    )
  )
  seen
}

# Depth of the band under the axis, in rows: what .auto_addrow_below() must
# clear. Recomputed from the constants so the test states the geometry rather
# than restating the function.
band_rows <- function(has_favors, has_xlab) {
  lowest <- if (has_xlab) PMA_FOREST_FAVORS_LINES + 1 else if (has_favors)
    PMA_FOREST_FAVORS_LINES else PMA_FOREST_TICK_LABEL_LINES
  lowest + PMA_FOREST_HALF_GLYPH
}

test_that(".auto_addrow_below clears the tick labels, Favors row and xlab", {
  for (has_favors in c(FALSE, TRUE)) for (has_xlab in c(FALSE, TRUE)) {
    rows <- .auto_addrow_below(has_favors = has_favors, has_xlab = has_xlab)
    # The first statistics line is centred in its row, so its glyph top sits
    # this far below the row's top edge.
    glyph_offset <- (1 - 2 * PMA_FOREST_HALF_GLYPH *
                       PMA_FOREST_STATS_FONTSIZE / PMA_FOREST_FONTSIZE) / 2
    expect_gte(rows + glyph_offset,
               band_rows(has_favors, has_xlab) + PMA_FOREST_CLEARANCE_LINES)
    # ...and is the fewest rows that do.
    expect_lt(rows - 1 + glyph_offset,
              band_rows(has_favors, has_xlab) + PMA_FOREST_CLEARANCE_LINES)
  }
})

test_that(".resolve_addrow_below never goes under the minimum", {
  minimum <- .auto_addrow_below(has_favors = TRUE)
  expect_identical(.resolve_addrow_below(0, has_favors = TRUE), minimum)
  expect_identical(.resolve_addrow_below(NULL, has_favors = TRUE), minimum)
  expect_identical(.resolve_addrow_below(NA, has_favors = TRUE), minimum)
  expect_identical(.resolve_addrow_below(-2, has_favors = TRUE), minimum)
  expect_identical(.resolve_addrow_below(minimum + 2, has_favors = TRUE),
                   minimum + 2L)
})

test_that("a row is exactly one label line, so the Favors row cannot drift", {
  # {meta} sizes rows in `spacing` device lines but places the Favors labels
  # in lines of fs.lr; the two only stay locked together when they are equal.
  for (pointsize in c(10, 12, 14)) {
    grDevices::pdf(NULL, pointsize = pointsize)
    style <- .forest_style_args()
    grDevices::dev.off()
    expect_equal(style$spacing * pointsize, style$fs.lr)
  }
})

test_that("the repro RoB forest gets enough rows below and balanced fonts", {
  args <- capture_forest_args(plot_forest_rob(
    make_repro_meta(), rob = REPRO_ROB, some_concerns_as = "low",
    show_n = TRUE, show_events = TRUE,
    favors_left = "Favors control", favors_right = "Favors intervention",
    addrow_below = 0))   # the Shiny panel's default

  # Two statistics lines (heterogeneity + subgroup test) under an axis band
  # that carries Favors labels.
  expect_gte(args$addrows.below.overall,
             ceiling(band_rows(has_favors = TRUE, has_xlab = FALSE)))
  expect_identical(args$addrows.below.overall,
                   .auto_addrow_below(has_favors = TRUE))

  # Pooled rows bold but the same size as the study rows; the per-row fonts
  # all follow `fontsize`, which is the study size.
  expect_identical(args$fontsize, PMA_FOREST_FONTSIZE)
  expect_identical(args$fs.study, PMA_FOREST_FONTSIZE)
  expect_null(args$fs.random)            # inherits fontsize
  expect_identical(args$fs.axis, args$fs.lr)
  expect_lte(args$fs.hetstat, args$fontsize)
})

test_that("the repro RoB forest's axis shows every pooled diamond whole", {
  m <- make_repro_meta()
  m_sg <- .rob_subgroup_meta(m, REPRO_ROB, "low")
  upper_low_rob <- exp(m_sg$upper.random.w[["Low risk of bias"]])
  expect_gt(upper_low_rob, 15)   # the 2.62 [0.45; 15.11] diamond

  auto <- capture_forest_args(plot_forest_rob(m, rob = REPRO_ROB,
                                              some_concerns_as = "low"))
  expect_gte(auto$xlim[2], upper_low_rob)
  expect_lte(auto$xlim[1], exp(min(m_sg$lower.random.w)))

  # A caller range is widened too: {meta} would clip the diamond silently.
  typed <- capture_forest_args(plot_forest_rob(m, rob = REPRO_ROB,
                                               some_concerns_as = "low",
                                               xlim = c(0.3, 10)))
  expect_gte(typed$xlim[2], upper_low_rob)
  expect_true(all(typed$at >= typed$xlim[1] & typed$at <= typed$xlim[2]))
})

test_that(".cover_summary_xlim reports whether it had to widen", {
  m <- make_repro_meta()
  covered <- .cover_summary_xlim(c(0.01, 100), m, is_ratio = TRUE)
  expect_false(attr(covered, "widened"))
  widened <- .cover_summary_xlim(c(1.5, 2), m, is_ratio = TRUE)
  expect_true(attr(widened, "widened"))
  expect_lte(widened[1], exp(m$lower.random))
  expect_gte(widened[2], exp(m$upper.random))
  # Unusable limits pass through untouched.
  expect_null(.cover_summary_xlim(NULL, m))
  expect_identical(.cover_summary_xlim(c(2, 1), m), c(2, 1))
})

test_that(".nice_log_ticks thins a wide axis but keeps 1 and both ends", {
  ticks <- .nice_log_ticks(c(0.2, 50))
  expect_lte(length(ticks), PMA_FOREST_MAX_LOG_TICKS)
  expect_true(all(c(0.2, 1, 50) %in% ticks))
  wide <- .nice_log_ticks(c(0.001, 1000))
  expect_lte(length(wide), PMA_FOREST_MAX_LOG_TICKS + 1L)
  expect_true(all(c(0.001, 1, 1000) %in% wide))
  # A narrow axis keeps the full ladder.
  expect_identical(.nice_log_ticks(c(0.5, 5)), c(0.5, 1, 2, 5))
})

test_that("every other forest is drawn with the same fonts and row height", {
  m <- make_repro_meta()
  reference <- capture_forest_args(plot_forest(m))
  missing_df <- data.frame(studlab = "Unpublished", n = 50,
                           results_known = "Not measured")
  pubias <- capture_forest_args(
    plot_forest_pubias_subgroup(m, missing_df, favors_left = "Favors control"))
  trimfill <- capture_forest_args(plot_trimfill_forest(m))
  for (args in list(pubias, trimfill)) {
    expect_identical(args$fontsize, reference$fontsize)
    expect_identical(args$spacing, reference$spacing)
    expect_identical(args$fs.lr, reference$fs.lr)
  }
  expect_gte(trimfill$addrows.below.overall, .auto_addrow_below())
})

# ---- A subgroup diamond may not wreck the axis (review D2) ------------------
# A two-study high-RoB stratum under Hartung-Knapp has a CI of about 1e-8 to
# 2e8. Covering it took the axis to 0.001-1000, collapsed every study CI to a
# dot and still clipped the diamond; .snap_log_xlim() warned on the way.
make_hk_two_study_stratum <- function() {
  meta::metabin(
    event.e = c(18, 14, 22, 20, 30, 5), n.e = c(60, 45, 80, 70, 60, 60),
    event.c = c(9, 6, 17, 15, 8, 12),   n.c = c(58, 47, 78, 72, 62, 58),
    studlab = LETTERS[1:6], sm = "OR", common = FALSE,
    method.tau = "REML", method.random.ci = "HK")
}
HK_ROB <- c("low", "low", "low", "low", "high", "high")

test_that("an exploding subgroup CI leaves the ratio axis alone, silently", {
  m <- make_hk_two_study_stratum()
  m_sg <- .rob_subgroup_meta(m, HK_ROB, "low")
  expect_gt(exp(m_sg$upper.random.w[["High risk of bias"]]), 1e4)

  args <- NULL
  expect_no_warning(args <- capture_forest_args(
    plot_forest_rob(m, rob = HK_ROB, some_concerns_as = "low")))
  # The studies' own range sets the axis; the overall diamond is on it.
  expect_lte(diff(log(args$xlim)), log(1000))
  expect_lte(args$xlim[1], exp(m_sg$lower.random))
  expect_gte(args$xlim[2], exp(m_sg$upper.random))
})

test_that("an exploding subgroup CI leaves a linear axis near the studies", {
  m <- meta::metacont(
    n.e = rep(30, 6), mean.e = c(10, 11, 9, 12, 8, 14), sd.e = rep(4, 6),
    n.c = rep(30, 6), mean.c = c(12, 12, 13, 12.5, 13, 11), sd.c = rep(4, 6),
    studlab = paste0("S", 1:6), sm = "MD", common = FALSE,
    method.random.ci = "HK")
  m_sg <- .rob_subgroup_meta(m, HK_ROB, "low")
  expect_gt(m_sg$upper.random.w[["High risk of bias"]], 40)

  args <- capture_forest_args(plot_forest_rob(m, rob = HK_ROB,
                                              some_concerns_as = "low"))
  study_range <- range(c(m$lower, m$upper))
  expect_lte(diff(args$xlim), 3 * diff(study_range))
  expect_lte(args$xlim[1], m_sg$lower.random)
  expect_gte(args$xlim[2], m_sg$upper.random)
})

test_that(".cover_summary_xlim always covers the overall diamond", {
  m <- make_repro_meta()
  covered <- .cover_summary_xlim(c(2, 2.1), m, is_ratio = TRUE)
  expect_lte(covered[1], exp(m$lower.random))
  expect_gte(covered[2], exp(m$upper.random))
})

test_that(".snap_log_xlim clamps to the ladder without warning", {
  expect_no_warning(snapped <- .snap_log_xlim(c(0.0004, 7873)))
  expect_identical(snapped, c(0.001, 1000))
  expect_no_warning(high <- .snap_log_xlim(c(2000, 5000)))
  expect_identical(high, c(500, 1000))
  expect_no_warning(low <- .snap_log_xlim(c(1e-6, 1e-5)))
  expect_identical(low, c(0.001, 0.002))
})

test_that(".forest_xlim_note speaks only when a typed range widened", {
  m <- make_repro_meta()
  expect_null(.forest_xlim_note(m, c(0.1, 10)))
  expect_null(.forest_xlim_note(m, NULL))
  note <- .forest_xlim_note(m, c(1.5, 2))
  expect_match(note, "widened from 1.5 to 2", fixed = TRUE)
  expect_match(note, "pooled estimate is not clipped", fixed = TRUE)
})

test_that("the forest files share one list of ratio measures", {
  expect_true(.forest_is_ratio("OR"))
  expect_true(.forest_is_ratio("RoM"))
  expect_false(.forest_is_ratio("MD"))
  expect_false(.forest_is_ratio(NULL))
  expect_false(.forest_is_ratio(NA_character_))
})

test_that("a pass-through argument replaces the default instead of duplicating it", {
  args <- capture_forest_args(plot_forest(make_repro_meta(), spacing = 1.3,
                                          fs.study = 8))
  expect_identical(args$spacing, 1.3)
  expect_identical(args$fs.study, 8)
  expect_identical(sum(names(args) == "spacing"), 1L)
})
