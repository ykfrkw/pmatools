# Forest accessibility and image density (R/plot_panels.R).
#
# pma_forest_a11y_table() is the "Show data as table" block under the Step 2
# and RoB-stratified forests; pma_render_trimmed() is what every plot image
# goes through, so its alt text and pixel density are checked here once.

library(testthat)

make_a11y_meta <- function() {
  meta::metabin(
    event.e = c(18, 14, 22), n.e = c(60, 45, 80),
    event.c = c(9, 6, 17),   n.c = c(58, 47, 78),
    studlab = c("A", "B", "C"), sm = "OR", method = "Inverse",
    common = FALSE, random = TRUE
  )
}

test_that("the data table is a collapsed, captioned table with header cells", {
  skip_if_not_installed("meta")
  html <- as.character(pma_forest_a11y_table(make_a11y_meta()))
  expect_match(html, "<details class=\"pma-forest-data\"", fixed = TRUE)
  expect_false(grepl("<details[^>]* open", html))
  expect_match(html, "<summary>Show data as table</summary>", fixed = TRUE)
  expect_match(html, "<caption>", fixed = TRUE)
  expect_match(html, "<th scope=\"col\">OR (95% CI)</th>", fixed = TRUE)
  expect_match(html, "<th scope=\"col\">Weight (%)</th>", fixed = TRUE)
  # Each study name heads its own row.
  expect_match(html, "<th scope=\"row\">A</th>", fixed = TRUE)
  expect_match(html, "<td>18/60</td>", fixed = TRUE)
})

test_that("the data table is absent when there is nothing to tabulate", {
  expect_null(pma_forest_a11y_table(NULL))
  expect_null(pma_forest_a11y_table(list()))
})

test_that("pma_render_trimmed renders at 2x and carries the alt text", {
  out <- pma_render_trimmed(function() graphics::plot(1:3),
                            width = 300, height = 200, res = 72,
                            alt = "Forest plot. 3 studies.")
  on.exit(unlink(out$src), add = TRUE)
  expect_identical(out$alt, "Forest plot. 3 studies.")
  expect_identical(out$width, "100%")
  # Read the PNG header's width without {magick}: bytes 17-20, big-endian.
  # Trimming shrinks the canvas and the border grows it again, so the upper
  # bound is the untrimmed 2x width plus the 2x border on both sides.
  header <- readBin(out$src, what = "raw", n = 24L)
  png_width <- sum(as.integer(header[17:20]) * 256^(3:0))
  expect_gt(png_width, 300)
  expect_lte(png_width, (300 + 2 * PMA_PLOT_BORDER_PX) * PMA_PLOT_PIXEL_RATIO)
})

test_that("pma_render_trimmed leaves alt off when none is given", {
  out <- pma_render_trimmed(function() graphics::plot(1), width = 100,
                            height = 100, res = 72)
  on.exit(unlink(out$src), add = TRUE)
  expect_null(out$alt)
})
