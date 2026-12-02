# test-forest_accessibility.R - the forest said in words (R/forest_accessibility.R)
#
# The alt text and the study table are what a screen-reader user gets instead
# of the picture, so each must carry the numbers the forest prints.

library(testthat)

skip_if_not_installed("meta")

make_a11y_metabin <- function() {
  meta::metabin(
    event.e = c(18, 14, 22), n.e = c(60, 45, 80),
    event.c = c(9, 6, 17),   n.c = c(58, 47, 78),
    studlab = c("A", "B", "C"), sm = "OR", method = "Inverse",
    common = FALSE, random = TRUE,
    method.tau = "REML", method.random.ci = "HK"
  )
}

test_that("alt text names k, the pooled estimate with its CI, and heterogeneity", {
  alt <- .forest_alt_text(make_a11y_metabin(), title = "Depression response")
  expect_match(alt, "Forest plot: Depression response.", fixed = TRUE)
  expect_match(alt, "3 studies", fixed = TRUE)
  expect_match(alt, "odds ratio (OR)", fixed = TRUE)
  expect_match(alt, "Pooled OR 1.92 (95% CI 0.68 to 5.45)", fixed = TRUE)
  expect_match(alt, "I-squared 0%", fixed = TRUE)
  expect_match(alt, "prediction interval 0.64 to 5.77", fixed = TRUE)
})

test_that("alt text of the stratified forest lists each subgroup's pool", {
  m_sg <- .rob_subgroup_meta(make_a11y_metabin(), c("low", "low", "high"), "low")
  alt <- .forest_alt_text(m_sg)
  expect_match(alt, "Subgroups by Risk of bias (as analysed)", fixed = TRUE)
  expect_match(alt, "Low risk of bias, 2 studies, OR 2.62 (0.45 to 15.11)",
               fixed = TRUE)
  expect_match(alt, "High risk of bias, 1 study, OR 1.36 (0.66 to 2.82)",
               fixed = TRUE)
  expect_match(alt, "Test for subgroup differences p = 0.098", fixed = TRUE)
})

test_that("the study table carries arm data, effect with CI, and weights", {
  m_sg <- .rob_subgroup_meta(make_a11y_metabin(), c("low", "low", "high"), "low")
  table <- .forest_study_table(m_sg)
  expect_identical(table$Study, c("A", "B", "C"))
  expect_identical(table[["Risk of bias (as analysed)"]],
                   c("Low risk of bias", "Low risk of bias", "High risk of bias"))
  expect_identical(table[["Intervention events/N"]], c("18/60", "14/45", "22/80"))
  expect_identical(table[["Control events/N"]], c("9/58", "6/47", "17/78"))
  expect_identical(table[["OR (95% CI)"]][1], "2.33 (0.95 to 5.74)")
  expect_equal(sum(as.numeric(table[["Weight (%)"]])), 100, tolerance = 0.2)
})

test_that("a continuous outcome tabulates mean (SD), N per arm", {
  m <- meta::metacont(n.e = c(40, 40), mean.e = c(10, 11), sd.e = c(3, 3),
                      n.c = c(40, 40), mean.c = c(12, 12), sd.c = c(3, 3),
                      studlab = c("S1", "S2"), sm = "MD")
  table <- .forest_study_table(m)
  expect_identical(table[["Intervention mean (SD), N"]],
                   c("10.0 (3.0), 40", "11.0 (3.0), 40"))
  expect_identical(table[["MD (95% CI)"]][1], "-2.00 (-3.31 to -0.69)")
  expect_match(.forest_alt_text(m), "mean difference (MD)", fixed = TRUE)
})

test_that("a p-value below 0.001 is written as p < 0.001", {
  expect_identical(.a11y_p(0.00001), "p < 0.001")
  expect_identical(.a11y_p(0.0979), "p = 0.098")
})

test_that("a non-meta object degrades to a bare description", {
  expect_identical(.forest_alt_text(list()), "Forest plot.")
  expect_identical(nrow(.forest_study_table(list())), 0L)
})
