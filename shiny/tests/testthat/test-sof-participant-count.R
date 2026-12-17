# Summary of Findings participant total (R/sof_table.R .total_n()).
#
# A trial that did not report the outcome stays in the data set so the app can
# show missing evidence, and {meta} keeps its arm sizes in n.e / n.c with
# TE = NA. The SoF "No. of participants" column once summed every row: 4,808
# for the bundled CBT-I depression-response data instead of the 4,762
# participants of the 17 pooled trials (the 46 extra belong to Lopez2019).

library(testthat)

.sof_count_sample <- local({
  cands <- c(file.path(PMA_APP_ROOT, "_pmatools_inst", "extdata",
                       "cbti_depression.csv"),
             file.path(dirname(PMA_APP_ROOT), "inst", "extdata",
                       "cbti_depression.csv"))
  hit <- Filter(file.exists, cands)
  if (length(hit)) hit[[1L]] else NA_character_
})

test_that("the app's SoF participant total counts only the 17 pooled trials", {
  skip_if_not_installed("meta")
  pkg <- pma_vendored_pkg()
  skip_if(is.null(pkg), "no staged bundle: run Rscript shiny/stage_bundle.R")
  skip_if(is.na(.sof_count_sample), "no sample dataset in this checkout")
  data <- pkg$ingest_data(utils::read.csv(.sof_count_sample), format = "long")
  ma <- suppressWarnings(pkg$run_ma(data, outcome_type = "binary", sm = "OR",
                                    experimental_label = "CBT-I",
                                    control_label = "Control"))
  expect_equal(ma$k, 17L)
  expect_equal(length(ma$studlab), 18L)
  expect_equal(pkg$.total_n(ma), 4762)
})
