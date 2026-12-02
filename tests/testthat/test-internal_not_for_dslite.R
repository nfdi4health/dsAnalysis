test_that("internal_not_for_dslite names resourcer", {
  testthat::expect_true("resourcer" %in% dsAnalysis:::internal_not_for_dslite())
  testthat::expect_type(dsAnalysis:::internal_not_for_dslite(), "character")
})
