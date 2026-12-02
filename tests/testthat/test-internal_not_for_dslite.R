test_that("internal_not_for_dslite names resourcer", {
  testthat::expect_true("resourcer" %in% dsAnalysis:::internal_not_for_dslite())
  testthat::expect_type(dsAnalysis:::internal_not_for_dslite(), "character")
})

test_that("internal_not_for_dslite returns exactly the single element \"resourcer\" with no names or NA", {
  excluded <- dsAnalysis:::internal_not_for_dslite()
  testthat::expect_identical(excluded, "resourcer")
  testthat::expect_length(excluded, 1L)
  testthat::expect_null(names(excluded))
  testthat::expect_false(anyNA(excluded))
})

test_that("internal_not_for_dslite takes no arguments and errors when given one", {
  testthat::expect_length(formals(dsAnalysis:::internal_not_for_dslite), 0L)
  testthat::expect_error(dsAnalysis:::internal_not_for_dslite("dsBase"))
})
