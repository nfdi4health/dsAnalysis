test_that("internal_not_for_dslite names resourcer", {
  testthat::expect_true("resourcer" %in% dsAnalysis:::internal_not_for_dslite())
  testthat::expect_type(dsAnalysis:::internal_not_for_dslite(), "character")
})

test_that("internal_not_for_dslite returns exactly the single element \"resourcer\" and takes no arguments", {
  res <- dsAnalysis:::internal_not_for_dslite()
  testthat::expect_identical(res, "resourcer")
  testthat::expect_length(res, 1L)
  testthat::expect_null(names(res))
  testthat::expect_length(formals(dsAnalysis:::internal_not_for_dslite), 0L)
})

test_that("internal_not_for_dslite errors when called with an argument", {
  testthat::expect_error(dsAnalysis:::internal_not_for_dslite("dsBase"), "unused argument")
})

test_that("internal_not_for_dslite returns the same value on repeated calls and does not touch the working directory", {
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp)
  before <- list.files(tmp, all.files = TRUE, recursive = TRUE, no.. = TRUE)
  first <- dsAnalysis:::internal_not_for_dslite()
  second <- dsAnalysis:::internal_not_for_dslite()
  testthat::expect_identical(first, second)
  testthat::expect_identical(first, "resourcer")
  testthat::expect_identical(list.files(tmp, all.files = TRUE, recursive = TRUE, no.. = TRUE), before)
  testthat::expect_length(list.files(tmp, all.files = TRUE, recursive = TRUE, no.. = TRUE), 0L)
})
