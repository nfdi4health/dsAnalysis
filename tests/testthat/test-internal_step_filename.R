test_that("internal_step_filename pads numbers below 10 with a zero and keeps two digits for 99", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(1, "Setup"), file.path("R", "01_setup.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(99, "Last"), file.path("R", "99_last.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(10, "Ten"), file.path("R", "10_ten.R"))
})

test_that("internal_step_filename falls back to 'step' for a title without letters or digits and for an empty title", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(4, "---"), file.path("R", "04_step.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(4, ""), file.path("R", "04_step.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(4, "   "), file.path("R", "04_step.R"))
})

test_that("internal_step_filename accepts a whole number given as a double and as a character number", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(5.0, "Title"), file.path("R", "05_title.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(5L, "Title"), file.path("R", "05_title.R"))
})

test_that("internal_step_filename rejects numbers outside 1 to 99, non-whole numbers, NA, NULL and vectors of length two with a message about a whole number from 1 to 99 and no call", {
  err <- testthat::expect_error(dsAnalysis:::internal_step_filename(0, "Title"))
  testthat::expect_match(err$message, "'number' must be a whole number from 1 to 99.", fixed = TRUE)
  testthat::expect_null(err$call)
  testthat::expect_error(dsAnalysis:::internal_step_filename(100, "Title"), "whole number from 1 to 99")
  testthat::expect_error(dsAnalysis:::internal_step_filename(2.5, "Title"), "whole number from 1 to 99")
  testthat::expect_error(dsAnalysis:::internal_step_filename(NA_integer_, "Title"), "whole number from 1 to 99")
  testthat::expect_error(dsAnalysis:::internal_step_filename(NULL, "Title"), "whole number from 1 to 99")
  testthat::expect_error(dsAnalysis:::internal_step_filename(c(1, 2), "Title"), "whole number from 1 to 99")
})

test_that("internal_step_filename returns a single character string of length one", {
  res <- dsAnalysis:::internal_step_filename(8, "Some title")
  testthat::expect_type(res, "character")
  testthat::expect_length(res, 1L)
  testthat::expect_identical(basename(res), "08_some_title.R")
  testthat::expect_identical(dirname(res), "R")
})

test_that("internal_step_filename replaces non-ASCII letters in the title with underscores", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(2, "Gr\u00f6\u00dfe"), file.path("R", "02_gr_e.R"))
})
