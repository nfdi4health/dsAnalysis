test_that("internal_step_filename pads numbers below ten with a zero and keeps two-digit numbers", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(1, "first"), file.path("R", "01_first.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(9, "ninth"), file.path("R", "09_ninth.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(10, "tenth"), file.path("R", "10_tenth.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(99, "last"), file.path("R", "99_last.R"))
})

test_that("internal_step_filename collapses repeated underscores and strips leading and trailing ones", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(5, "_Data__Cleaning_"),
                             file.path("R", "05_data_cleaning.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(6, "...tidy up..."),
                             file.path("R", "06_tidy_up.R"))
})

test_that("internal_step_filename uses the slug \"step\" when the title is empty or has no alphanumeric characters", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(2, ""), file.path("R", "02_step.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(2, "   "), file.path("R", "02_step.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(7, "---!!!"), file.path("R", "07_step.R"))
})

test_that("internal_step_filename keeps digits of the title in the slug and gives the same name for 7 and 7L", {
  testthat::expect_identical(dsAnalysis:::internal_step_filename(8, "Cohort 2024"), file.path("R", "08_cohort_2024.R"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(7L, "model"), dsAnalysis:::internal_step_filename(7, "model"))
  testthat::expect_identical(dsAnalysis:::internal_step_filename(7L, "model"), file.path("R", "07_model.R"))
})

test_that("internal_step_filename errors when number is outside 1 to 99", {
  testthat::expect_error(dsAnalysis:::internal_step_filename(0, "zero"),
                         "'number' must be a whole number from 1 to 99.", fixed = TRUE)
  testthat::expect_error(dsAnalysis:::internal_step_filename(100, "hundred"),
                         "'number' must be a whole number from 1 to 99.", fixed = TRUE)
  testthat::expect_error(dsAnalysis:::internal_step_filename(-5, "negative"),
                         "'number' must be a whole number from 1 to 99.", fixed = TRUE)
})

test_that("internal_step_filename errors when number is not a whole number", {
  testthat::expect_error(dsAnalysis:::internal_step_filename(1.5, "half"),
                         "'number' must be a whole number from 1 to 99.", fixed = TRUE)
})

test_that("internal_step_filename errors when number is NA", {
  testthat::expect_error(dsAnalysis:::internal_step_filename(NA_real_, "missing"),
                         "'number' must be a whole number from 1 to 99.", fixed = TRUE)
})

test_that("internal_step_filename errors when number is not of length one", {
  testthat::expect_error(dsAnalysis:::internal_step_filename(c(1, 2), "two numbers"),
                         "'number' must be a whole number from 1 to 99.", fixed = TRUE)
  testthat::expect_error(dsAnalysis:::internal_step_filename(integer(0), "none"),
                         "'number' must be a whole number from 1 to 99.", fixed = TRUE)
})
