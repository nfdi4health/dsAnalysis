test_that("internal_dslite_step_line errors naming the missing marker when the step marker is absent", {
  codelines <- c("#### Step 1: Loading necessary libraries", "library(DSLite)")
  testthat::expect_error(dsAnalysis:::internal_dslite_step_line(codelines, 3),
                         "Could not find the line '#### Step 3: Defining the server-side data in a new dslite server' in 01_DSLite_Setup.R. Please don't edit the step markers.",
                         fixed = TRUE)
})

test_that("internal_dslite_step_line errors when the step marker occurs more than once", {
  codelines <- c("#### Step 5: Building the logindata object", "x <- 1", "#### Step 5: Building the logindata object")
  testthat::expect_error(dsAnalysis:::internal_dslite_step_line(codelines, 5),
                         "Could not find the line '#### Step 5: Building the logindata object'",
                         fixed = TRUE)
})

test_that("internal_dslite_step_line errors for an empty character vector of codelines", {
  testthat::expect_error(dsAnalysis:::internal_dslite_step_line(character(0), 1),
                         "Could not find the line '#### Step 1: Loading necessary libraries'",
                         fixed = TRUE)
})

test_that("internal_dslite_step_line errors with an NA marker name when step is out of range", {
  codelines <- c("#### Step 1: Loading necessary libraries")
  testthat::expect_error(dsAnalysis:::internal_dslite_step_line(codelines, 8),
                         "Could not find the line 'NA' in 01_DSLite_Setup.R.",
                         fixed = TRUE)
})

test_that("internal_dslite_step_line requires an exact match and errors on markers with trailing whitespace or different case", {
  codelines <- c("#### Step 2: Import of mock data files ", "#### step 6: Login to the different DSLite Servers")
  testthat::expect_error(dsAnalysis:::internal_dslite_step_line(codelines, 2),
                         "Could not find the line '#### Step 2: Import of mock data files'",
                         fixed = TRUE)
  testthat::expect_error(dsAnalysis:::internal_dslite_step_line(codelines, 6),
                         "Could not find the line '#### Step 6: Login to the different DSLite Servers'",
                         fixed = TRUE)
})

test_that("internal_dslite_step_line raises its error without a call context", {
  err <- testthat::expect_error(dsAnalysis:::internal_dslite_step_line(c("a", "b"), 4))
  testthat::expect_null(conditionCall(err))
  testthat::expect_true(grepl("#### Step 4: Defining the server-side settings", conditionMessage(err), fixed = TRUE))
})

test_that("internal_dslite_step_line returns the exact line number of each of the seven step markers", {
  codelines <- c("#### Step 1: Loading necessary libraries",
                 "library(DSLite)",
                 "#### Step 2: Import of mock data files",
                 "sim1 <- read.csv('mock_data/sim1.csv')",
                 "#### Step 3: Defining the server-side data in a new dslite server",
                 "#### Step 4: Defining the server-side settings",
                 "",
                 "#### Step 5: Building the logindata object",
                 "#### Step 6: Login to the different DSLite Servers",
                 "x <- 1",
                 "#### Step 7: Cleaning the environment")
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 1), 1L)
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 2), 3L)
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 3), 5L)
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 4), 6L)
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 5), 8L)
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 6), 9L)
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 7), 11L)
})

test_that("internal_dslite_step_line returns the line of the exact match when other lines only contain the marker as a substring", {
  codelines <- c("# #### Step 2: Import of mock data files",
                 "#### Step 2: Import of mock data files (edited)",
                 "#### Step 2: Import of mock data files",
                 " #### Step 2: Import of mock data files")
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 2), 3L)
})

test_that("internal_dslite_step_line ignores NA entries in codelines and returns the marker's line", {
  codelines <- c(NA_character_, "library(DSLite)", "#### Step 7: Cleaning the environment", NA_character_)
  testthat::expect_identical(dsAnalysis:::internal_dslite_step_line(codelines, 7), 3L)
})

test_that("internal_dslite_step_line errors with an empty marker name when step is 0", {
  codelines <- c("#### Step 1: Loading necessary libraries", "library(DSLite)")
  testthat::expect_error(dsAnalysis:::internal_dslite_step_line(codelines, 0),
                         "Could not find the line '' in 01_DSLite_Setup.R. Please don't edit the step markers.",
                         fixed = TRUE)
})
