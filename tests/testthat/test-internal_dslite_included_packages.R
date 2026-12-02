test_that("internal_dslite_included_packages returns character(0) when the config code has no include argument", {
  codelines <- c("srv <- DSLite::newDSLiteServer(tables = tbls,",
                 "                               config = DSLite::defaultDSConfiguration())")
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1:2)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, character(0))
})

test_that("internal_dslite_included_packages returns both package names of include = c(\"dsBase\", \"dsMediation\") on one line", {
  codelines <- "config = DSLite::defaultDSConfiguration(include = c(\"dsBase\", \"dsMediation\"))"
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1L)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, c("dsBase", "dsMediation"))
})

test_that("internal_dslite_included_packages returns a length-one character vector for a single included package", {
  codelines <- "config = DSLite::defaultDSConfiguration(include = c(\"dsBase\"))"
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1L)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, "dsBase")
  testthat::expect_length(res, 1L)
})

test_that("internal_dslite_included_packages finds packages when the include = c(...) call is spread over three code lines", {
  codelines <- c("  config = DSLite::defaultDSConfiguration(include = c(",
                 "    \"dsBase\",",
                 "    \"dsMediation\"))")
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1:3)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, c("dsBase", "dsMediation"))
})

test_that("internal_dslite_included_packages ignores include = c(...) on lines that internal_dslite_config_lines does not report", {
  codelines <- c("config = DSLite::defaultDSConfiguration(include = c(\"dsBase\"))",
                 "other = DSLite::defaultDSConfiguration(include = c(\"dsOther\"))")
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1L)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, "dsBase")
})

test_that("internal_dslite_included_packages tolerates extra spaces around the equals sign and inside c()", {
  codelines <- "config = DSLite::defaultDSConfiguration(include   =   c( \"dsBase\" , \"dsStat\" ))"
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1L)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, c("dsBase", "dsStat"))
})

test_that("internal_dslite_included_packages returns character(0) for include = \"dsBase\" given without c()", {
  codelines <- "config = DSLite::defaultDSConfiguration(include = \"dsBase\")"
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1L)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, character(0))
})

test_that("internal_dslite_included_packages returns character(0) when internal_dslite_config_lines reports no config lines at all", {
  codelines <- c("x <- 1", "y <- 2")
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) integer(0))
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, character(0))
})

test_that("internal_dslite_included_packages uses only the first include = c(...) when the config lines contain two of them", {
  codelines <- c("cfg1 <- DSLite::defaultDSConfiguration(include = c(\"dsBase\"))",
                 "cfg2 <- DSLite::defaultDSConfiguration(include = c(\"dsMediation\"))")
  testthat::local_mocked_bindings(internal_dslite_config_lines = function(codelines) 1:2)
  res <- dsAnalysis:::internal_dslite_included_packages(codelines)
  testthat::expect_identical(res, "dsBase")
})
