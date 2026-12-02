test_that("internal_variable_facts reports a factor variable as categorical with its levels and a NULL range", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  res <- dsAnalysis:::internal_variable_facts("D$GENDER", datasources = conns)
  testthat::expect_identical(res$type, "categorical")
  testthat::expect_identical(sort(as.character(res$levels)), c("0", "1"))
  testthat::expect_null(res$range)
  testthat::expect_identical(names(res), c("type", "levels", "range"))
})

test_that("internal_variable_facts reports a numeric variable as continuous with a two-decimal 25%/75% range and no levels", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  res <- dsAnalysis:::internal_variable_facts("D$LAB_TSC", datasources = conns)
  testthat::expect_identical(res$type, "continuous")
  testthat::expect_null(res$levels)
  testthat::expect_length(res$range, 2L)
  testthat::expect_type(res$range, "double")
  testthat::expect_true(res$range[1] < res$range[2])
  testthat::expect_equal(res$range, round(res$range, 2))
  testthat::expect_null(names(res$range))
})

test_that("internal_variable_facts reports an unknown variable as type other with NULL levels and NULL range", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  res <- dsAnalysis:::internal_variable_facts("D$NOT_A_VARIABLE", datasources = conns)
  testthat::expect_identical(res$type, "other")
  testthat::expect_null(res$levels)
  testthat::expect_null(res$range)
})

test_that("internal_variable_facts reports a data.frame as type other with NULL levels and NULL range", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  res <- dsAnalysis:::internal_variable_facts("D", datasources = conns)
  testthat::expect_identical(res$type, "other")
  testthat::expect_null(res$levels)
  testthat::expect_null(res$range)
})

test_that("internal_variable_facts uses only the given connections and returns the same type for a single server as for all three", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  one <- dsAnalysis:::internal_variable_facts("D$LAB_TSC", datasources = conns[1])
  all3 <- dsAnalysis:::internal_variable_facts("D$LAB_TSC", datasources = conns)
  testthat::expect_identical(one$type, "continuous")
  testthat::expect_identical(all3$type, "continuous")
  testthat::expect_length(one$range, 2L)
  testthat::expect_false(identical(one$range, all3$range))
})

test_that("internal_variable_facts reports an integer variable as integer with a whole-number range", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  dsBaseClient::ds.asInteger("D$LAB_TSC", newobj = "tsc_int", datasources = conns)
  res <- dsAnalysis:::internal_variable_facts("tsc_int", datasources = conns)
  testthat::expect_identical(res$type, "integer")
  testthat::expect_null(res$levels)
  testthat::expect_length(res$range, 2L)
  testthat::expect_equal(res$range, round(res$range))
  testthat::expect_true(res$range[1] < res$range[2])
})

test_that("internal_variable_facts prints nothing when describing a continuous variable", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  printed <- utils::capture.output(res <- dsAnalysis:::internal_variable_facts("D$LAB_TSC", datasources = conns))
  testthat::expect_identical(printed, character(0))
  testthat::expect_identical(res$type, "continuous")
})

test_that("internal_variable_facts gives no messages when describing a continuous variable", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  testthat::expect_no_message(res <- dsAnalysis:::internal_variable_facts("D$LAB_TSC", datasources = conns))
  testthat::expect_identical(res$type, "continuous")
})

test_that("internal_variable_facts returns the pooled 25% and 75% quantiles of ds.quantileMean as the range of a continuous variable", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  quantiles <- NULL
  utils::capture.output(quantiles <- suppressMessages(dsBaseClient::ds.quantileMean("D$LAB_TSC", type = "combine", datasources = conns)))
  res <- dsAnalysis:::internal_variable_facts("D$LAB_TSC", datasources = conns)
  testthat::expect_identical(res$range, round(unname(quantiles[c("25%", "75%")]), 2))
  testthat::expect_false(isTRUE(all.equal(res$range, round(unname(quantiles[c("5%", "95%")]), 2))))
  testthat::expect_true(res$range[1] > round(unname(quantiles["5%"]), 2))
  testthat::expect_true(res$range[2] < round(unname(quantiles["95%"]), 2))
})

test_that("internal_variable_facts returns the rounded pooled quartiles of an integer variable as whole numbers equal to the unrounded quartiles rounded", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  dsBaseClient::ds.asInteger("D$LAB_TSC", newobj = "tsc_int", datasources = conns)
  quantiles <- NULL
  utils::capture.output(quantiles <- suppressMessages(dsBaseClient::ds.quantileMean("tsc_int", type = "combine", datasources = conns)))
  res <- dsAnalysis:::internal_variable_facts("tsc_int", datasources = conns)
  testthat::expect_identical(res$range, round(unname(quantiles[c("25%", "75%")]), 0))
  testthat::expect_identical(res$range, round(res$range))
  testthat::expect_length(res$range, 2L)
})

test_that("internal_variable_facts returns a three-element list with type other and no levels or range for a character variable", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  dsBaseClient::ds.asCharacter("D$GENDER", newobj = "gender_chr", datasources = conns)
  res <- dsAnalysis:::internal_variable_facts("gender_chr", datasources = conns)
  testthat::expect_identical(res$type, "other")
  testthat::expect_null(res$levels)
  testthat::expect_null(res$range)
  testthat::expect_identical(names(res), c("type", "levels", "range"))
})

test_that("internal_variable_facts returns the levels of a factor as a character vector of the two CNSIM gender codes without duplicates", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  res <- dsAnalysis:::internal_variable_facts("D$GENDER", datasources = conns)
  testthat::expect_identical(res$type, "categorical")
  testthat::expect_type(res$levels, "character")
  testthat::expect_length(res$levels, 2L)
  testthat::expect_identical(anyDuplicated(res$levels), 0L)
  testthat::expect_setequal(res$levels, c("0", "1"))
})

test_that("internal_variable_facts describes a factor created from a numeric variable as categorical with all three of its levels", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  dsBaseClient::ds.asFactor("D$PM_BMI_CATEGORICAL", newobj.name = "bmi_fac", datasources = conns)
  res <- dsAnalysis:::internal_variable_facts("bmi_fac", datasources = conns)
  testthat::expect_identical(res$type, "categorical")
  testthat::expect_setequal(as.character(res$levels), c("1", "2", "3"))
  testthat::expect_null(res$range)
})

test_that("internal_variable_facts gives no messages and prints nothing when describing a factor variable", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  testthat::expect_no_message(printed <- utils::capture.output(res <- dsAnalysis:::internal_variable_facts("D$GENDER", datasources = conns)))
  testthat::expect_identical(printed, character(0))
  testthat::expect_identical(res$type, "categorical")
})
