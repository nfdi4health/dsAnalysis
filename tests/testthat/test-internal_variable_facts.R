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

test_that("internal_variable_facts returns the pooled 5% and 95% quantiles of ds.quantileMean rounded to two decimals for a continuous variable", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  q <- NULL
  utils::capture.output(suppressMessages(q <- dsBaseClient::ds.quantileMean("D$LAB_TSC", type = "combine", datasources = conns)))
  res <- dsAnalysis:::internal_variable_facts("D$LAB_TSC", datasources = conns)
  testthat::expect_identical(res$range, round(unname(q[c("5%", "95%")]), 2))
})

test_that("internal_variable_facts reports a character variable as type other with NULL levels and NULL range", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  dsBaseClient::ds.asCharacter("D$GENDER", newobj = "gender_chr", datasources = conns)
  res <- dsAnalysis:::internal_variable_facts("gender_chr", datasources = conns)
  testthat::expect_identical(res$type, "other")
  testthat::expect_null(res$levels)
  testthat::expect_null(res$range)
})

test_that("internal_variable_facts rounds an integer variable's range to whole numbers of the pooled quantiles", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  dsBaseClient::ds.asInteger("D$LAB_TSC", newobj = "tsc_int", datasources = conns)
  q <- NULL
  utils::capture.output(suppressMessages(q <- dsBaseClient::ds.quantileMean("tsc_int", type = "combine", datasources = conns)))
  res <- dsAnalysis:::internal_variable_facts("tsc_int", datasources = conns)
  testthat::expect_identical(res$range, round(unname(q[c("5%", "95%")]), 0))
  testthat::expect_null(names(res$range))
})

test_that("internal_variable_facts gives no messages and prints nothing for a categorical variable and returns both GENDER levels", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  printed <- utils::capture.output(testthat::expect_no_message(res <- dsAnalysis:::internal_variable_facts("D$GENDER", datasources = conns)))
  testthat::expect_identical(printed, character(0))
  testthat::expect_identical(res$type, "categorical")
  testthat::expect_length(res$levels, 2L)
})

test_that("internal_variable_facts returns the same two levels for a single server as for all three servers", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  one <- dsAnalysis:::internal_variable_facts("D$GENDER", datasources = conns[1])
  all3 <- dsAnalysis:::internal_variable_facts("D$GENDER", datasources = conns)
  testthat::expect_identical(one$type, "categorical")
  testthat::expect_identical(sort(as.character(one$levels)), c("0", "1"))
  testthat::expect_identical(sort(as.character(all3$levels)), sort(as.character(one$levels)))
  testthat::expect_null(one$range)
})

test_that("internal_variable_facts returns a three-element list with type other for an unknown variable without printing or messaging", {
  setup <- local_cnsim_project()
  conns <- setup$conns
  printed <- utils::capture.output(res <- dsAnalysis:::internal_variable_facts("D$NOPE", datasources = conns))
  testthat::expect_identical(printed, character(0))
  testthat::expect_length(res, 3L)
  testthat::expect_identical(names(res), c("type", "levels", "range"))
  testthat::expect_identical(res$type, "other")
})
