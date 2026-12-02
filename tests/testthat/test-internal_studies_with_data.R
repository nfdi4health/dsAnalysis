test_that("internal_studies_with_data returns only the name of the single server given in datasources", {
  setup <- local_cnsim_project()
  res <- dsAnalysis:::internal_studies_with_data("D$LAB_TSC", setup$conns[2])
  testthat::expect_identical(res, "sim2")
  testthat::expect_length(res, 1L)
})

test_that("internal_studies_with_data keeps the order of names(datasources) for a reordered subset of the connections", {
  setup <- local_cnsim_project()
  res <- dsAnalysis:::internal_studies_with_data("D$LAB_TSC", setup$conns[c("sim3", "sim1")])
  testthat::expect_identical(res, c("sim3", "sim1"))
  testthat::expect_length(res, 2L)
})

test_that("internal_studies_with_data returns every server name when the object does not exist on the servers", {
  setup <- local_cnsim_project()
  res <- dsAnalysis:::internal_studies_with_data("NOT_ASSIGNED_OBJECT", setup$conns)
  testthat::expect_identical(res, c("sim1", "sim2", "sim3"))
  testthat::expect_length(res, 3L)
})

test_that("internal_studies_with_data drops the servers whose number of missing values equals the length of the variable", {
  testthat::local_mocked_bindings(
    ds.length = function(x, ...) list(sim1 = 10, sim2 = 20, sim3 = 30),
    ds.numNA = function(x, ...) list(sim1 = 10, sim2 = 5, sim3 = 30),
    .package = "dsBaseClient")
  res <- dsAnalysis:::internal_studies_with_data("D$ALL_MISSING", list(sim1 = 1, sim2 = 2, sim3 = 3))
  testthat::expect_identical(res, "sim2")
  testthat::expect_length(res, 1L)
  testthat::expect_null(names(res))
})

test_that("internal_studies_with_data returns every server name when ds.length gives fewer values than there are servers", {
  testthat::local_mocked_bindings(
    ds.length = function(x, ...) list(sim1 = 10, sim2 = 20),
    ds.numNA = function(x, ...) list(sim1 = 0, sim2 = 0, sim3 = 30),
    .package = "dsBaseClient")
  res <- dsAnalysis:::internal_studies_with_data("D$LAB_TSC", list(sim1 = 1, sim2 = 2, sim3 = 3))
  testthat::expect_identical(res, c("sim1", "sim2", "sim3"))
  testthat::expect_length(res, 3L)
})

test_that("internal_studies_with_data returns every server name when ds.numNA gives fewer values than there are servers", {
  testthat::local_mocked_bindings(
    ds.length = function(x, ...) list(sim1 = 10, sim2 = 20, sim3 = 30),
    ds.numNA = function(x, ...) list(sim1 = 0, sim2 = 0),
    .package = "dsBaseClient")
  res <- dsAnalysis:::internal_studies_with_data("D$LAB_TSC", list(sim1 = 1, sim2 = 2, sim3 = 3))
  testthat::expect_identical(res, c("sim1", "sim2", "sim3"))
  testthat::expect_length(res, 3L)
})
