test_that("initPlanPackages writes the servers' packages into the plan", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("# my plan", "symbol: D", "studies: [old]", "steps: []"), path)

  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns), "Wrote the packages of 3 studies")
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$studies, names(cnsim$conns))
  testthat::expect_equal(plan$packages$dsBase, as.character(utils::packageVersion("dsBase")))
  testthat::expect_null(plan$`study-specific-packages`)
  testthat::expect_equal(readLines(path)[1], "# my plan")
})

test_that("initPlanPackages stops without a plan file", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  testthat::expect_error(dsAnalysis::initPlanPackages(datasources = cnsim$conns), "No analysis plan")
})

test_that("initPlanPackages stops with an empty list of datasources", {
  testthat::expect_error(dsAnalysis::initPlanPackages(datasources = list()), "No DataSHIELD connections found")
})

test_that("initPlanPackages replaces an existing packages entry instead of adding a second one", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("symbol: D", "studies: [old]", "packages:", "  dsBase: 0.0.1", "steps: []"), path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns), "Wrote the packages of 3 studies")
  lines <- readLines(path)
  testthat::expect_equal(sum(grepl("^packages:", lines)), 1L)
  testthat::expect_equal(sum(grepl("dsBase", lines)), 1L)
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$packages$dsBase, as.character(utils::packageVersion("dsBase")))
  testthat::expect_true("steps" %in% names(plan))
})

test_that("initPlanPackages run twice leaves the plan file unchanged the second time", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("# plan", "symbol: D", "studies: [old]", "steps: []"), path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns), "Wrote the packages of 3 studies")
  first <- readLines(path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns), "Wrote the packages of 3 studies")
  testthat::expect_equal(readLines(path), first)
})

test_that("initPlanPackages writes the packages of a single connection", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns[1]), "Wrote the packages of 1 studies")
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$studies, names(cnsim$conns)[1])
  testthat::expect_equal(plan$packages$dsBase, as.character(utils::packageVersion("dsBase")))
  testthat::expect_null(plan$`study-specific-packages`)
})

test_that("initPlanPackages leaves resourcer out of the plan", {
  project <- tempfile("plan-resourcer-")
  dir.create(file.path(project, "config"), recursive = TRUE)
  withr::defer(unlink(project, recursive = TRUE))
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  servers <- c("study1", "study2")
  packages <- c("dsBase", "resourcer")
  testthat::local_mocked_bindings(datashield.pkg_status = function(conns){
    list(package_status = matrix(TRUE, 2, 2, dimnames = list(packages, servers)),
         version_status = matrix(c("6.3.5", "1.5.2", "6.3.5", "1.5.2"), 2, 2, dimnames = list(packages, servers)))
  }, .package = "DSI")
  path <- file.path(project, "config", "analysis-plan.yml")
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)

  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = list(study1 = 1, study2 = 2)),
                           "Left out .*resourcer")
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(names(plan$packages), "dsBase")
  testthat::expect_null(plan$`study-specific-packages`)
})

test_that("initPlanPackages with datasources = NULL uses the connections found by DSI and writes their packages", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  testthat::local_mocked_bindings(datashield.connections_find = function(...) cnsim$conns, .package = "DSI")
  testthat::expect_message(dsAnalysis::initPlanPackages(), "Wrote the packages of 3 studies")
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$studies, names(cnsim$conns))
  testthat::expect_equal(plan$packages$dsBase, as.character(utils::packageVersion("dsBase")))
  testthat::expect_null(plan$`study-specific-packages`)
})

test_that("initPlanPackages with datasources = NULL stops when DSI finds no connections", {
  testthat::local_mocked_bindings(datashield.connections_find = function(...) list(), .package = "DSI")
  testthat::expect_error(dsAnalysis::initPlanPackages(), "No DataSHIELD connections found")
})

test_that("initPlanPackages returns the path of the written plan invisibly", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  testthat::expect_message(res <- withVisible(dsAnalysis::initPlanPackages(datasources = cnsim$conns)),
                           "Wrote the packages of 3 studies")
  testthat::expect_false(res$visible)
  testthat::expect_equal(res$value, path)
})

test_that("initPlanPackages writes into the plan given by the file argument and leaves the default path untouched", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  dir.create(file.path(cnsim$project, "plans"))
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), file.path(cnsim$project, "plans", "my-plan.yml"))
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns, file = "plans/my-plan.yml"),
                           "into plans/my-plan.yml")
  plan <- yaml::read_yaml(file.path(cnsim$project, "plans", "my-plan.yml"))
  testthat::expect_equal(plan$studies, names(cnsim$conns))
  testthat::expect_equal(plan$packages$dsBase, as.character(utils::packageVersion("dsBase")))
  testthat::expect_false(file.exists(file.path(cnsim$project, "config", "analysis-plan.yml")))
})

test_that("initPlanPackages reports differing versions and writes study-specific packages", {
  project <- tempfile("plan-specific-")
  dir.create(file.path(project, "config"), recursive = TRUE)
  withr::defer(unlink(project, recursive = TRUE))
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  servers <- c("study1", "study2")
  packages <- "dsBase"
  testthat::local_mocked_bindings(datashield.pkg_status = function(conns){
    list(package_status = matrix(TRUE, 1, 2, dimnames = list(packages, servers)),
         version_status = matrix(c("6.3.5", "6.3.4"), 1, 2, dimnames = list(packages, servers)))
  }, .package = "DSI")
  path <- file.path(project, "config", "analysis-plan.yml")
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = list(study1 = 1, study2 = 2)),
                           "differing on")
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$studies, c("study1", "study2"))
  testthat::expect_true("study-specific-packages" %in% names(plan))
})

test_that("initPlanPackages removes a study-specific-packages entry left over from an earlier run when all servers agree", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("symbol: D", "studies: [old]", "packages:", "  dsBase: 0.0.1",
               "study-specific-packages:", "  sim1:", "    dsBase: 0.0.2", "steps: []"), path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns), "Wrote the packages of 3 studies")
  plan <- yaml::read_yaml(path)
  testthat::expect_null(plan$`study-specific-packages`)
  testthat::expect_equal(plan$packages$dsBase, as.character(utils::packageVersion("dsBase")))
  testthat::expect_equal(plan$studies, names(cnsim$conns))
})
