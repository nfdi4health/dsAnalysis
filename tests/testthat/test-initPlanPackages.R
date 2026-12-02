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

test_that("initPlanPackages writes study-specific-packages when servers differ in version", {
  project <- tempfile("plan-specific-")
  dir.create(file.path(project, "config"), recursive = TRUE)
  withr::defer(unlink(project, recursive = TRUE))
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  servers <- c("study1", "study2", "study3")
  packages <- c("dsBase", "dsExtra")
  testthat::local_mocked_bindings(datashield.pkg_status = function(conns){
    list(package_status = matrix(c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE), 2, 3, dimnames = list(packages, servers)),
         version_status = matrix(c("6.3.5", "1.0.0", "6.3.5", "1.0.1", "6.3.4", NA), 2, 3, dimnames = list(packages, servers)))
  }, .package = "DSI")
  path <- file.path(project, "config", "analysis-plan.yml")
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = list(study1 = 1, study2 = 2, study3 = 3)),
                           "differing on")
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$studies, c("study1", "study2", "study3"))
  testthat::expect_equal(plan$packages$dsBase, "6.3.5")
  testthat::expect_true(length(plan$`study-specific-packages`) > 0)
})

test_that("initPlanPackages returns the plan path invisibly", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "analysis-plan.yml")
  dir.create(dirname(path))
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  res <- testthat::expect_invisible(suppressMessages(dsAnalysis::initPlanPackages(datasources = cnsim$conns)))
  testthat::expect_equal(res, here::here("config/analysis-plan.yml"))
  testthat::expect_true(file.exists(res))
})

test_that("initPlanPackages does not message about left-out packages when the servers have none", {
  project <- tempfile("plan-noleftout-")
  dir.create(file.path(project, "config"), recursive = TRUE)
  withr::defer(unlink(project, recursive = TRUE))
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  servers <- c("study1", "study2")
  packages <- c("dsBase")
  testthat::local_mocked_bindings(datashield.pkg_status = function(conns){
    list(package_status = matrix(TRUE, 1, 2, dimnames = list(packages, servers)),
         version_status = matrix(c("6.3.5", "6.3.5"), 1, 2, dimnames = list(packages, servers)))
  }, .package = "DSI")
  path <- file.path(project, "config", "analysis-plan.yml")
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  msgs <- testthat::capture_messages(dsAnalysis::initPlanPackages(datasources = list(study1 = 1, study2 = 2)))
  testthat::expect_equal(sum(grepl("Left out", msgs)), 0L)
  testthat::expect_equal(sum(grepl("Wrote the packages of 2 studies", msgs)), 1L)
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(names(plan$packages), "dsBase")
})

test_that("initPlanPackages writes a plan given by a non-default file argument", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "other-plan.yml")
  dir.create(dirname(path))
  writeLines(c("symbol: D", "studies: [old]", "steps: []"), path)
  testthat::expect_message(dsAnalysis::initPlanPackages(datasources = cnsim$conns, file = "config/other-plan.yml"),
                           "into config/other-plan.yml")
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$studies, names(cnsim$conns))
  testthat::expect_equal(plan$packages$dsBase, as.character(utils::packageVersion("dsBase")))
})

test_that("initPlanPackages stops with the missing path in the error when the given file does not exist", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  testthat::expect_error(dsAnalysis::initPlanPackages(datasources = cnsim$conns, file = "config/missing-plan.yml"),
                         "config/missing-plan.yml", fixed = TRUE)
})
