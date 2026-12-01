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
