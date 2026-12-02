#### Against OBiBa's public Opal demo server (opal-demo.obiba.org, its documented demo user,
#### the same as in initProject()'s .Renviron). Opt-in: set DSANALYSIS_TEST_OPAL_DEMO=true.
#### Never on CRAN, skipped offline; the demo server's content can change, so these tests
#### check the shape of the results, not exact values.
local_opal_demo <- function(env = parent.frame()){
  testthat::skip_on_cran()
  testthat::skip_if_not(identical(Sys.getenv("DSANALYSIS_TEST_OPAL_DEMO"), "true"),
                        "DSANALYSIS_TEST_OPAL_DEMO is not 'true'")
  testthat::skip_if_offline("opal-demo.obiba.org")
  testthat::skip_if_not_installed("DSOpal")
  testthat::skip_if_not_installed("opalr")

  project <- tempfile("opal-demo-project-")
  dir.create(file.path(project, "config"), recursive = TRUE)
  withr::defer(unlink(project, recursive = TRUE), envir = env)
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here", .env = env)

  builder <- DSI::newDSLoginBuilder()
  for (i in 1:2) {
    builder$append(server = paste0("DEMO_OBIBA_", i), url = "https://opal-demo.obiba.org",
                   user = "dsuser", password = "P@ssw0rd", table = paste0("CNSIM.CNSIM", i),
                   driver = "OpalDriver")
  }
  conns <- tryCatch(DSI::datashield.login(builder$build(), assign = TRUE, symbol = "D"),
                    error = function(e) testthat::skip(paste("Opal demo login failed:", conditionMessage(e))))
  withr::defer(DSI::datashield.logout(conns), envir = env)
  list(project = project, conns = conns)
}

test_that("initVariables writes the fields the analysis bot reads from the Opal demo", {
  demo <- local_opal_demo()
  tables <- c(DEMO_OBIBA_1 = "CNSIM.CNSIM1", DEMO_OBIBA_2 = "CNSIM.CNSIM2")

  path <- suppressMessages(dsAnalysis::initVariables(datasources = demo$conns, tables = tables))
  variables <- yaml::read_yaml(path)$variables
  testthat::expect_gt(length(variables), 0)
  known <- c("name", "label", "type", "categories", "missing_codes", "range", "studies")
  for (v in variables) {
    testthat::expect_true(all(c("name", "label", "type", "studies") %in% names(v)))
    testthat::expect_true(all(names(v) %in% known))
    testthat::expect_true(v$type %in% c("categorical", "integer", "continuous"))
    testthat::expect_true(all(unlist(v$studies) %in% names(demo$conns)))
    if (v$type == "categorical") {
      testthat::expect_null(v$range)
    } else if (!is.null(v$range)) {
      testthat::expect_length(v$range, 2)
      testthat::expect_lte(v$range[[1]], v$range[[2]])
    }
  }
  by_name <- stats::setNames(variables, vapply(variables, function(v) v$name, ""))
  testthat::expect_equal(by_name$GENDER$type, "categorical")
  testthat::expect_equal(by_name$LAB_TSC$type, "continuous")
})

test_that("the Opal dictionary of the demo server is read through the DSOpal connection", {
  demo <- local_opal_demo()
  dictionary <- dsAnalysis:::internal_opal_dictionary(demo$conns[[1]], "CNSIM.CNSIM1", "en")
  #### NULL means the demo user may not view the dictionary: initVariables() then falls back to ds.metadata()
  testthat::skip_if(is.null(dictionary), "the demo user can't read the CNSIM1 dictionary")
  testthat::expect_true("LAB_TSC" %in% names(dictionary$labels))
  testthat::expect_true(all(c("variable", "name", "label", "missing") %in% names(dictionary$categories)))
})

test_that("initPlanPackages writes the demo servers' packages into the plan", {
  demo <- local_opal_demo()
  path <- file.path(demo$project, "config", "analysis-plan.yml")
  file.copy(internal_find_script("utils/analysis-plan.yml"), path)

  suppressMessages(dsAnalysis::initPlanPackages(datasources = demo$conns))
  plan <- yaml::read_yaml(path)
  testthat::expect_equal(plan$studies, names(demo$conns))
  testthat::expect_true("dsBase" %in% names(plan$packages))
  testthat::expect_match(plan$packages$dsBase, "^[0-9]+(\\.[0-9]+)+$")
  #### data import (resourcer, on the demo servers), not analysis: never in the plan
  testthat::expect_false(any(internal_not_for_dslite() %in% c(names(plan$packages), names(unlist(plan$`study-specific-packages`)))))
})

test_that("sync_dsPackages lists the demo servers' packages and profiles without installing", {
  demo <- local_opal_demo()
  profiles <- DSI::datashield.profiles(demo$conns)
  testthat::expect_true(all(c("available", "current") %in% names(profiles)))
  testthat::expect_true("profile" %in% names(profiles$current))

  listed <- NULL
  utils::capture.output(listed <- suppressMessages(dsAnalysis::sync_dsPackages(demo$conns, install = FALSE)))
  testthat::expect_true("dsBase" %in% listed$package)
  testthat::expect_false(any(internal_not_for_dslite() %in% listed$package))
  testthat::expect_true(all(c("package", "servers", "versions", "version", "installed") %in% names(listed)))
})
