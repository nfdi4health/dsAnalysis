test_that("sync_dsPackages leaves resourcer out of the report and the installs", {
  servers <- c("study1", "study2")
  packages <- c("dsBase", "resourcer")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 2, 2, dimnames = list(packages, servers)),
           version_status = matrix(c("6.3.5", "1.5.2", "6.3.5", "1.5.2"), 2, 2, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")

  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  testthat::expect_true(any(grepl("Left out .*resourcer", messages)))
  testthat::expect_equal(listed$package, "dsBase")
})

test_that("sync_dsPackages errors when no connections are given and none are found", {
  testthat::local_mocked_bindings(datashield.connections_find = function() list(), .package = "DSI")
  testthat::expect_error(dsAnalysis::sync_dsPackages(install = FALSE), "No DataSHIELD connections found")
})

test_that("sync_dsPackages picks the lowest version across servers and reports the mismatch", {
  servers <- c("study1", "study2")
  packages <- c("dsBase", "dsMediation")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 2, 2, dimnames = list(packages, servers)),
           version_status = matrix(c("6.3.5", "1.0.1", "6.3.4", "1.0.1"), 2, 2, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  testthat::expect_equal(listed$package, c("dsBase", "dsMediation"))
  testthat::expect_equal(listed$version, c("6.3.4", "1.0.1"))
  testthat::expect_equal(listed$versions, c("6.3.5, 6.3.4", "1.0.1"))
  testthat::expect_equal(listed$servers, c("study1, study2", "study1, study2"))
  testthat::expect_true(any(grepl("dsBase has different versions on the servers \\(6.3.5, 6.3.4\\); version 6.3.4 is used here", messages)))
})

test_that("sync_dsPackages reports a package that is only on one server", {
  servers <- c("study1", "study2")
  packages <- c("dsBase", "dsSurvival")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(c(TRUE, TRUE, TRUE, FALSE), 2, 2, dimnames = list(packages, servers)),
           version_status = matrix(c("6.3.5", "1.1.0", "6.3.5", NA), 2, 2, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  testthat::expect_equal(listed$servers, c("study1, study2", "study1"))
  testthat::expect_equal(listed$version, c("6.3.5", "1.1.0"))
  testthat::expect_true(any(grepl("dsSurvival is only on study1\\.", messages)))
})

test_that("sync_dsPackages with install = FALSE lists the packages to install and installs nothing", {
  servers <- c("study1")
  packages <- c("dsBase")
  installed <- character(0)
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 1, dimnames = list(packages, servers)),
           version_status = matrix("99.9.9", 1, 1, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  testthat::local_mocked_bindings(install_dsPackage = function(...) installed <<- c(installed, "called"))
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1), install = FALSE)))
  testthat::expect_true(any(grepl("To install: dsBase\\. Run sync_dsPackages\\(\\) to install them\\.", messages)))
  testthat::expect_equal(installed, character(0))
  testthat::expect_equal(listed$version, "99.9.9")
})

test_that("sync_dsPackages reports that everything is installed when the server version matches the local one", {
  servers <- c("study1")
  packages <- c("testthat")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 1, dimnames = list(packages, servers)),
           version_status = matrix(as.character(utils::packageVersion("testthat")), 1, 1, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1), install = FALSE)))
  testthat::expect_true(any(grepl("All packages of the servers are installed in the same versions\\.", messages)))
  testthat::expect_equal(listed$installed, as.character(utils::packageVersion("testthat")))
})

test_that("sync_dsPackages reports a non-default server profile", {
  servers <- c("study1")
  packages <- c("dsBase")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 1, dimnames = list(packages, servers)),
           version_status = matrix("6.3.5", 1, 1, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) list(current = data.frame(profile = "survival", row.names = "study1")),
    .package = "DSI")
  messages <- testthat::capture_messages(
    utils::capture.output(dsAnalysis::sync_dsPackages(list(study1 = 1), install = FALSE)))
  testthat::expect_true(any(grepl("The servers use these DataSHIELD profiles: study1 = survival\\.", messages)))
})

test_that("sync_dsPackages does not report profiles when all servers use the default profile", {
  servers <- c("study1", "study2")
  packages <- c("dsBase")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list(packages, servers)),
           version_status = matrix("6.3.5", 1, 2, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) list(current = data.frame(profile = c("default", "default"), row.names = servers)),
    .package = "DSI")
  messages <- testthat::capture_messages(
    utils::capture.output(dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  testthat::expect_false(any(grepl("DataSHIELD profiles", messages)))
  testthat::expect_false(any(grepl("Left out", messages)))
})

test_that("sync_dsPackages falls back to the latest version when the chosen version cannot be installed", {
  servers <- c("study1")
  packages <- c("dsBase")
  calls <- list()
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 1, dimnames = list(packages, servers)),
           version_status = matrix("6.3.6.9000", 1, 1, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  testthat::local_mocked_bindings(install_dsPackage = function(package, version = NULL, ...){
    calls[[length(calls) + 1]] <<- list(package = package, version = version)
    if (!is.null(version)) stop("no such release")
    invisible(TRUE)
  })
  local_home()
  messages <- testthat::capture_messages(dsAnalysis::sync_dsPackages(list(study1 = 1), install = TRUE))
  testthat::expect_true(any(grepl("Version 6.3.6.9000 of dsBase can't be installed: no such release", messages)))
  testthat::expect_true(any(grepl("dsBase: installed its latest version instead\\.", messages)))
  testthat::expect_length(calls, 2)
  testthat::expect_equal(calls[[1]]$version, "6.3.6.9000")
  testthat::expect_null(calls[[2]]$version)
})
