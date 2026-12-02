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

test_that("sync_dsPackages stops with a login hint when it is given an empty list of connections", {
  expect_error(dsAnalysis::sync_dsPackages(list()), "No DataSHIELD connections found")
})

test_that("sync_dsPackages reports the lowest of the servers' versions and says which versions differ", {
  servers <- c("study1", "study2")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("dsBase", servers)),
           version_status = matrix(c("6.3.5", "6.3.4"), 1, 2, dimnames = list("dsBase", servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  
  expect_equal(unname(listed$versions), "6.3.5, 6.3.4")
  expect_equal(unname(listed$version), "6.3.4")
  expect_true(any(grepl("dsBase has different versions on the servers (6.3.5, 6.3.4); version 6.3.4 is used here",
                        messages, fixed = TRUE)))
})

test_that("sync_dsPackages names the servers of a package and messages when it is only on some of them", {
  servers <- c("study1", "study2")
  packages <- c("dsBase", "dsSurvival")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(c(TRUE, TRUE, TRUE, FALSE), 2, 2, dimnames = list(packages, servers)),
           version_status = matrix(c("6.3.5", "1.0.0", "6.3.5", NA), 2, 2, dimnames = list(packages, servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  
  expect_equal(listed$package, c("dsBase", "dsSurvival"))
  expect_equal(unname(listed$servers), c("study1, study2", "study1"))
  expect_equal(unname(listed$versions), c("6.3.5", "1.0.0"))
  expect_true(any(grepl("dsSurvival is only on study1.", messages, fixed = TRUE)))
})

test_that("sync_dsPackages names the servers' profiles when one of them is not the default profile", {
  servers <- c("study1", "study2")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("dsBase", servers)),
           version_status = matrix("6.3.5", 1, 2, dimnames = list("dsBase", servers)))
    },
    datashield.profiles = function(conns) list(current = data.frame(profile = c("omics", "default"), row.names = servers)),
    .package = "DSI")
  
  messages <- testthat::capture_messages(
    utils::capture.output(dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  
  expect_true(any(grepl("The servers use these DataSHIELD profiles: study1 = omics, study2 = default",
                        messages, fixed = TRUE)))
})

test_that("sync_dsPackages with install = FALSE reports that everything is installed when the client has the servers' version", {
  servers <- c("study1", "study2")
  here_version <- as.character(utils::packageVersion("testthat"))
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("testthat", servers)),
           version_status = matrix(here_version, 1, 2, dimnames = list("testthat", servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  
  expect_equal(unname(listed$installed), here_version)
  expect_true(any(grepl("All packages of the servers are installed in the same versions.", messages, fixed = TRUE)))
})

test_that("sync_dsPackages with install = FALSE lists a package that is not installed on the client as to install", {
  servers <- c("study1", "study2")
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("dsFakePackage", servers)),
           version_status = matrix("6.3.4", 1, 2, dimnames = list("dsFakePackage", servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  
  listed <- NULL
  messages <- testthat::capture_messages(
    utils::capture.output(listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2), install = FALSE)))
  
  expect_true(is.na(unname(listed$installed)))
  expect_true(any(grepl("To install: dsFakePackage. Run sync_dsPackages() to install them.", messages, fixed = TRUE)))
})

test_that("sync_dsPackages installs a missing package once, with the version the servers have", {
  servers <- c("study1", "study2")
  project <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("dsFakePackage", servers)),
           version_status = matrix("6.3.4", 1, 2, dimnames = list("dsFakePackage", servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  
  calls <- list()
  testthat::local_mocked_bindings(
    install_dsPackage = function(package, version = NULL, ...){
      calls[[length(calls) + 1]] <<- list(package = package, version = version)
      invisible(TRUE)
    },
    .package = "dsAnalysis")
  
  listed <- dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2))
  
  expect_equal(length(calls), 1)
  expect_equal(calls[[1]]$package, "dsFakePackage")
  expect_equal(calls[[1]]$version, "6.3.4")
  expect_equal(listed$package, "dsFakePackage")
})

test_that("sync_dsPackages falls back to the latest version when the servers' version can't be installed", {
  servers <- c("study1", "study2")
  project <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("dsFakePackage", servers)),
           version_status = matrix("6.3.6.9000", 1, 2, dimnames = list("dsFakePackage", servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  
  attempts <- character()
  testthat::local_mocked_bindings(
    install_dsPackage = function(package, version = NULL, ...){
      if(!is.null(version)) stop("no such version")
      attempts <<- c(attempts, "latest")
      invisible(TRUE)
    },
    .package = "dsAnalysis")
  
  messages <- testthat::capture_messages(dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2)))
  
  expect_equal(attempts, "latest")
  expect_true(any(grepl("Version 6.3.6.9000 of dsFakePackage can't be installed: no such version",
                        messages, fixed = TRUE)))
  expect_true(any(grepl("dsFakePackage: installed its latest version instead.", messages, fixed = TRUE)))
})

test_that("sync_dsPackages messages the error of the fallback install when both installs fail", {
  servers <- c("study1", "study2")
  project <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("dsFakePackage", servers)),
           version_status = matrix("6.3.4", 1, 2, dimnames = list("dsFakePackage", servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  testthat::local_mocked_bindings(
    install_dsPackage = function(package, version = NULL, ...) stop(if(is.null(version)) "no network" else "no such version"),
    .package = "dsAnalysis")
  
  messages <- testthat::capture_messages(dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2)))
  
  expect_true(any(grepl("Version 6.3.4 of dsFakePackage can't be installed: no such version", messages, fixed = TRUE)))
  expect_true(any(grepl("dsFakePackage was not installed: no network", messages, fixed = TRUE)))
})

test_that("sync_dsPackages adds an installed package that the DSLite setup file doesn't include, with its Client name", {
  servers <- c("study1", "study2")
  project <- withr::local_tempdir()
  dir.create(file.path(project, "utils", "setup"), recursive = TRUE)
  writeLines("#### DSLite setup", file.path(project, "utils", "setup", "01_DSLite_Setup.R"))
  here_version <- as.character(utils::packageVersion("testthat"))
  testthat::local_mocked_bindings(
    datashield.pkg_status = function(conns){
      list(package_status = matrix(TRUE, 1, 2, dimnames = list("testthat", servers)),
           version_status = matrix(here_version, 1, 2, dimnames = list("testthat", servers)))
    },
    datashield.profiles = function(conns) stop("no profiles"),
    .package = "DSI")
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  
  added <- NULL
  testthat::local_mocked_bindings(
    internal_dslite_included_packages = function(...) character(0),
    internal_ds_catalogue = function(...) NULL,
    add_dsPackage = function(package, client = NULL, ...){
      added <<- list(package = package, client = client)
      invisible(TRUE)
    },
    .package = "dsAnalysis")
  
  dsAnalysis::sync_dsPackages(list(study1 = 1, study2 = 2))
  
  expect_equal(added$package, "testthat")
  expect_equal(added$client, "testthatClient")
})
