test_that("install_dsPackage refuses resourcer before installing anything", {
  testthat::local_mocked_bindings(install = function(...) stop("renv::install() must not be called"), .package = "renv")
  testthat::expect_error(dsAnalysis::install_dsPackage("resourcer"), "used for data import")
})

test_that("install_dsPackage errors when no package name is given", {
  testthat::local_mocked_bindings(install = function(...) stop("renv::install() must not be called"), .package = "renv")
  testthat::expect_error(dsAnalysis::install_dsPackage(), "No package name has been given\\.")
  testthat::expect_error(dsAnalysis::install_dsPackage(NULL), "No package name has been given\\.")
})

test_that("install_dsPackage errors when options are given for more than one package", {
  testthat::local_mocked_bindings(install = function(...) stop("renv::install() must not be called"), .package = "renv")
  testthat::expect_error(dsAnalysis::install_dsPackage(c("dsBase", "dsSurvival"), version = "1.0.0"),
                         "can only be given for one package at a time")
  testthat::expect_error(dsAnalysis::install_dsPackage(c("dsBase", "dsSurvival"), client = "dsBaseClient"),
                         "can only be given for one package at a time")
})

test_that("install_dsPackage with several packages installs each one and returns the names invisibly", {
  project <- withr::local_tempdir()
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  installed <- character()
  testthat::local_mocked_bindings(install = function(packages, ...) { installed <<- c(installed, packages); invisible(NULL) }, .package = "renv")
  added <- list()
  testthat::local_mocked_bindings(add_dsPackage = function(dsPackage, client = NA_character_) { added[[length(added) + 1]] <<- list(dsPackage = dsPackage, client = client); invisible(dsPackage) })
  testthat::local_mocked_bindings(internal_renv_record = function(project) invisible(project))
  res <- testthat::expect_invisible(dsAnalysis::install_dsPackage(c("dsBase", "dsSurvival")))
  testthat::expect_identical(res, c("dsBase", "dsSurvival"))
  testthat::expect_length(added, 2L)
  testthat::expect_identical(vapply(added, function(x) x$dsPackage, character(1)), c("dsBase", "dsSurvival"))
  testthat::expect_true(any(grepl("dsBase", installed, fixed = TRUE)))
  testthat::expect_true(any(grepl("dsSurvival", installed, fixed = TRUE)))
})

test_that("install_dsPackage for a single package installs it, registers it and returns the resolved packages", {
  project <- withr::local_tempdir()
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  installed <- NULL
  testthat::local_mocked_bindings(install = function(packages, ...) { installed <<- packages; invisible(NULL) }, .package = "renv")
  added <- NULL
  testthat::local_mocked_bindings(add_dsPackage = function(dsPackage, client = NA_character_) { added <<- list(dsPackage = dsPackage, client = client); invisible(dsPackage) })
  recorded <- NULL
  testthat::local_mocked_bindings(internal_renv_record = function(project) { recorded <<- project; invisible(project) })
  res <- testthat::expect_invisible(dsAnalysis::install_dsPackage("dsBase"))
  testthat::expect_identical(res$server$package, "dsBase")
  testthat::expect_identical(added$dsPackage, "dsBase")
  testthat::expect_true(any(grepl("dsBase", installed, fixed = TRUE)))
  testthat::expect_identical(recorded, project)
})

test_that("install_dsPackage messages what it installs and what it finished", {
  project <- withr::local_tempdir()
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  testthat::local_mocked_bindings(install = function(packages, ...) invisible(NULL), .package = "renv")
  testthat::local_mocked_bindings(add_dsPackage = function(dsPackage, client = NA_character_) invisible(dsPackage))
  testthat::local_mocked_bindings(internal_renv_record = function(project) invisible(project))
  testthat::expect_message(dsAnalysis::install_dsPackage("dsBase"), "^Installing ")
  testthat::expect_message(dsAnalysis::install_dsPackage("dsBase"), "Done: dsBase")
})
