test_that("install_dsPackage refuses resourcer before installing anything", {
  testthat::local_mocked_bindings(install = function(...) stop("renv::install() must not be called"), .package = "renv")
  testthat::expect_error(dsAnalysis::install_dsPackage("resourcer"), "used for data import")
})

test_that("install_dsPackage() without a package name errors with \"No package name has been given.\"", {
  testthat::expect_error(dsAnalysis::install_dsPackage(), "No package name has been given\\.")
  testthat::expect_error(dsAnalysis::install_dsPackage(dsPackage = NULL), "No package name has been given\\.")
})

test_that("install_dsPackage errors for several packages together with a version and installs nothing", {
  testthat::local_mocked_bindings(install = function(...) stop("renv::install() must not be called"), .package = "renv")
  testthat::expect_error(
    dsAnalysis::install_dsPackage(c("dsBase", "dsSurvival"), version = "1.0.0"),
    "can only be given for one package at a time"
  )
})
