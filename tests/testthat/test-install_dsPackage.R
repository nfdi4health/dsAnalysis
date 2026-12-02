test_that("install_dsPackage refuses resourcer before installing anything", {
  testthat::local_mocked_bindings(install = function(...) stop("renv::install() must not be called"), .package = "renv")
  testthat::expect_error(dsAnalysis::install_dsPackage("resourcer"), "used for data import")
})
