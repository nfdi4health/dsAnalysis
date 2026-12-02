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
