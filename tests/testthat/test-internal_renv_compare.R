test_that("internal_renv_compare reports synchronized TRUE, no differences and unexplained FALSE when status says synchronized", {
  tmp <- withr::local_tempdir()
  writeLines("library(dsBase)", file.path(tmp, "script.R"))
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = TRUE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = "dsBase", stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_true(res$synchronized)
  testthat::expect_identical(res$recorded, "dsBase")
  testthat::expect_identical(res$used_not_installed, character(0))
  testthat::expect_identical(res$recorded_not_installed, character(0))
  testthat::expect_identical(res$used_not_recorded, character(0))
  testthat::expect_identical(res$other_version, character(0))
  testthat::expect_false(res$unexplained)
  testthat::expect_identical(names(res), c("synchronized", "recorded", "used_not_installed", "recorded_not_installed", "used_not_recorded", "other_version", "unexplained"))
})

test_that("internal_renv_compare lists a used but not installed package in used_not_installed only", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = c("dsBase", "dsSurvival"), stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_false(res$synchronized)
  testthat::expect_identical(res$used_not_installed, "dsSurvival")
  testthat::expect_identical(res$recorded_not_installed, character(0))
  testthat::expect_identical(res$used_not_recorded, character(0))
  testthat::expect_identical(res$other_version, character(0))
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare lists a recorded, not installed and unused package in recorded_not_installed only", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"), ggplot2 = list(Version = "3.5.1"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = "dsBase", stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$recorded, c("dsBase", "ggplot2"))
  testthat::expect_identical(res$recorded_not_installed, "ggplot2")
  testthat::expect_identical(res$used_not_installed, character(0))
  testthat::expect_identical(res$used_not_recorded, character(0))
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare lists an installed and used but unrecorded package in used_not_recorded only", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0"), ggplot2 = list(Version = "3.5.1")))),
    dependencies = function(...) data.frame(Package = c("dsBase", "ggplot2"), stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$used_not_recorded, "ggplot2")
  testthat::expect_identical(res$used_not_installed, character(0))
  testthat::expect_identical(res$recorded_not_installed, character(0))
  testthat::expect_identical(res$other_version, character(0))
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare lists packages whose recorded and installed versions differ in other_version, sorted", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(zoo = list(Version = "1.8-12"), dsBase = list(Version = "6.3.0"), ggplot2 = list(Version = "3.5.1"))),
                                         library = list(Packages = list(zoo = list(Version = "1.8-13"), dsBase = list(Version = "6.2.0"), ggplot2 = list(Version = "3.5.1")))),
    dependencies = function(...) data.frame(Package = character(0), stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$other_version, c("dsBase", "zoo"))
  testthat::expect_identical(res$used_not_installed, character(0))
  testthat::expect_identical(res$recorded_not_installed, character(0))
  testthat::expect_identical(res$used_not_recorded, character(0))
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare sets unexplained TRUE when status is out of sync but no difference is found", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = "dsBase", stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_false(res$synchronized)
  testthat::expect_true(res$unexplained)
  testthat::expect_identical(res$recorded, "dsBase")
})

test_that("internal_renv_compare drops base packages and renv from the used packages, leaving used_not_installed empty", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = c("stats", "utils", "renv", "dsBase"), stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$used_not_installed, character(0))
  testthat::expect_identical(res$used_not_recorded, character(0))
  testthat::expect_identical(res$recorded, "dsBase")
  testthat::expect_true(res$unexplained)
})

test_that("internal_renv_compare puts a recorded, used but not installed package in used_not_installed and not in recorded_not_installed", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"), dsSurvival = list(Version = "1.1.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = c("dsBase", "dsSurvival"), stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$recorded, c("dsBase", "dsSurvival"))
  testthat::expect_identical(res$used_not_installed, "dsSurvival")
  testthat::expect_identical(res$recorded_not_installed, character(0))
  testthat::expect_identical(res$used_not_recorded, character(0))
  testthat::expect_identical(res$other_version, character(0))
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare reports a package found several times by renv::dependencies only once", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = c("dsSurvival", "dsBase", "dsSurvival", "dsSurvival"), stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$used_not_installed, "dsSurvival")
  testthat::expect_identical(length(res$used_not_installed), 1L)
  testthat::expect_identical(res$recorded_not_installed, character(0))
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare leaves other_version empty and unexplained TRUE when a recorded package has no version entry", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Source = "CRAN"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.3.0")))),
    dependencies = function(...) data.frame(Package = "dsBase", stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$other_version, character(0))
  testthat::expect_identical(res$used_not_installed, character(0))
  testthat::expect_identical(res$recorded_not_installed, character(0))
  testthat::expect_identical(res$used_not_recorded, character(0))
  testthat::expect_true(res$unexplained)
})

test_that("internal_renv_compare fills all four difference lists at once and sets unexplained FALSE", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = FALSE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"), ggplot2 = list(Version = "3.5.1"), zoo = list(Version = "1.8-12"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.2.0"), lme4 = list(Version = "1.1-35"), zoo = list(Version = "1.8-12")))),
    dependencies = function(...) data.frame(Package = c("dsBase", "lme4", "dsSurvival"), stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_identical(res$recorded, c("dsBase", "ggplot2", "zoo"))
  testthat::expect_identical(res$used_not_installed, "dsSurvival")
  testthat::expect_identical(res$recorded_not_installed, "ggplot2")
  testthat::expect_identical(res$used_not_recorded, "lme4")
  testthat::expect_identical(res$other_version, "dsBase")
  testthat::expect_false(res$synchronized)
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare keeps unexplained FALSE when status says synchronized although a version differs", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) list(synchronized = TRUE,
                                         lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
                                         library = list(Packages = list(dsBase = list(Version = "6.2.0")))),
    dependencies = function(...) data.frame(Package = "dsBase", stringsAsFactors = FALSE),
    .package = "renv")
  res <- dsAnalysis:::internal_renv_compare(tmp)
  testthat::expect_true(res$synchronized)
  testthat::expect_identical(res$other_version, "dsBase")
  testthat::expect_false(res$unexplained)
})

test_that("internal_renv_compare produces no output or messages of its own when renv::status is chatty", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    status = function(project, ...) {
      message("renv status message")
      cat("renv status output\n")
      list(synchronized = TRUE,
           lockfile = list(Packages = list(dsBase = list(Version = "6.3.0"))),
           library = list(Packages = list(dsBase = list(Version = "6.3.0"))))
    },
    dependencies = function(...) data.frame(Package = "dsBase", stringsAsFactors = FALSE),
    .package = "renv")
  testthat::expect_silent(res <- dsAnalysis:::internal_renv_compare(tmp))
  testthat::expect_true(res$synchronized)
  testthat::expect_identical(res$recorded, "dsBase")
})
