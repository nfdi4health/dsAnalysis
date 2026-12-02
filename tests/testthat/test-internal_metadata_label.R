test_that("internal_metadata_label returns an empty string when ds.metadata() errors", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) stop("no such variable"), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$DOES_NOT_EXIST", datasources = setup$conns), "")
})

test_that("internal_metadata_label returns the label of the requested language with its prefix stripped", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(
    ds.metadata = function(...) list(sim1 = list(label = "(en) Age of patient"),
                                     sim2 = list(label = "(de) Alter des Patienten"),
                                     sim3 = list(label = "(en) Age of patient")),
    .package = "dsBaseClient")
  testthat::expect_identical(
    dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns, language = "de"),
    "Alter des Patienten")
})

test_that("internal_metadata_label falls back to the first label when no label carries the requested language", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(
    ds.metadata = function(...) list(sim1 = list(label = "(en) Age of patient"),
                                     sim2 = list(label = "(de) Alter des Patienten")),
    .package = "dsBaseClient")
  testthat::expect_identical(
    dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns, language = "fr"),
    "Age of patient")
})

test_that("internal_metadata_label without a language returns the first label with its language prefix stripped", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(
    ds.metadata = function(...) list(sim1 = list(label = "(de) Alter des Patienten"),
                                     sim2 = list(label = "(en) Age of patient")),
    .package = "dsBaseClient")
  testthat::expect_identical(
    dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns),
    "Alter des Patienten")
})

test_that("internal_metadata_label trims a label that has no language prefix", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(
    ds.metadata = function(...) list(sim1 = list(label = "  Total cholesterol  ")),
    .package = "dsBaseClient")
  testthat::expect_identical(
    dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns),
    "Total cholesterol")
})

test_that("internal_metadata_label skips labels that are empty once the language prefix is removed", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(
    ds.metadata = function(...) list(sim1 = list(label = "(en)"),
                                     sim2 = list(label = "   "),
                                     sim3 = list(label = "(en) Total cholesterol")),
    .package = "dsBaseClient")
  testthat::expect_identical(
    dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns, language = "en"),
    "Total cholesterol")
})

test_that("internal_metadata_label strips a language prefix containing a hyphen or an underscore", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(
    ds.metadata = function(...) list(sim1 = list(label = "(en-GB) Blood pressure"),
                                     sim2 = list(label = "(de_AT) Blutdruck")),
    .package = "dsBaseClient")
  testthat::expect_identical(
    dsAnalysis:::internal_metadata_label("D$PM_BMI_CONTINUOUS", datasources = setup$conns, language = "de_AT"),
    "Blutdruck")
  testthat::expect_identical(
    dsAnalysis:::internal_metadata_label("D$PM_BMI_CONTINUOUS", datasources = setup$conns, language = "en-GB"),
    "Blood pressure")
})
