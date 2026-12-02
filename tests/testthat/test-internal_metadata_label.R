test_that("internal_metadata_label returns an empty string when ds.metadata() errors", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) stop("no such variable"), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$DOES_NOT_EXIST", datasources = setup$conns), "")
})

test_that("internal_metadata_label returns the first non-empty label when no language is given", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) list(sim1 = list(label = ""), sim2 = list(label = "Total cholesterol"), sim3 = list(label = "Cholesterol total")), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns), "Total cholesterol")
})

test_that("internal_metadata_label strips a language prefix from the label when no language is given", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) list(sim1 = list(label = "(de) Gesamtcholesterin"), sim2 = list(label = "(en) Total cholesterol")), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns), "Gesamtcholesterin")
})

test_that("internal_metadata_label prefers the label of the requested language", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) list(sim1 = list(label = "(de) Gesamtcholesterin"), sim2 = list(label = "(en) Total cholesterol"), sim3 = list(label = "(fr) Cholesterol total")), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns, language = "en"), "Total cholesterol")
})

test_that("internal_metadata_label falls back to the first label when the requested language is absent", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) list(sim1 = list(label = "(de) Gesamtcholesterin"), sim2 = list(label = "(fr) Cholesterol total")), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns, language = "en"), "Gesamtcholesterin")
})

test_that("internal_metadata_label returns an empty string when all labels are empty", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) list(sim1 = list(label = ""), sim2 = list(label = "(en)")), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns), "")
})

test_that("internal_metadata_label returns an empty string when no study reports a label", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) list(sim1 = list(class = "numeric"), sim2 = list(class = "numeric")), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns), "")
})

test_that("internal_metadata_label keeps a language-prefixed label whose language-stripped text is empty out of the result", {
  setup <- local_cnsim_project()
  testthat::local_mocked_bindings(ds.metadata = function(...) list(sim1 = list(label = "(en)"), sim2 = list(label = "(en) Total cholesterol")), .package = "dsBaseClient")
  testthat::expect_identical(dsAnalysis:::internal_metadata_label("D$LAB_TSC", datasources = setup$conns, language = "en"), "Total cholesterol")
})
