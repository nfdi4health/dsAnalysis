test_that("internal_opal_dictionary returns NULL for a non-Opal (DSLite) connection", {
  setup <- local_cnsim_project()
  testthat::expect_null(dsAnalysis:::internal_opal_dictionary(setup$conns[[1]], "CNSIM.CNSIM1"))
})

test_that("internal_opal_dictionary falls back per variable to the label without a locale", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  #### as opalr returns it for a table whose labels were imported partly with, partly without a locale
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("SMOKE", "AGE", "BMI"),
                                `label:en` = c("Smoking status", NA, NA),
                                label = c("Rauchen", "Age in years", NA), check.names = FALSE),
         categories = data.frame(variable = "SMOKE", name = c("0", "1"), missing = c(FALSE, FALSE),
                                 `label:en` = c("never", NA), label = c("nie", "ever"), check.names = FALSE))
  }, .package = "opalr")

  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(unname(dictionary$labels), c("Smoking status", "Age in years", ""))
  testthat::expect_equal(dictionary$categories$label, c("never", "ever"))
})
