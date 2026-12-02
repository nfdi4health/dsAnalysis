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

test_that("internal_opal_dictionary returns NULL for a table name without a dot and for NA", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::expect_null(internal_opal_dictionary(connection, "TABLE_A"))
  testthat::expect_null(internal_opal_dictionary(connection, NA))
})

test_that("internal_opal_dictionary returns NULL when the opalr dictionary lookup fails", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table) stop("no permission"), .package = "opalr")
  testthat::expect_null(internal_opal_dictionary(connection, "STUDY.TABLE_A", "en"))
})

test_that("internal_opal_dictionary returns NULL when the dictionary has no variables element", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table) list(categories = data.frame()), .package = "opalr")
  testthat::expect_null(internal_opal_dictionary(connection, "STUDY.TABLE_A", "en"))
})

test_that("internal_opal_dictionary returns an empty categories frame with the four expected columns when the dictionary has no categories", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("AGE", "BMI"),
                                `label:en` = c("Age in years", "Body mass index"), check.names = FALSE),
         categories = NULL)
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$labels, c(AGE = "Age in years", BMI = "Body mass index"))
  testthat::expect_equal(nrow(dictionary$categories), 0L)
  testthat::expect_equal(names(dictionary$categories), c("variable", "name", "label", "missing"))
})

test_that("internal_opal_dictionary sets categories missing to FALSE when the dictionary has no missing column", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = "SMOKE", label = "Smoking", check.names = FALSE),
         categories = data.frame(variable = c("SMOKE", "SMOKE"), name = c("0", "1"),
                                 label = c("nie", "ever"), check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$categories$missing, c(FALSE, FALSE))
  testthat::expect_equal(dictionary$categories$variable, c("SMOKE", "SMOKE"))
  testthat::expect_equal(dictionary$categories$label, c("nie", "ever"))
})

test_that("internal_opal_dictionary falls back to the unlocalized label when the requested locale column is absent", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("AGE", "BMI"),
                                `label:en` = c("Age in years", "Body mass index"),
                                label = c("Alter", "BMI"), check.names = FALSE),
         categories = data.frame(variable = character(0), name = character(0),
                                 label = character(0), missing = logical(0)))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "fr")
  testthat::expect_equal(dictionary$labels, c(AGE = "Alter", BMI = "BMI"))
  testthat::expect_equal(nrow(dictionary$categories), 0L)
})

test_that("internal_opal_dictionary returns blank labels when no label column exists at all", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("AGE", "BMI"), entityType = c("Participant", "Participant"),
                                check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$labels, c(AGE = "", BMI = ""))
})

test_that("internal_opal_dictionary splits project and table name on the first dot only", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  seen <- list()
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    seen$project <<- project
    seen$table <<- table
    list(variables = data.frame(name = "AGE", label = "Age", check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE.A", "en")
  testthat::expect_equal(seen$project, "STUDY")
  testthat::expect_equal(seen$table, "TABLE.A")
  testthat::expect_equal(dictionary$labels, c(AGE = "Age"))
})

test_that("internal_opal_dictionary treats an empty locale label as missing and keeps the unlocalized one", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("AGE", "BMI"),
                                `label:en` = c("", "Body mass index"),
                                label = c("Alter", ""), check.names = FALSE),
         categories = data.frame(variable = "BMI", name = "1",
                                 `label:en` = "", label = "niedrig",
                                 missing = TRUE, check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$labels, c(AGE = "Alter", BMI = "Body mass index"))
  testthat::expect_equal(dictionary$categories$label, "niedrig")
  testthat::expect_true(dictionary$categories$missing)
})

test_that("internal_opal_dictionary returns NULL for a connection that is not a DSConnection object at all", {
  testthat::expect_null(internal_opal_dictionary(list(opal = structure(list(), class = "opal")), "STUDY.TABLE_A"))
})
