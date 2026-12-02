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

test_that("internal_opal_dictionary returns NULL when the table is NA and when the table has no project prefix", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::expect_null(internal_opal_dictionary(connection, NA_character_))
  testthat::expect_null(internal_opal_dictionary(connection, "CNSIM1"))
})

test_that("internal_opal_dictionary returns NULL when opalr fails to read the dictionary", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table) stop("no such table"),
                                  .package = "opalr")
  testthat::expect_null(internal_opal_dictionary(connection, "STUDY.MISSING"))
})

test_that("internal_opal_dictionary returns NULL when the dictionary has no variables element", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(categories = data.frame(variable = "SMOKE", name = "0", label = "never", check.names = FALSE))
  }, .package = "opalr")
  testthat::expect_null(internal_opal_dictionary(connection, "STUDY.TABLE_A"))
})

test_that("internal_opal_dictionary splits the table at the first dot only and passes project and table name to opalr", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  captured <- list()
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    captured <<- list(project = project, table = table)
    list(variables = data.frame(name = "AGE", label = "Age in years", check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE.A")
  testthat::expect_equal(captured$project, "STUDY")
  testthat::expect_equal(captured$table, "TABLE.A")
  testthat::expect_equal(dictionary$labels, c(AGE = "Age in years"))
})

test_that("internal_opal_dictionary returns an empty categories frame with the four typed columns when the dictionary has no categories", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("AGE", "BMI"),
                                `label:en` = c("Age in years", "Body mass index"), check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$labels, c(AGE = "Age in years", BMI = "Body mass index"))
  testthat::expect_equal(nrow(dictionary$categories), 0L)
  testthat::expect_equal(names(dictionary$categories), c("variable", "name", "label", "missing"))
  testthat::expect_true(is.character(dictionary$categories$variable))
  testthat::expect_true(is.character(dictionary$categories$name))
  testthat::expect_true(is.character(dictionary$categories$label))
  testthat::expect_true(is.logical(dictionary$categories$missing))
})

test_that("internal_opal_dictionary marks all categories as not missing when the dictionary has no missing column", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = "SMOKE", label = "Smoking status", check.names = FALSE),
         categories = data.frame(variable = c("SMOKE", "SMOKE"), name = c("0", "1"),
                                 label = c("no", "yes"), check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$categories$variable, c("SMOKE", "SMOKE"))
  testthat::expect_equal(dictionary$categories$name, c("0", "1"))
  testthat::expect_equal(dictionary$categories$label, c("no", "yes"))
  testthat::expect_equal(dictionary$categories$missing, c(FALSE, FALSE))
})

test_that("internal_opal_dictionary uses the requested locale's label column and ignores labels of other locales", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("AGE", "BMI"),
                                `label:de` = c("Alter in Jahren", NA),
                                `label:en` = c("Age in years", "Body mass index"),
                                label = c(NA, "Koerpermassenindex"), check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "de")
  testthat::expect_equal(dictionary$labels, c(AGE = "Alter in Jahren", BMI = "Koerpermassenindex"))
})

test_that("internal_opal_dictionary falls back to the label without a locale when the locale's label is an empty string", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = "AGE", `label:en` = "", label = "Age in years", check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$labels, c(AGE = "Age in years"))
})

test_that("internal_opal_dictionary returns empty labels named after the variables when the dictionary has no label column", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    list(variables = data.frame(name = c("AGE", "BMI"), entityType = c("Participant", "Participant"),
                                check.names = FALSE))
  }, .package = "opalr")
  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(dictionary$labels, c(AGE = "", BMI = ""))
  testthat::expect_equal(nrow(dictionary$categories), 0L)
})
