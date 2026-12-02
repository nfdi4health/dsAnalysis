test_that("initVariables writes each variable's type, range or categories, studies and label from the servers", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()

  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns), "Wrote 11 variables")
  testthat::expect_equal(path, file.path(cnsim$project, "config/variables.yml"))
  written <- yaml::read_yaml(path)$variables
  by_name <- stats::setNames(written, vapply(written, function(v) v$name, character(1)))

  tsc <- by_name$LAB_TSC
  testthat::expect_equal(tsc$type, "continuous")
  testthat::expect_equal(tsc$label, "Total Serum Cholesterol")    # "(en) " removed
  testthat::expect_equal(unlist(tsc$studies), c("sim1", "sim2", "sim3"))
  #### the 25% and 75% quantiles lie inside the real values, never at their ends
  real <- c(cnsim$real$sim1$LAB_TSC, cnsim$real$sim2$LAB_TSC, cnsim$real$sim3$LAB_TSC)
  testthat::expect_length(tsc$range, 2)
  testthat::expect_gt(tsc$range[[1]], min(real, na.rm = TRUE))
  testthat::expect_lt(tsc$range[[2]], max(real, na.rm = TRUE))

  gender <- by_name$GENDER
  testthat::expect_equal(gender$type, "categorical")
  testthat::expect_equal(names(gender$categories), c("0", "1"))
  testthat::expect_null(gender$range)

  #### the file starts with the header saying what it is sent to
  testthat::expect_match(readLines(path)[1], "^# Written by dsAnalysis::initVariables\\(\\)")
})

test_that("initVariables keeps the analyst's labels and added fields on a re-run", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "variables.yml")
  dir.create(dirname(path))
  writeLines(c("variables:",
               "  - name: GENDER",
               "    label: Sex at birth",
               "    type: categorical",
               "    categories: {'0': male, '1': ''}",
               "    note: coded by the study",
               "  - name: GONE",
               "    label: Not on the servers any more",
               "    type: continuous"), path)

  testthat::expect_message(dsAnalysis::initVariables(datasources = cnsim$conns), "removed: GONE")
  written <- yaml::read_yaml(path)$variables
  gender <- Find(function(v) v$name == "GENDER", written)
  testthat::expect_equal(gender$label, "Sex at birth")
  testthat::expect_equal(gender$categories[["0"]], "male")
  testthat::expect_equal(gender$note, "coded by the study")
  testthat::expect_null(Find(function(v) v$name == "GONE", written))
})

test_that("initVariables rejects datasources that aren't DSConnection objects", {
  err <- testthat::expect_error(dsAnalysis::initVariables(datasources = list(a = "not_a_connection")))
  testthat::expect_equal(err$message, "The 'datasources' were expected to be a list of DSConnection-class objects")
})

test_that("internal_login_tables reads the tables of the login template without running it", {
  login <- tempfile(fileext = ".R")
  on.exit(unlink(login))
  file.copy(internal_find_script("datashield/01_DS_Login.R"), login)
  write(c("builder$append(server = 'secret_one', url = 'x', table = Sys.getenv('T'), driver = 'OpalDriver')"),
        login, append = TRUE)

  tables <- internal_login_tables(login)
  testthat::expect_equal(tables[["DEMO_OBIBA_1"]], "CNSIM.CNSIM1")
  testthat::expect_length(tables, 3)
  testthat::expect_equal(internal_login_tables(tempfile()), character(0))
})

test_that("internal_opal_dictionary reads labels, category labels and missing codes of an Opal table", {
  testthat::skip_if_not_installed("opalr")
  connection <- methods::new("OpalConnection", name = "study1", opal = structure(list(), class = "opal"))
  seen <- NULL
  testthat::local_mocked_bindings(opal.table_dictionary_get = function(opal, project, table){
    seen <<- c(project, table)
    list(variables = data.frame(name = c("SMOKE", "AGE"), `label:en` = c("Smoking status", NA), check.names = FALSE),
         categories = data.frame(variable = "SMOKE", name = c("0", "1", "99"), missing = c(FALSE, FALSE, TRUE),
                                 `label:en` = c("never", "ever", "unknown"), check.names = FALSE))
  }, .package = "opalr")

  dictionary <- internal_opal_dictionary(connection, "STUDY.TABLE_A", "en")
  testthat::expect_equal(seen, c("STUDY", "TABLE_A"))
  testthat::expect_equal(dictionary$labels[["SMOKE"]], "Smoking status")
  testthat::expect_equal(dictionary$labels[["AGE"]], "")
  testthat::expect_equal(dictionary$categories$missing, c(FALSE, FALSE, TRUE))
  testthat::expect_equal(dictionary$categories$label[2], "ever")

  #### no table known, or not an Opal connection: nothing to read
  testthat::expect_null(internal_opal_dictionary(connection, NA_character_))
  testthat::expect_null(internal_opal_dictionary(list(), "STUDY.TABLE_A"))
})

test_that("internal_variables_yaml writes a file that reads back as the same entries", {
  entries <- list(list(name = "SMOKE", label = "Smoking \"status\"", type = "categorical",
                       categories = list(`0` = "never", `1` = ""), missing_codes = list("99"),
                       studies = list("s1", "s2"), note = "added by hand"),
                  list(name = "AGE", label = "", type = "integer", range = list(18, 79), studies = list("s1")))
  lines <- internal_variables_yaml(entries)
  testthat::expect_true("    range: [18, 79]" %in% lines)
  back <- yaml::yaml.load(paste(lines, collapse = "\n"))$variables
  testthat::expect_equal(back[[1]]$label, "Smoking \"status\"")
  testthat::expect_equal(back[[1]]$categories, list(`0` = "never", `1` = ""))
  testthat::expect_equal(back[[1]]$missing_codes, "99")
  testthat::expect_equal(back[[1]]$note, "added by hand")
  testthat::expect_equal(back[[2]]$range, c(18L, 79L))
})

test_that("initVariables messages about servers without an Opal dictionary and writes the file at a given relative path", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  
  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns, file = "meta/vars.yml"),
                           "No Opal dictionary read for sim1, sim2, sim3")
  testthat::expect_equal(path, file.path(cnsim$project, "meta/vars.yml"))
  testthat::expect_true(file.exists(path))
  written <- yaml::read_yaml(path)$variables
  testthat::expect_length(written, 11)
  #### no Opal dictionary: every category label stays empty
  gender <- Find(function(v) v$name == "GENDER", written)
  testthat::expect_equal(unlist(gender$categories, use.names = FALSE), c("", ""))
  testthat::expect_null(gender$missing_codes)
})

test_that("initVariables writes every column of CNSIM with its type from the servers", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  
  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns), "Wrote 11 variables")
  written <- yaml::read_yaml(path)$variables
  names_written <- vapply(written, function(v) v$name, character(1))
  testthat::expect_equal(sort(names_written), sort(colnames(cnsim$real$sim1)))
  
  types <- stats::setNames(vapply(written, function(v) v$type, character(1)), names_written)
  testthat::expect_equal(types[["GENDER"]], "categorical")
  testthat::expect_equal(types[["PM_BMI_CATEGORICAL"]], "categorical")
  testthat::expect_equal(types[["LAB_HDL"]], "continuous")
  testthat::expect_equal(types[["PM_BMI_CONTINUOUS"]], "continuous")
  
  #### categorical entries carry levels and no range, continuous ones a range of two
  bmi_cat <- Find(function(v) v$name == "PM_BMI_CATEGORICAL", written)
  testthat::expect_equal(names(bmi_cat$categories), c("1", "2", "3"))
  testthat::expect_null(bmi_cat$range)
  hdl <- Find(function(v) v$name == "LAB_HDL", written)
  testthat::expect_length(hdl$range, 2)
  testthat::expect_lt(hdl$range[[1]], hdl$range[[2]])
  testthat::expect_equal(unlist(hdl$studies), c("sim1", "sim2", "sim3"))
})

test_that("initVariables leaves out variables that are neither numeric, integer nor factor and names them in a message", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  
  testthat::local_mocked_bindings(internal_variable_facts = function(x, datasources){
    if (grepl("GENDER$", x)) list(type = "other") else list(type = "continuous", range = c(1, 2))
  }, .package = "dsAnalysis")
  
  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns),
                           "Left out \\(not numeric, integer or factor\\): GENDER")
  written <- yaml::read_yaml(path)$variables
  testthat::expect_length(written, 10)
  testthat::expect_null(Find(function(v) v$name == "GENDER", written))
})

test_that("initVariables rejects an empty list of datasources", {
  err <- testthat::expect_error(dsAnalysis::initVariables(datasources = list()))
  testthat::expect_equal(err$message, "The 'datasources' were expected to be a list of DSConnection-class objects")
})

test_that("initVariables replaces the old header and keeps no comments on a re-run", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  path <- file.path(cnsim$project, "config", "variables.yml")
  dir.create(dirname(path))
  writeLines(c("# a comment of my own",
               "variables:",
               "  - name: GENDER",
               "    label: Sex at birth",
               "    type: categorical",
               "    categories: {'0': male, '1': ''}"), path)
  
  testthat::expect_message(dsAnalysis::initVariables(datasources = cnsim$conns), "Wrote 11 variables")
  lines <- readLines(path)
  testthat::expect_false("# a comment of my own" %in% lines)
  testthat::expect_match(lines[1], "^# Written by dsAnalysis::initVariables\\(\\)", fixed = FALSE)
  testthat::expect_true(any(grepl("^# range: the pooled 25% and 75% quantiles", lines)))
  testthat::expect_equal(sum(grepl("^# Written by", lines)), 1)
})

test_that("internal_studies_with_data leaves out studies where all values are missing", {
  conns <- list(a = "conn_a", b = "conn_b", c = "conn_c")
  testthat::local_mocked_bindings(
    ds.length = function(x, type, datasources) list(`length of D$X in a` = 10, `length of D$X in b` = 5, `length of D$X in c` = 8),
    ds.numNA = function(x, datasources) list(a = 2, b = 5, c = 0),
    .package = "dsBaseClient")
  testthat::expect_equal(internal_studies_with_data("D$X", conns), c("a", "c"))
})

test_that("internal_studies_with_data keeps all studies when the counts can't be read", {
  conns <- list(a = "conn_a", b = "conn_b")
  testthat::local_mocked_bindings(
    ds.length = function(x, type, datasources) stop("disclosure control"),
    ds.numNA = function(x, datasources) list(a = 0, b = 0),
    .package = "dsBaseClient")
  testthat::expect_equal(internal_studies_with_data("D$X", conns), c("a", "b"))
})

test_that("initVariables leaves out a study whose values are all missing, and a variable missing everywhere", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  #### stand-ins: LAB_TSC has no values in sim2, LAB_HDL none anywhere
  testthat::local_mocked_bindings(internal_studies_with_data = function(x, datasources){
    if (x == "D$LAB_HDL") return(character(0))
    if (x == "D$LAB_TSC") return(setdiff(names(datasources), "sim2"))
    names(datasources)
  })

  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns),
                           "all values missing in every study\\): LAB_HDL")
  written <- yaml::read_yaml(path)$variables
  by_name <- stats::setNames(written, vapply(written, function(v) v$name, character(1)))
  testthat::expect_null(by_name$LAB_HDL)
  testthat::expect_equal(unlist(by_name$LAB_TSC$studies), c("sim1", "sim3"))
  testthat::expect_length(by_name$LAB_TSC$range, 2)
})

test_that("initVariables takes labels and category labels from the Opal dictionary and leaves out missing and unknown codes", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  dictionary <- list(
    labels = list(GENDER = "Sex at birth", PM_BMI_CATEGORICAL = "BMI class"),
    categories = data.frame(
      variable = c("GENDER", "GENDER", "GENDER",
                   "PM_BMI_CATEGORICAL", "PM_BMI_CATEGORICAL", "PM_BMI_CATEGORICAL"),
      name = c("0", "1", "7", "1", "2", "3"),
      missing = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE),
      label = c("female", "male", "other", "normal", "overweight", "unknown"),
      stringsAsFactors = FALSE))
  testthat::local_mocked_bindings(internal_opal_dictionary = function(connection, table, locale) dictionary)
  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns), "Wrote 11 variables")
  written <- yaml::read_yaml(path)$variables
  by_name <- stats::setNames(written, vapply(written, function(v) v$name, character(1)))
  
  gender <- by_name$GENDER
  testthat::expect_equal(gender$label, "Sex at birth")
  #### "7" is in the dictionary but not a level in the data, so it isn't written
  testthat::expect_equal(names(gender$categories), c("0", "1"))
  testthat::expect_equal(unlist(gender$categories, use.names = FALSE), c("female", "male"))
  testthat::expect_null(gender$missing_codes)
  
  bmi <- by_name$PM_BMI_CATEGORICAL
  testthat::expect_equal(bmi$label, "BMI class")
  testthat::expect_equal(names(bmi$categories), c("1", "2"))
  testthat::expect_equal(unlist(bmi$categories, use.names = FALSE), c("normal", "overweight"))
  testthat::expect_equal(unlist(bmi$missing_codes), "3")
})

test_that("initVariables passes each server's table from the tables argument, and NA for a server not listed, to internal_opal_dictionary", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  seen <- list()
  testthat::local_mocked_bindings(internal_opal_dictionary = function(connection, table, locale){
    seen[[length(seen) + 1]] <<- list(table = table, locale = locale)
    NULL
  })
  testthat::expect_message(dsAnalysis::initVariables(datasources = cnsim$conns,
                                                     tables = list(sim1 = "P.T1", sim3 = "P.T3"),
                                                     locale = "fr"),
                           "No Opal dictionary read for sim1, sim2, sim3")
  testthat::expect_length(seen, 3)
  testthat::expect_equal(vapply(seen, function(s) s$table, character(1)),
                         c("P.T1", NA_character_, "P.T3"))
  testthat::expect_equal(unique(vapply(seen, function(s) s$locale, character(1))), "fr")
})

test_that("initVariables lists only the studies whose columns hold the variable", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  cols <- colnames(cnsim$real$sim1)
  testthat::local_mocked_bindings(
    ds.colnames = function(x, datasources) stats::setNames(
      list(cols, setdiff(cols, "LAB_TSC"), cols), names(datasources)),
    .package = "dsBaseClient")
  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns), "Wrote 11 variables")
  written <- yaml::read_yaml(path)$variables
  testthat::expect_length(written, 11)
  by_name <- stats::setNames(written, vapply(written, function(v) v$name, character(1)))
  testthat::expect_equal(unlist(by_name$LAB_TSC$studies), c("sim1", "sim3"))
  testthat::expect_equal(unlist(by_name$LAB_HDL$studies), c("sim1", "sim2", "sim3"))
})

test_that("initVariables takes the label from the first dictionary that has a non-empty one and falls back to the data's attributes", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  no_categories <- data.frame(variable = character(0), name = character(0),
                              missing = logical(0), label = character(0),
                              stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(internal_opal_dictionary = function(connection, table, locale){
    if (identical(table, "P.A")) return(list(labels = list(GENDER = ""), categories = no_categories))
    if (identical(table, "P.B")) return(list(labels = list(GENDER = "Sex from B"), categories = no_categories))
    NULL
  })
  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns,
                                                             tables = list(sim1 = "P.A", sim2 = "P.B")),
                           "Wrote 11 variables")
  written <- yaml::read_yaml(path)$variables
  by_name <- stats::setNames(written, vapply(written, function(v) v$name, character(1)))
  #### sim1's dictionary has an empty label for GENDER, so sim2's is used
  testthat::expect_equal(by_name$GENDER$label, "Sex from B")
  #### no dictionary knows LAB_TSC: the label comes from the data's attributes
  testthat::expect_equal(by_name$LAB_TSC$label, "Total Serum Cholesterol")
  #### the dictionaries carry no categories, so the category labels stay empty
  testthat::expect_equal(names(by_name$GENDER$categories), c("0", "1"))
  testthat::expect_equal(unlist(by_name$GENDER$categories, use.names = FALSE), c("", ""))
})

test_that("initVariables run twice in a row writes the identical file", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  testthat::expect_message(path <- dsAnalysis::initVariables(datasources = cnsim$conns), "Wrote 11 variables")
  first <- readLines(path)
  testthat::expect_message(dsAnalysis::initVariables(datasources = cnsim$conns), "Wrote 11 variables")
  testthat::expect_equal(readLines(path), first)
  testthat::expect_length(yaml::read_yaml(path)$variables, 11)
})

test_that("initVariables without datasources finds the connections of the session and writes the file", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  assign("conns", cnsim$conns, envir = globalenv())
  withr::defer(rm("conns", envir = globalenv()))
  testthat::expect_message(path <- dsAnalysis::initVariables(), "Wrote 11 variables")
  testthat::expect_equal(path, file.path(cnsim$project, "config/variables.yml"))
  written <- yaml::read_yaml(path)$variables
  testthat::expect_length(written, 11)
  testthat::expect_equal(sort(vapply(written, function(v) v$name, character(1))),
                         sort(colnames(cnsim$real$sim1)))
})
