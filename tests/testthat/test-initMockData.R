test_that("initMockData stops before contacting any server when the target folder exists", {
  tmp_proj <- tempfile("mockdata-exists-")
  dir.create(file.path(tmp_proj, "utils", "mock_data", "MockData_Existing"), recursive = TRUE)
  dir.create(file.path(tmp_proj, "utils", "mock_data", "MockData_New"))
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")

  overwrite_error <- function(folder){
    paste0("The folder name you have provided would overwrite an existing directory (",
           file.path(tmp_proj, "utils/mock_data", folder), "). Setup aborted.")
  }
  squish <- function(err) stringr::str_squish(stringr::str_replace_all(err$message, "\\n", ""))

  err <- testthat::expect_error(dsAnalysis::initMockData(folder_name = "MockData_Existing"))
  testthat::expect_equal(squish(err), overwrite_error("MockData_Existing"))
  testthat::expect_null(err$call)

  #### without a folder name: MockData_New
  err <- testthat::expect_error(dsAnalysis::initMockData())
  testthat::expect_equal(squish(err), overwrite_error("MockData_New"))
})

test_that("initMockData rejects datasources that aren't a list of DSConnection objects and creates no folder", {
  tmp_proj <- tempfile("mockdata-badconn-")
  dir.create(file.path(tmp_proj, "utils", "mock_data"), recursive = TRUE)
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")

  for (bad in list(list(server1 = "not_a_connection"), 42)){
    err <- testthat::expect_error(dsAnalysis::initMockData(folder_name = "MockData_Bad", datasources = bad))
    testthat::expect_equal(err$message, "The 'datasources' were expected to be a list of DSConnection-class objects")
    testthat::expect_null(err$call)
    testthat::expect_false(fs::dir_exists(file.path(tmp_proj, "utils/mock_data", "MockData_Bad")))
  }
})

test_that("initMockData writes one mock data file per server, shaped like the server data", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()

  testthat::expect_invisible(mock_path <- dsAnalysis::initMockData(folder_name = "test-mock-data", df = "D",
                                                                   datasources = cnsim$conns))

  #### the folder under utils/mock_data, one .rda per server, each holding an object named after its server
  testthat::expect_equal(mock_path, file.path(cnsim$project, "utils/mock_data", "test-mock-data"))
  testthat::expect_setequal(basename(fs::dir_ls(mock_path)), c("sim1.rda", "sim2.rda", "sim3.rda"))

  for (server in names(cnsim$real)){

    real <- cnsim$real[[server]]
    mock <- new.env()
    testthat::expect_identical(load(file.path(mock_path, paste0(server, ".rda")), envir = mock), server)
    mock_data <- mock[[server]]

    #### same columns in the same order, same rows, same missing values per variable
    testthat::expect_s3_class(mock_data, "data.frame")
    testthat::expect_identical(colnames(mock_data), colnames(real))
    testthat::expect_equal(nrow(mock_data), nrow(real))
    testthat::expect_identical(vapply(mock_data, function(x) sum(is.na(x)), 1L), vapply(real, function(x) sum(is.na(x)), 1L))

    #### numeric variables stay numeric; categorical ones are factors with the server's levels
    numeric_vars <- colnames(real)[vapply(real, is.numeric, TRUE)]
    testthat::expect_true(all(vapply(mock_data[numeric_vars], is.numeric, TRUE)))
    for (variable in colnames(real)[vapply(real, is.factor, TRUE)]){
      testthat::expect_true(is.factor(mock_data[[variable]]))
      testthat::expect_true(all(levels(mock_data[[variable]]) %in% levels(real[[variable]])))
    }
  }

  #### a second run would overwrite the folder: it stops
  testthat::expect_error(dsAnalysis::initMockData(folder_name = "test-mock-data", df = "D", datasources = cnsim$conns),
                         regexp = "would overwrite an existing")
})

test_that("initMockData keeps strictly non-negative server variables non-negative in the mock data", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()

  mock_path <- dsAnalysis::initMockData(folder_name = "mock-neg", df = "D", datasources = cnsim$conns)

  for (server in names(cnsim$real)){
    real <- cnsim$real[[server]]
    mock <- new.env()
    load(file.path(mock_path, paste0(server, ".rda")), envir = mock)

    numeric_vars <- colnames(real)[vapply(real, is.numeric, TRUE)]
    nonneg_vars <- numeric_vars[vapply(numeric_vars, function(v) min(real[[v]], na.rm = TRUE) >= 0, TRUE)]
    testthat::expect_true(length(nonneg_vars) > 0)
    for (v in nonneg_vars){
      testthat::expect_true(all(mock[[server]][[v]] >= 0, na.rm = TRUE))
    }
  }
})

test_that("initMockData writes files only for the servers in the supplied datasources subset", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()

  mock_path <- dsAnalysis::initMockData(folder_name = "mock-subset", df = "D", datasources = cnsim$conns[1])

  testthat::expect_equal(basename(fs::dir_ls(mock_path)), "sim1.rda")
  mock <- new.env()
  testthat::expect_identical(load(file.path(mock_path, "sim1.rda"), envir = mock), "sim1")
  testthat::expect_equal(nrow(mock$sim1), nrow(cnsim$real$sim1))
  testthat::expect_identical(colnames(mock$sim1), colnames(cnsim$real$sim1))
})

test_that("initMockData accepts a user-assigned data frame symbol other than D", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project(symbol = "MYDF")

  mock_path <- dsAnalysis::initMockData(folder_name = "mock-symbol", df = "MYDF", datasources = cnsim$conns)

  testthat::expect_setequal(basename(fs::dir_ls(mock_path)), c("sim1.rda", "sim2.rda", "sim3.rda"))
  mock <- new.env()
  load(file.path(mock_path, "sim2.rda"), envir = mock)
  testthat::expect_identical(colnames(mock$sim2), colnames(cnsim$real$sim2))
  testthat::expect_equal(nrow(mock$sim2), nrow(cnsim$real$sim2))
})

test_that("initMockData creates missing parent directories of utils/mock_data recursively", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  
  tmp_proj <- tempfile("mockdata-recursive-")
  dir.create(tmp_proj, recursive = TRUE)
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")
  
  cnsim <- new.env()
  utils::data("CNSIM1", "CNSIM2", "CNSIM3", "logindata.dslite.cnsim", package = "DSLite", envir = cnsim)
  assign("dslite.server",
         DSLite::newDSLiteServer(tables = list(CNSIM1 = cnsim$CNSIM1,
                                               CNSIM2 = cnsim$CNSIM2,
                                               CNSIM3 = cnsim$CNSIM3),
                                 config = DSLite::defaultDSConfiguration(include = "dsBase")),
         envir = globalenv())
  on.exit(rm("dslite.server", envir = globalenv()), add = TRUE)
  conns <- DSI::datashield.login(logins = cnsim$logindata.dslite.cnsim, assign = TRUE, symbol = "D")
  on.exit(DSI::datashield.logout(conns), add = TRUE)
  testthat::expect_false(fs::dir_exists(file.path(tmp_proj, "utils", "mock_data")))
  mock_path <- dsAnalysis::initMockData(folder_name = "mock-recursive", df = "D", datasources = conns)
  testthat::expect_true(fs::dir_exists(file.path(tmp_proj, "utils", "mock_data", "mock-recursive")))
  testthat::expect_equal(mock_path, file.path(tmp_proj, "utils/mock_data", "mock-recursive"))
  testthat::expect_setequal(basename(fs::dir_ls(mock_path)), c("sim1.rda", "sim2.rda", "sim3.rda"))
})

test_that("initMockData creates no folder when the servers cannot answer because the data frame symbol does not exist", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  
  tmp_proj <- tempfile("mockdata-nosymbol-")
  dir.create(file.path(tmp_proj, "utils", "mock_data"), recursive = TRUE)
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")
  
  cnsim <- new.env()
  utils::data("CNSIM1", "CNSIM2", "CNSIM3", "logindata.dslite.cnsim", package = "DSLite", envir = cnsim)
  assign("dslite.server",
         DSLite::newDSLiteServer(tables = list(CNSIM1 = cnsim$CNSIM1,
                                               CNSIM2 = cnsim$CNSIM2,
                                               CNSIM3 = cnsim$CNSIM3),
                                 config = DSLite::defaultDSConfiguration(include = "dsBase")),
         envir = globalenv())
  on.exit(rm("dslite.server", envir = globalenv()), add = TRUE)
  conns <- DSI::datashield.login(logins = cnsim$logindata.dslite.cnsim, assign = TRUE, symbol = "D")
  on.exit(DSI::datashield.logout(conns), add = TRUE)
  testthat::expect_error(dsAnalysis::initMockData(folder_name = "mock-nosymbol",
                                                  df = "NOT_THERE",
                                                  datasources = conns))
  testthat::expect_false(fs::dir_exists(file.path(tmp_proj, "utils/mock_data", "mock-nosymbol")))
})

test_that("initMockData writes mock data whose means of complete numeric variables are close to the server's means", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  
  tmp_proj <- tempfile("mockdata-mean-")
  dir.create(file.path(tmp_proj, "utils", "mock_data"), recursive = TRUE)
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")
  
  cnsim <- new.env()
  utils::data("CNSIM1", "CNSIM2", "CNSIM3", "logindata.dslite.cnsim", package = "DSLite", envir = cnsim)
  assign("dslite.server",
         DSLite::newDSLiteServer(tables = list(CNSIM1 = cnsim$CNSIM1,
                                               CNSIM2 = cnsim$CNSIM2,
                                               CNSIM3 = cnsim$CNSIM3),
                                 config = DSLite::defaultDSConfiguration(include = "dsBase")),
         envir = globalenv())
  on.exit(rm("dslite.server", envir = globalenv()), add = TRUE)
  conns <- DSI::datashield.login(logins = cnsim$logindata.dslite.cnsim, assign = TRUE, symbol = "D")
  on.exit(DSI::datashield.logout(conns), add = TRUE)
  mock_path <- dsAnalysis::initMockData(folder_name = "mock-mean", df = "D", datasources = conns)
  mock <- new.env()
  load(file.path(mock_path, "sim1.rda"), envir = mock)
  mock_data <- mock$sim1
  real_data <- cnsim$CNSIM1
  numeric_vars <- colnames(real_data)[vapply(real_data, is.numeric, TRUE)]
  numeric_vars <- setdiff(numeric_vars, "ID")
  testthat::expect_true(length(numeric_vars) > 0)
  for (v in numeric_vars){
    real_mean <- mean(real_data[[v]], na.rm = TRUE)
    real_sd <- stats::sd(real_data[[v]], na.rm = TRUE)
    mock_mean <- mean(mock_data[[v]], na.rm = TRUE)
    testthat::expect_lt(abs(mock_mean - real_mean), 0.5 * real_sd)
  }
})

test_that("initMockData uses MockData_New as the default folder name and writes one file per server", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  mock_path <- dsAnalysis::initMockData(df = "D", datasources = cnsim$conns)
  testthat::expect_equal(mock_path, file.path(cnsim$project, "utils/mock_data", "MockData_New"))
  testthat::expect_true(fs::dir_exists(mock_path))
  testthat::expect_setequal(basename(fs::dir_ls(mock_path)), c("sim1.rda", "sim2.rda", "sim3.rda"))
})

test_that("initMockData does not create the target folder when the datasources are not a list of connections", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  err <- testthat::expect_error(dsAnalysis::initMockData(folder_name = "mock-nulllist", df = "D",
                                                        datasources = list(sim1 = cnsim$conns[[1]], sim2 = NULL)))
  testthat::expect_equal(err$message, "The 'datasources' were expected to be a list of DSConnection-class objects")
  testthat::expect_false(fs::dir_exists(file.path(cnsim$project, "utils/mock_data", "mock-nulllist")))
})

test_that("initMockData writes mock data for two servers whose row counts match each server's own number of rows", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  mock_path <- dsAnalysis::initMockData(folder_name = "mock-two", df = "D", datasources = cnsim$conns[c(1, 3)])
  testthat::expect_setequal(basename(fs::dir_ls(mock_path)), c("sim1.rda", "sim3.rda"))
  mock <- new.env()
  load(file.path(mock_path, "sim1.rda"), envir = mock)
  load(file.path(mock_path, "sim3.rda"), envir = mock)
  testthat::expect_equal(nrow(mock$sim1), nrow(cnsim$real$sim1))
  testthat::expect_equal(nrow(mock$sim3), nrow(cnsim$real$sim3))
  testthat::expect_false(nrow(mock$sim1) == nrow(mock$sim3))
})

test_that("initMockData writes mock data for a server whose data frame has only numeric columns and no missing values", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  
  tmp_proj <- tempfile("mockdata-numonly-")
  dir.create(file.path(tmp_proj, "utils", "mock_data"), recursive = TRUE)
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")
  
  #### a table without factors and without NAs: no categorical variables, nothing to blank out
  set.seed(11)
  num_only <- data.frame(POS = stats::runif(120, 2, 12), NEG = stats::rnorm(120, 0, 2))
  
  logins <- new.env()
  utils::data("logindata.dslite.cnsim", package = "DSLite", envir = logins)
  assign("dslite.server",
         DSLite::newDSLiteServer(tables = list(CNSIM1 = num_only),
                                 config = DSLite::defaultDSConfiguration(include = "dsBase")),
         envir = globalenv())
  on.exit(rm("dslite.server", envir = globalenv()), add = TRUE)
  conns <- DSI::datashield.login(logins = logins$logindata.dslite.cnsim[1, ], assign = TRUE, symbol = "D")
  on.exit(DSI::datashield.logout(conns), add = TRUE)
  mock_path <- dsAnalysis::initMockData(folder_name = "mock-numonly", df = "D", datasources = conns)
  
  testthat::expect_equal(basename(fs::dir_ls(mock_path)), "sim1.rda")
  mock <- new.env()
  testthat::expect_identical(load(file.path(mock_path, "sim1.rda"), envir = mock), "sim1")
  testthat::expect_s3_class(mock$sim1, "data.frame")
  testthat::expect_identical(colnames(mock$sim1), c("POS", "NEG"))
  testthat::expect_equal(nrow(mock$sim1), 120)
  testthat::expect_false(any(vapply(mock$sim1, is.factor, TRUE)))
  testthat::expect_equal(sum(is.na(mock$sim1)), 0)
})

test_that("initMockData keeps negative values for a server variable whose minimum is negative and writes none for a strictly positive one", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  
  tmp_proj <- tempfile("mockdata-negvar-")
  dir.create(file.path(tmp_proj, "utils", "mock_data"), recursive = TRUE)
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")
  
  set.seed(11)
  num_only <- data.frame(POS = stats::runif(120, 2, 12), NEG = stats::rnorm(120, 0, 2))
  
  logins <- new.env()
  utils::data("logindata.dslite.cnsim", package = "DSLite", envir = logins)
  assign("dslite.server",
         DSLite::newDSLiteServer(tables = list(CNSIM1 = num_only),
                                 config = DSLite::defaultDSConfiguration(include = "dsBase")),
         envir = globalenv())
  on.exit(rm("dslite.server", envir = globalenv()), add = TRUE)
  conns <- DSI::datashield.login(logins = logins$logindata.dslite.cnsim[1, ], assign = TRUE, symbol = "D")
  on.exit(DSI::datashield.logout(conns), add = TRUE)
  mock_path <- dsAnalysis::initMockData(folder_name = "mock-negvar", df = "D", datasources = conns)
  
  mock <- new.env()
  load(file.path(mock_path, "sim1.rda"), envir = mock)
  
  #### NEG has negative values on the server, so they are not pushed up to zero
  testthat::expect_lt(min(mock$sim1$NEG), 0)
  #### POS is strictly positive on the server, so the mock variable is never negative
  testthat::expect_true(all(mock$sim1$POS >= 0))
})

test_that("initMockData reproduces a server numeric variable's mean and standard deviation within a quarter of its standard deviation", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  
  tmp_proj <- tempfile("mockdata-moments-")
  dir.create(file.path(tmp_proj, "utils", "mock_data"), recursive = TRUE)
  on.exit(unlink(tmp_proj, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(here = function(...) file.path(tmp_proj, ...), .package = "here")
  
  set.seed(11)
  num_only <- data.frame(POS = stats::runif(120, 2, 12), NEG = stats::rnorm(120, 0, 2))
  
  logins <- new.env()
  utils::data("logindata.dslite.cnsim", package = "DSLite", envir = logins)
  assign("dslite.server",
         DSLite::newDSLiteServer(tables = list(CNSIM1 = num_only),
                                 config = DSLite::defaultDSConfiguration(include = "dsBase")),
         envir = globalenv())
  on.exit(rm("dslite.server", envir = globalenv()), add = TRUE)
  conns <- DSI::datashield.login(logins = logins$logindata.dslite.cnsim[1, ], assign = TRUE, symbol = "D")
  on.exit(DSI::datashield.logout(conns), add = TRUE)
  mock_path <- dsAnalysis::initMockData(folder_name = "mock-moments", df = "D", datasources = conns)
  
  mock <- new.env()
  load(file.path(mock_path, "sim1.rda"), envir = mock)
  
  real_sd <- stats::sd(num_only$POS)
  testthat::expect_lt(abs(mean(mock$sim1$POS) - mean(num_only$POS)), 0.25 * real_sd)
  testthat::expect_lt(abs(stats::sd(mock$sim1$POS) - real_sd), 0.25 * real_sd)
})

test_that("initMockData writes identical mock data for two runs started from the same random seed", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  set.seed(4321)
  path1 <- dsAnalysis::initMockData(folder_name = "mock-seed-1", df = "D", datasources = cnsim$conns)
  set.seed(4321)
  path2 <- dsAnalysis::initMockData(folder_name = "mock-seed-2", df = "D", datasources = cnsim$conns)
  
  first <- new.env()
  second <- new.env()
  for (server in c("sim1", "sim2", "sim3")){
    load(file.path(path1, paste0(server, ".rda")), envir = first)
    load(file.path(path2, paste0(server, ".rda")), envir = second)
  }
  
  testthat::expect_equal(nrow(first$sim1), nrow(cnsim$real$sim1))
  testthat::expect_identical(first$sim1, second$sim1)
  testthat::expect_identical(first$sim2, second$sim2)
  testthat::expect_identical(first$sim3, second$sim3)
})

test_that("initMockData uses the connections found in the global environment when datasources is NULL and assigns no server objects there", {
  testthat::skip_if_not_installed("DSLite")
  testthat::skip_if_not_installed("dsBase")
  cnsim <- local_cnsim_project()
  assign("conns", cnsim$conns, envir = globalenv())
  on.exit(rm("conns", envir = globalenv()), add = TRUE)
  mock_path <- dsAnalysis::initMockData(folder_name = "mock-find")
  
  testthat::expect_equal(mock_path, file.path(cnsim$project, "utils/mock_data", "mock-find"))
  testthat::expect_setequal(basename(fs::dir_ls(mock_path)), c("sim1.rda", "sim2.rda", "sim3.rda"))
  
  #### the data frames are built inside the function, not left behind in the global environment
  testthat::expect_false(exists("sim1", envir = globalenv(), inherits = FALSE))
  testthat::expect_false(exists("sim2", envir = globalenv(), inherits = FALSE))
  testthat::expect_false(exists("sim3", envir = globalenv(), inherits = FALSE))
})
