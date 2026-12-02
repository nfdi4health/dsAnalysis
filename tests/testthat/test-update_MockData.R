#
#
# test_that("project setup structure", {
#
#   #### Testing that all top-level folders and files are created as expected
#   test_name <- "testproj-123"
#   tmp_path <- fs::path_temp()
#   tmp_path_to_proj <- mepr::initialize_project(path = tmp_path, name = test_name)
#
#   file_structure_top <- fs::dir_ls(path = tmp_path_to_proj,
#                                    all = TRUE)
#
#   expect_elements <- c(".gitignore",
#                        #".Renviron",
#                        ".Rprofile",
#                        #"config.yml",
#                        "citations",
#                        "data",
#                        "data-raw",
#                        "R",
#                        "README.md",
#                        "renv",
#                        "renv.lock",
#                        "results",
#                        paste0(test_name, ".Rproj"))
#
#   expected_paths <- paste0(tmp_path_to_proj, "/", expect_elements)
#
#   testthat::expect_setequal(file_structure_top,
#                             expected_paths)
#
#
#   #### Testing whether important elements exist in the .gitignore file
#   gitignore_lines_expected <- c(".Renviron",
#                                 "data/*",
#                                 "!data/placeholder.txt",
#                                 "data-raw/*",
#                                 "!data-raw/placeholder.txt",
#                                 "results/plots/*",
#                                 "!results/plots/placeholder.txt",
#                                 "results/tables/*",
#                                 "!results/tables/placeholder.txt")
#
#   gitignore_lines_created <- readLines(con = paste0(tmp_path_to_proj, "/", ".gitignore"))
#
#   testthat::expect_true(all(gitignore_lines_expected %in% gitignore_lines_created))
#
#
#   #### testing whether important packages have been written to the renv.lock file
#
#   renv_lock_file <- paste0(tmp_path_to_proj, "/", "renv.lock")
#   renv_lock_data <- rjson::fromJSON(paste(readLines(renv_lock_file), collapse = ""))[[2]]
#   installed_package_names <- names(renv_lock_data)
#
#   renv_lock_expected <- c("survival",
#                           "tidyverse",
#                           "here",
#                           "pak")
#
#   testthat::expect_true(all(renv_lock_expected %in% installed_package_names))
#
#
#   #### Testing whether the function stops when no name has been provided
#   error_message <- testthat::expect_error(mepr::initialize_project(path = tmp_path))
#
#   #### Testing that the error message is consistent
#   testthat::expect_equal(error_message$message,
#                          paste0("Please provide a path name for the project to be created."))
#
#
#   #### Testing whether the function stops when it would overwrite a folder directory
#   error_message2 <- testthat::expect_error(mepr::initialize_project(path = tmp_path, name = test_name))
#   error_message2_message <- stringr::str_replace_all(string = error_message2$message,
#                                                      pattern = "\\n",
#                                                      replacement = "")
#   error_message2_message <- stringr::str_squish(error_message2_message)
#
#   if(cfg_dir_overwrite){
#
#     #### Testing that the error message is consistent
#     testthat::expect_equal(error_message2_message,
#                            paste0("The path and name you have provided would overwrite an existing directory (", tmp_path_to_proj , "). Setup aborted."))
#
#   }
#
# })
#
#
#
#
#
#

test_that("update_MockData() stops with a message about naming a folder when folder_name is NULL", {
  err <- expect_error(update_MockData())
  expect_equal(err$message, "You need to name a folder that contains the mock data.")
})

test_that("update_MockData() stops and leaves the setup file untouched when table_names has a different length than the mock data files", {
  project <- withr::local_tempdir()
  md <- file.path(project, "utils", "mock_data", "mock")
  dir.create(md, recursive = TRUE)
  dir.create(file.path(project, "utils", "setup"), recursive = TRUE)
  file.create(file.path(md, c("sim1.rda", "sim2.rda", "sim3.rda")))
  setup_template <- c(
    "#### DSLite setup",
    "#### Step 1: Loading necessary libraries",
    "library(DSLite)",
    "#### Step 2: Import of mock data files",
    'load(file = here::here("utils/mock_data/old", "old1.rda"))',
    "",
    "#### Step 3: Defining the server-side data in a new dslite server",
    "dslite.server <<- DSLite::newDSLiteServer(tables=list(OLD1 = old1))",
    "",
    "#### Step 4: Defining the server-side settings",
    'dslite.server$config(DSLite::defaultDSConfiguration(include = c("dsBase")))',
    "#### Step 5: Building the logindata object",
    'logindata.dslite.data <- data.frame(server = c("old1"))',
    "",
    "#### Step 6: Login to the different DSLite Servers",
    'connections <- DSI::datashield.login(logins = logindata.dslite.data, assign = TRUE, symbol = "D")',
    "#### Step 7: Cleaning the environment",
    'rm(list = c("old1"))')
  setup_file <- file.path(project, "utils", "setup", "01_DSLite_Setup.R")
  writeLines(setup_template, setup_file)
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  err <- expect_error(update_MockData(folder_name = "mock", table_names = c("TAB1", "TAB2")))
  expect_equal(err$message, "The length of the provided table names and mock data files are not the same.")
  expect_equal(readLines(setup_file), setup_template)
})

test_that("update_MockData() keeps the code of steps 1, 4, 6 and 7 and everything before step 1 unchanged", {
  project <- withr::local_tempdir()
  md <- file.path(project, "utils", "mock_data", "mock")
  dir.create(md, recursive = TRUE)
  dir.create(file.path(project, "utils", "setup"), recursive = TRUE)
  file.create(file.path(md, c("sim1.rda", "sim2.rda", "sim3.rda")))
  setup_template <- c(
    "#### DSLite setup",
    "#### Step 1: Loading necessary libraries",
    "library(DSLite)",
    "#### Step 2: Import of mock data files",
    'load(file = here::here("utils/mock_data/old", "old1.rda"))',
    "",
    "#### Step 3: Defining the server-side data in a new dslite server",
    "dslite.server <<- DSLite::newDSLiteServer(tables=list(OLD1 = old1))",
    "",
    "#### Step 4: Defining the server-side settings",
    'dslite.server$config(DSLite::defaultDSConfiguration(include = c("dsBase")))',
    "#### Step 5: Building the logindata object",
    'logindata.dslite.data <- data.frame(server = c("old1"))',
    "",
    "#### Step 6: Login to the different DSLite Servers",
    'connections <- DSI::datashield.login(logins = logindata.dslite.data, assign = TRUE, symbol = "D")',
    "#### Step 7: Cleaning the environment",
    'rm(list = c("old1"))')
  setup_file <- file.path(project, "utils", "setup", "01_DSLite_Setup.R")
  writeLines(setup_template, setup_file)
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  update_MockData(folder_name = "mock", table_names = c("TAB1", "TAB2", "TAB3"))
  
  out <- readLines(setup_file)
  i4 <- which(out == "#### Step 4: Defining the server-side settings")
  i5 <- which(out == "#### Step 5: Building the logindata object")
  i6 <- which(out == "#### Step 6: Login to the different DSLite Servers")
  
  expect_equal(out[1:3], setup_template[1:3])
  expect_equal(out[i4:(i5 - 1)], setup_template[10:11])
  expect_equal(out[i6:length(out)], setup_template[15:18])
  expect_false(any(grepl("old1", out[1:(i6 - 1)], fixed = TRUE)))
})

test_that("update_MockData() messages about the 01_DS_Login.R file and takes server and table names from its builder$append blocks when table_names is NULL", {
  project <- withr::local_tempdir()
  md <- file.path(project, "utils", "mock_data", "mock")
  dir.create(md, recursive = TRUE)
  dir.create(file.path(project, "utils", "setup"), recursive = TRUE)
  dir.create(file.path(project, "R"), recursive = TRUE)
  file.create(file.path(md, c("sim1.rda", "sim2.rda", "sim3.rda")))
  setup_template <- c(
    "#### DSLite setup",
    "#### Step 1: Loading necessary libraries",
    "library(DSLite)",
    "#### Step 2: Import of mock data files",
    'load(file = here::here("utils/mock_data/old", "old1.rda"))',
    "",
    "#### Step 3: Defining the server-side data in a new dslite server",
    "dslite.server <<- DSLite::newDSLiteServer(tables=list(OLD1 = old1))",
    "",
    "#### Step 4: Defining the server-side settings",
    'dslite.server$config(DSLite::defaultDSConfiguration(include = c("dsBase")))',
    "#### Step 5: Building the logindata object",
    'logindata.dslite.data <- data.frame(server = c("old1"))',
    "",
    "#### Step 6: Login to the different DSLite Servers",
    'connections <- DSI::datashield.login(logins = logindata.dslite.data, assign = TRUE, symbol = "D")',
    "#### Step 7: Cleaning the environment",
    'rm(list = c("old1"))')
  setup_file <- file.path(project, "utils", "setup", "01_DSLite_Setup.R")
  writeLines(setup_template, setup_file)
  login_template <- c(
    "builder <- DSI::newDSLoginBuilder()",
    'builder$append(server = "sim1",',
    '               url = "dslite.server",',
    '               user = "",',
    '               password = "",',
    '               table = "CNSIM.CNSIM1",',
    '               driver = "DSLiteDriver")',
    'builder$append(server = "sim2",',
    '               url = "dslite.server",',
    '               user = "",',
    '               password = "",',
    '               table = "CNSIM.CNSIM2",',
    '               driver = "DSLiteDriver")',
    'builder$append(server = "sim3",',
    '               url = "dslite.server",',
    '               user = "",',
    '               password = "",',
    '               table = "CNSIM.CNSIM3",',
    '               driver = "DSLiteDriver")',
    "logindata <- builder$build()")
  writeLines(login_template, file.path(project, "R", "01_DS_Login.R"))
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  expect_message(update_MockData(folder_name = "mock"),
                 "No table names were given")
  
  out <- readLines(setup_file)
  i3 <- which(out == "#### Step 3: Defining the server-side data in a new dslite server")
  i4 <- which(out == "#### Step 4: Defining the server-side settings")
  i5 <- which(out == "#### Step 5: Building the logindata object")
  i6 <- which(out == "#### Step 6: Login to the different DSLite Servers")
  
  expect_equal(trimws(out[(i3 + 1):(i4 - 1)]),
               c("dslite.server <<- DSLite::newDSLiteServer(tables=list(CNSIM1 = sim1,",
                 "CNSIM2 = sim2,",
                 "CNSIM3 = sim3))",
                 ""))
  
  expect_equal(trimws(out[(i5 + 1):(i6 - 1)]),
               c('logindata.dslite.data <- data.frame(server = c("sim1",',
                 '"sim2",',
                 '"sim3"),',
                 'url = "dslite.server",',
                 'user = "",',
                 'password = "",',
                 'table = c("CNSIM1",',
                 '"CNSIM2",',
                 '"CNSIM3"),',
                 'options = list(datashield.privacyControlLevel = "permissive"),',
                 'driver = "DSLiteDriver")',
                 ""))
})

test_that("update_MockData() is idempotent: a second run on the file it wrote produces exactly the same 32 lines", {
  project <- withr::local_tempdir()
  md <- file.path(project, "utils", "mock_data", "mock")
  dir.create(md, recursive = TRUE)
  dir.create(file.path(project, "utils", "setup"), recursive = TRUE)
  file.create(file.path(md, c("sim1.rda", "sim2.rda", "sim3.rda")))
  setup_template <- c(
    "#### DSLite setup",
    "#### Step 1: Loading necessary libraries",
    "library(DSLite)",
    "#### Step 2: Import of mock data files",
    'load(file = here::here("utils/mock_data/old", "old1.rda"))',
    "",
    "#### Step 3: Defining the server-side data in a new dslite server",
    "dslite.server <<- DSLite::newDSLiteServer(tables=list(OLD1 = old1))",
    "",
    "#### Step 4: Defining the server-side settings",
    'dslite.server$config(DSLite::defaultDSConfiguration(include = c("dsBase")))',
    "#### Step 5: Building the logindata object",
    'logindata.dslite.data <- data.frame(server = c("old1"))',
    "",
    "#### Step 6: Login to the different DSLite Servers",
    'connections <- DSI::datashield.login(logins = logindata.dslite.data, assign = TRUE, symbol = "D")',
    "#### Step 7: Cleaning the environment",
    'rm(list = c("old1"))')
  setup_file <- file.path(project, "utils", "setup", "01_DSLite_Setup.R")
  writeLines(setup_template, setup_file)
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  update_MockData(folder_name = "mock", table_names = c("TAB1", "TAB2", "TAB3"))
  first <- readLines(setup_file)
  
  update_MockData(folder_name = "mock", table_names = c("TAB1", "TAB2", "TAB3"))
  second <- readLines(setup_file)
  
  expect_equal(second, first)
  expect_length(second, 32)
})

test_that("update_MockData() pairs table_names with the mock data files in alphabetical order, not in creation order", {
  project <- withr::local_tempdir()
  md <- file.path(project, "utils", "mock_data", "mock")
  dir.create(md, recursive = TRUE)
  dir.create(file.path(project, "utils", "setup"), recursive = TRUE)
  file.create(file.path(md, "zeta.rda"))
  file.create(file.path(md, "alpha.rda"))
  setup_template <- c(
    "#### DSLite setup",
    "#### Step 1: Loading necessary libraries",
    "library(DSLite)",
    "#### Step 2: Import of mock data files",
    'load(file = here::here("utils/mock_data/old", "old1.rda"))',
    "",
    "#### Step 3: Defining the server-side data in a new dslite server",
    "dslite.server <<- DSLite::newDSLiteServer(tables=list(OLD1 = old1))",
    "",
    "#### Step 4: Defining the server-side settings",
    'dslite.server$config(DSLite::defaultDSConfiguration(include = c("dsBase")))',
    "#### Step 5: Building the logindata object",
    'logindata.dslite.data <- data.frame(server = c("old1"))',
    "",
    "#### Step 6: Login to the different DSLite Servers",
    'connections <- DSI::datashield.login(logins = logindata.dslite.data, assign = TRUE, symbol = "D")',
    "#### Step 7: Cleaning the environment",
    'rm(list = c("old1"))')
  setup_file <- file.path(project, "utils", "setup", "01_DSLite_Setup.R")
  writeLines(setup_template, setup_file)
  testthat::local_mocked_bindings(here = function(...) file.path(project, ...), .package = "here")
  update_MockData(folder_name = "mock", table_names = c("TA", "TZ"))
  
  out <- readLines(setup_file)
  i2 <- which(out == "#### Step 2: Import of mock data files")
  i3 <- which(out == "#### Step 3: Defining the server-side data in a new dslite server")
  i4 <- which(out == "#### Step 4: Defining the server-side settings")
  
  expect_equal(out[(i2 + 1):(i3 - 1)],
               c('load(file = here::here("utils/mock_data/mock", "alpha.rda"))',
                 'load(file = here::here("utils/mock_data/mock", "zeta.rda"))',
                 ""))
  
  expect_equal(trimws(out[(i3 + 1):(i4 - 1)]),
               c("dslite.server <<- DSLite::newDSLiteServer(tables=list(TA = alpha,",
                 "TZ = zeta))",
                 ""))
})
