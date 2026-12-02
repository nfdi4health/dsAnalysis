test_that("initProject without a path stops outside an interactive session and creates nothing", {
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp)

  err <- testthat::expect_error(dsAnalysis::initProject(name = "my-analysis"))
  testthat::expect_match(err$message, "No project created")
  testthat::expect_null(err$call)

  for (bad in list(NULL, "", c("a", "b"), 42)) {
    testthat::expect_error(dsAnalysis::initProject(path = bad, name = "my-analysis"), "provide the folder")
  }
  testthat::expect_error(dsAnalysis::initProject(path = tmp), "provide a path name for the project")

  testthat::expect_length(list.files(tmp, all.files = TRUE, no.. = TRUE), 0)
})

test_that("initProject without a path asks before using the home directory", {
  home <- local_home()
  asked <- NULL
  testthat::local_mocked_bindings(internal_confirm = function(question){
    asked <<- question
    FALSE
  })

  testthat::expect_error(dsAnalysis::initProject(name = "my-analysis"), "No project created")
  testthat::expect_equal(asked, paste0("Create the project in ", file.path(fs::path_expand("~"), "my-analysis"), "?"))
  testthat::expect_false(dir.exists(file.path(home, "my-analysis")))

  #### a yes goes on with the home directory: here up to the existing-folder check
  dir.create(file.path(home, "my-analysis"))
  testthat::local_mocked_bindings(internal_confirm = function(question) TRUE)
  testthat::expect_error(dsAnalysis::initProject(name = "my-analysis"), "would overwrite an existing")
})

test_that("internal_confirm never asks outside an interactive session", {
  testthat::expect_false(internal_confirm("Create it?"))
})

test_that("initProject stops before creating anything when the project folder exists", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "taken"))
  err <- testthat::expect_error(dsAnalysis::initProject(path = tmp, name = "taken"))
  testthat::expect_match(err$message, "would overwrite an existing")
  testthat::expect_equal(list.files(file.path(tmp, "taken")), character(0))
})

test_that("initProject checks name before path, so a missing name errors even with a bad path", {
  err <- testthat::expect_error(dsAnalysis::initProject(path = 42, name = NULL))
  testthat::expect_match(err$message, "provide a path name for the project")
  testthat::expect_null(err$call)
})

test_that("initProject rejects a non-logical switch_to_proj after a confirmed home directory and creates nothing", {
  home <- local_home()
  testthat::local_mocked_bindings(internal_confirm = function(question) TRUE)
  err <- testthat::expect_error(dsAnalysis::initProject(name = "my-analysis", switch_to_proj = "yes"))
  testthat::expect_match(err$message, "switch_to_proj has to be logical")
  testthat::expect_null(err$call)
  testthat::expect_false(dir.exists(file.path(home, "my-analysis")))
})

test_that("initProject treats path = 'home' like the home directory when checking for an existing folder", {
  home <- local_home()
  dir.create(file.path(home, "taken"))
  err <- testthat::expect_error(dsAnalysis::initProject(path = "home", name = "taken"))
  testthat::expect_match(err$message, "would overwrite an existing")
  testthat::expect_match(err$message, file.path(fs::path_expand("~"), "taken"), fixed = TRUE)
  testthat::expect_equal(list.files(file.path(home, "taken")), character(0))
})

test_that("initProject with a path never asks for confirmation", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "taken"))
  asked <- 0L
  testthat::local_mocked_bindings(internal_confirm = function(question){
    asked <<- asked + 1L
    FALSE
  })
  testthat::expect_error(dsAnalysis::initProject(path = tmp, name = "taken"), "would overwrite an existing")
  testthat::expect_equal(asked, 0L)
})

test_that("initProject rejects a non-logical switch_to_proj before the existing-folder check", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "taken"))
  err <- testthat::expect_error(dsAnalysis::initProject(path = tmp, name = "taken", switch_to_proj = 1))
  testthat::expect_match(err$message, "switch_to_proj has to be logical")
  testthat::expect_null(err$call)
  testthat::expect_equal(list.files(tmp, all.files = TRUE, no.. = TRUE), "taken")
})

test_that("initProject creates the full folder structure and copies the standard scripts, placeholders and config files into the new project", {
  tmp <- withr::local_tempdir()
  proj <- file.path(tmp, "my-analysis")
  
  #### the CNSIM downloads cannot run in a test: the function is halted at the
  #### .Renviron write, the last step before download.file()
  real_write_over <- usethis::write_over
  testthat::local_mocked_bindings(
    write_over = function(path, lines, ...) {
      if (basename(path) == ".Renviron") {
        stop("halted before the downloads", call. = FALSE)
      }
      real_write_over(path, lines, ...)
    },
    .package = "usethis"
  )
  testthat::expect_error(dsAnalysis::initProject(path = tmp, name = "my-analysis"),
                         "halted before the downloads")
  
  dirs <- c("R", "results", "results/tables", "results/figures",
            "utils", "utils/mock_data", "utils/mock_data/demo_obiba",
            "utils/data_dictionary", "utils/setup",
            "citations", "config", ".github/workflows")
  testthat::expect_equal(dir.exists(file.path(proj, dirs)), rep(TRUE, length(dirs)))
  
  files <- c("R/main.R", "R/01_DS_Login.R", "R/99_DSLiteLearning.R", "R/99_package_citations.R",
             "results/tables/placeholder.txt", "results/figures/placeholder.txt",
             "utils/setup/01_DSLite_Setup.R", "config.yml", "config/analysis-plan.yml",
             ".github/workflows/datashield-analysis-suggest.yml", "README.md", "dependencies.R")
  testthat::expect_equal(file.exists(file.path(proj, files)), rep(TRUE, length(files)))
  
  testthat::expect_equal(unname(tools::md5sum(file.path(proj, "R/main.R"))),
                         unname(tools::md5sum(internal_find_script("datashield/main.R"))))
  testthat::expect_equal(unname(tools::md5sum(file.path(proj, "config/analysis-plan.yml"))),
                         unname(tools::md5sum(internal_find_script("utils/analysis-plan.yml"))))
  
  #### the mock data is only downloaded, so its folder stays empty
  testthat::expect_equal(list.files(file.path(proj, "utils/mock_data/demo_obiba")), character(0))
})

test_that("initProject adds the DataSHIELD lines to the project .gitignore and writes the 16 standard .Renviron lines", {
  tmp <- withr::local_tempdir()
  proj <- file.path(tmp, "my-analysis")
  renviron <- NULL
  
  real_write_over <- usethis::write_over
  testthat::local_mocked_bindings(
    write_over = function(path, lines, ...) {
      if (basename(path) == ".Renviron") {
        renviron <<- lines
        stop("halted before the downloads", call. = FALSE)
      }
      real_write_over(path, lines, ...)
    },
    .package = "usethis"
  )
  testthat::expect_error(dsAnalysis::initProject(path = tmp, name = "my-analysis"),
                         "halted before the downloads")
  
  gitignore <- readLines(file.path(proj, ".gitignore"))
  testthat::expect_true(all(c(".Renviron",
                              "results/figures/*", "!results/figures/placeholder.txt",
                              "results/tables/*", "!results/tables/placeholder.txt") %in% gitignore))
  #### write_union keeps what usethis::create_project() put there
  testthat::expect_true(".Rproj.user" %in% gitignore)
  
  testthat::expect_length(renviron, 16)
  testthat::expect_equal(renviron[1], "R_CONFIG_ACTIVE = 'production'")
  testthat::expect_true(all(c("OBIBA1_TABLE = 'CNSIM.CNSIM1'",
                              "OBIBA2_TABLE = 'CNSIM.CNSIM2'",
                              "OBIBA3_TABLE = 'CNSIM.CNSIM3'") %in% renviron))
  testthat::expect_equal(sum(grepl("^OBIBA[1-3]_URL = 'https://opal-demo.obiba.org/'$", renviron)), 3L)
  testthat::expect_equal(sum(grepl("^OBIBA[1-3]_USER = 'dsuser'$", renviron)), 3L)
  testthat::expect_false(file.exists(file.path(proj, ".Renviron")))
})

test_that("initProject with an empty name errors on the existing folder check and creates nothing", {
  tmp <- withr::local_tempdir()
  err <- testthat::expect_error(dsAnalysis::initProject(path = tmp, name = ""))
  testthat::expect_match(err$message, "would overwrite an existing")
  testthat::expect_null(err$call)
  testthat::expect_length(list.files(tmp, all.files = TRUE, no.. = TRUE), 0)
})

test_that("initProject resolves a relative path against the working directory when checking for an existing folder", {
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp)
  dir.create("taken")
  err <- testthat::expect_error(dsAnalysis::initProject(path = ".", name = "taken"))
  testthat::expect_match(err$message, "would overwrite an existing")
  testthat::expect_match(err$message, "./taken", fixed = TRUE)
  testthat::expect_equal(list.files(".", all.files = TRUE, no.. = TRUE), "taken")
})

test_that("initProject checks the path before switch_to_proj, so an empty path errors even with a non-logical switch_to_proj", {
  err <- testthat::expect_error(dsAnalysis::initProject(path = "", name = "my-analysis", switch_to_proj = "yes"))
  testthat::expect_match(err$message, "provide the folder")
  testthat::expect_null(err$call)
})
