test_that("internal_find_script errors with the developer-team message when the script does not exist in the package templates", {
  testthat::expect_error(
    dsAnalysis:::internal_find_script("definitely_not_a_template_file_12345.R"),
    "Could not find the file: definitely_not_a_template_file_12345\\.R\\. Please contact the developer team\\.",
    fixed = FALSE
  )
  err <- testthat::expect_error(dsAnalysis:::internal_find_script("definitely_not_a_template_file_12345.R"))
  testthat::expect_identical(err$message,
                             "Could not find the file: definitely_not_a_template_file_12345.R. Please contact the developer team.")
  testthat::expect_null(conditionCall(err))
})

test_that("internal_find_script errors when the package has no templates directory at all", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgWithoutTemplates")
  dir.create(file.path(pkg, "Meta"), recursive = TRUE)
  writeLines(c("Package: pkgWithoutTemplates", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  withr::local_libpaths(lib, action = "prefix")
  testthat::expect_error(
    dsAnalysis:::internal_find_script("anything.R", package = "pkgWithoutTemplates"),
    "Could not find the file: anything.R. Please contact the developer team.",
    fixed = TRUE
  )
})

test_that("internal_find_script returns the existing path of a template file inside an installed package", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgWithTemplates")
  dir.create(file.path(pkg, "templates"), recursive = TRUE)
  writeLines(c("Package: pkgWithTemplates", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("#### template content", file.path(pkg, "templates", "my_script.R"))
  withr::local_libpaths(lib, action = "prefix")
  res <- dsAnalysis:::internal_find_script("my_script.R", package = "pkgWithTemplates")
  testthat::expect_type(res, "character")
  testthat::expect_length(res, 1L)
  testthat::expect_true(file.exists(res))
  testthat::expect_identical(basename(res), "my_script.R")
  testthat::expect_identical(basename(dirname(res)), "templates")
  testthat::expect_identical(readLines(res), "#### template content")
})

test_that("internal_find_script errors for a package that is not installed", {
  testthat::expect_error(
    dsAnalysis:::internal_find_script("some_script.R", package = "thisPackageDoesNotExist12345"),
    "Could not find the file: some_script.R. Please contact the developer team.",
    fixed = TRUE
  )
})

test_that("internal_find_script finds a template of the dsAnalysis package itself by default, returning a path under the installed package's templates folder", {
  tpl_dir <- fs::path_package(package = "dsAnalysis", "templates")
  tpls <- list.files(tpl_dir)
  testthat::skip_if(length(tpls) == 0, "dsAnalysis ships no templates")
  first_tpl <- tpls[[1]]
  res <- dsAnalysis:::internal_find_script(first_tpl)
  testthat::expect_type(res, "character")
  testthat::expect_length(res, 1L)
  testthat::expect_true(file.exists(res))
  testthat::expect_identical(basename(res), first_tpl)
  testthat::expect_identical(basename(dirname(res)), "templates")
  testthat::expect_identical(normalizePath(res), normalizePath(file.path(tpl_dir, first_tpl)))
})

test_that("internal_find_script resolves a template inside a subfolder of templates and returns its content path", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgNestedTemplates")
  dir.create(file.path(pkg, "templates", "sub"), recursive = TRUE)
  writeLines(c("Package: pkgNestedTemplates", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("#### nested template", file.path(pkg, "templates", "sub", "nested_script.R"))
  withr::local_libpaths(lib, action = "prefix")
  res <- dsAnalysis:::internal_find_script(file.path("sub", "nested_script.R"), package = "pkgNestedTemplates")
  testthat::expect_length(res, 1L)
  testthat::expect_true(file.exists(res))
  testthat::expect_identical(basename(res), "nested_script.R")
  testthat::expect_identical(basename(dirname(res)), "sub")
  testthat::expect_identical(readLines(res), "#### nested template")
})

test_that("internal_find_script errors with the developer-team message naming the missing script when the templates folder exists but the file does not", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgEmptyTemplates")
  dir.create(file.path(pkg, "templates"), recursive = TRUE)
  writeLines(c("Package: pkgEmptyTemplates", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("#### other", file.path(pkg, "templates", "other_script.R"))
  withr::local_libpaths(lib, action = "prefix")
  err <- testthat::expect_error(
    dsAnalysis:::internal_find_script("missing_script.R", package = "pkgEmptyTemplates")
  )
  testthat::expect_identical(err$message,
                             "Could not find the file: missing_script.R. Please contact the developer team.")
  testthat::expect_null(conditionCall(err))
})

test_that("internal_find_script returns an unchanged path for the same template when the package is installed in two libraries, taking the first one on the library path", {
  make_pkg <- function(lib, content) {
    pkg <- file.path(lib, "pkgTwoLibs")
    dir.create(file.path(pkg, "templates"), recursive = TRUE)
    writeLines(c("Package: pkgTwoLibs", "Version: 0.0.1", "Type: Package",
                 "Title: Test", "Description: Test.", "License: MIT", "Author: t",
                 "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
               file.path(pkg, "DESCRIPTION"))
    writeLines(content, file.path(pkg, "templates", "dup_script.R"))
    pkg
  }
  lib_second <- withr::local_tempdir()
  lib_first <- withr::local_tempdir()
  make_pkg(lib_second, "#### second library")
  pkg_first <- make_pkg(lib_first, "#### first library")
  withr::local_libpaths(c(lib_first, lib_second), action = "prefix")
  res <- dsAnalysis:::internal_find_script("dup_script.R", package = "pkgTwoLibs")
  testthat::expect_identical(readLines(res), "#### first library")
  testthat::expect_identical(normalizePath(res),
                             normalizePath(file.path(pkg_first, "templates", "dup_script.R")))
})
