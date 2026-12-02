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

test_that("internal_find_script finds a template in a subdirectory of templates and returns its path", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgTemplSub")
  dir.create(file.path(pkg, "templates", "sub"), recursive = TRUE)
  writeLines(c("Package: pkgTemplSub", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("#### nested template", file.path(pkg, "templates", "sub", "nested.R"))
  withr::local_libpaths(lib, action = "prefix")
  res <- dsAnalysis:::internal_find_script("sub/nested.R", package = "pkgTemplSub")
  testthat::expect_length(res, 1L)
  testthat::expect_true(file.exists(res))
  testthat::expect_identical(basename(res), "nested.R")
  testthat::expect_identical(basename(dirname(res)), "sub")
  testthat::expect_identical(basename(dirname(dirname(res))), "templates")
  testthat::expect_identical(readLines(res), "#### nested template")
})

test_that("internal_find_script errors for a script that exists in the package root but not in templates", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgRootScript")
  dir.create(file.path(pkg, "templates"), recursive = TRUE)
  writeLines(c("Package: pkgRootScript", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("#### not a template", file.path(pkg, "my_script.R"))
  withr::local_libpaths(lib, action = "prefix")
  testthat::expect_true(file.exists(file.path(pkg, "my_script.R")))
  testthat::expect_error(
    dsAnalysis:::internal_find_script("my_script.R", package = "pkgRootScript"),
    "Could not find the file: my_script.R. Please contact the developer team.",
    fixed = TRUE
  )
})

test_that("internal_find_script returns both paths, in order, for two existing template names", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgTwoTemplates")
  dir.create(file.path(pkg, "templates"), recursive = TRUE)
  writeLines(c("Package: pkgTwoTemplates", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("#### a", file.path(pkg, "templates", "a.R"))
  writeLines("#### b", file.path(pkg, "templates", "b.R"))
  withr::local_libpaths(lib, action = "prefix")
  res <- dsAnalysis:::internal_find_script(c("a.R", "b.R"), package = "pkgTwoTemplates")
  testthat::expect_length(res, 2L)
  testthat::expect_identical(basename(res), c("a.R", "b.R"))
  testthat::expect_true(all(file.exists(res)))
  testthat::expect_identical(unname(vapply(res, function(p) readLines(p)[[1]], character(1))),
                             c("#### a", "#### b"))
})

test_that("internal_find_script errors with \"Could not find the file: NA\" for a missing script name", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgNaScript")
  dir.create(file.path(pkg, "templates"), recursive = TRUE)
  writeLines(c("Package: pkgNaScript", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("#### a", file.path(pkg, "templates", "a.R"))
  withr::local_libpaths(lib, action = "prefix")
  err <- testthat::expect_error(
    dsAnalysis:::internal_find_script(NA_character_, package = "pkgNaScript")
  )
  testthat::expect_identical(err$message,
                             "Could not find the file: NA. Please contact the developer team.")
  testthat::expect_null(conditionCall(err))
})

test_that("internal_find_script returns the path of a directory inside templates when the name is a directory", {
  lib <- withr::local_tempdir()
  pkg <- file.path(lib, "pkgTemplDir")
  dir.create(file.path(pkg, "templates", "sub"), recursive = TRUE)
  writeLines(c("Package: pkgTemplDir", "Version: 0.0.1", "Type: Package",
               "Title: Test", "Description: Test.", "License: MIT", "Author: t",
               "Maintainer: t <t@t.org>", "Built: R 4.0.0; ; now; unix"),
             file.path(pkg, "DESCRIPTION"))
  withr::local_libpaths(lib, action = "prefix")
  res <- dsAnalysis:::internal_find_script("sub", package = "pkgTemplDir")
  testthat::expect_length(res, 1L)
  testthat::expect_true(dir.exists(res))
  testthat::expect_identical(basename(res), "sub")
  testthat::expect_identical(basename(dirname(res)), "templates")
})

test_that("internal_find_script uses the dsAnalysis templates folder when package is not given", {
  templates_dir <- fs::path_package(package = "dsAnalysis", "templates")
  template_files <- list.files(templates_dir)
  testthat::expect_gt(length(template_files), 0L)
  res <- dsAnalysis:::internal_find_script(template_files[[1]])
  testthat::expect_identical(as.character(res),
                             as.character(fs::path(templates_dir, template_files[[1]])))
  testthat::expect_true(file.exists(res))
})
