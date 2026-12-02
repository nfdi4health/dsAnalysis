test_that("internal_catalogue_source returns cran FALSE for an empty cran_link and NA_character_ repo for an empty github_link", {
  entry <- list(input = list(cran_link = "", github_link = ""))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_false(res$cran)
  testthat::expect_identical(res$repo, NA_character_)
})

test_that("internal_catalogue_source returns cran FALSE and NA repo when both links are missing from the entry", {
  entry <- list(input = list())
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_false(res$cran)
  testthat::expect_identical(res$repo, NA_character_)
  testthat::expect_equal(length(res), 2L)
})

test_that("internal_catalogue_source strips a .git suffix and trailing slashes from the github link", {
  entry_git <- list(input = list(cran_link = NULL, github_link = "https://github.com/neelsoumya/dsSurvival.git"))
  entry_slash <- list(input = list(cran_link = NULL, github_link = "https://github.com/datashield/dsBaseClient/"))
  testthat::expect_equal(dsAnalysis:::internal_catalogue_source(entry_git)$repo, "neelsoumya/dsSurvival")
  testthat::expect_false(dsAnalysis:::internal_catalogue_source(entry_git)$cran)
  testthat::expect_equal(dsAnalysis:::internal_catalogue_source(entry_slash)$repo, "datashield/dsBaseClient")
})

test_that("internal_catalogue_source strips an http:// github prefix as well as https://", {
  entry <- list(input = list(cran_link = "", github_link = "http://github.com/datashield/dsMediation"))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_equal(res$repo, "datashield/dsMediation")
  testthat::expect_false(res$cran)
})

test_that("internal_catalogue_source leaves a plain owner/repo string unchanged", {
  entry <- list(input = list(cran_link = "", github_link = "datashield/dsBase"))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_equal(res$repo, "datashield/dsBase")
})

test_that("internal_catalogue_source returns cran TRUE and the stripped repo when both a cran link and a github link are given", {
  entry <- list(input = list(cran_link = "https://cran.r-project.org/package=dsBase",
                             github_link = "https://github.com/datashield/dsBase"))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_true(res$cran)
  testthat::expect_identical(res$repo, "datashield/dsBase")
})

test_that("internal_catalogue_source returns a two-element list named cran and repo, with cran TRUE and repo NA_character_ for a NULL github link", {
  entry <- list(input = list(cran_link = "https://cran.r-project.org/package=dsBase", github_link = NULL))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_identical(names(res), c("cran", "repo"))
  testthat::expect_identical(res$cran, TRUE)
  testthat::expect_identical(res$repo, NA_character_)
})

test_that("internal_catalogue_source strips a .git suffix followed by a slash and strips several trailing slashes", {
  entry_git_slash <- list(input = list(cran_link = "", github_link = "https://github.com/neelsoumya/dsSurvival.git/"))
  entry_slashes <- list(input = list(cran_link = "", github_link = "https://github.com/datashield/dsBase///"))
  testthat::expect_identical(dsAnalysis:::internal_catalogue_source(entry_git_slash)$repo, "neelsoumya/dsSurvival")
  testthat::expect_identical(dsAnalysis:::internal_catalogue_source(entry_slashes)$repo, "datashield/dsBase")
})

test_that("internal_catalogue_source keeps a repo name ending in .github unchanged", {
  entry <- list(input = list(cran_link = "", github_link = "https://github.com/datashield/dsBase.github"))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_identical(res$repo, "datashield/dsBase.github")
  testthat::expect_false(res$cran)
})

test_that("internal_catalogue_source keeps path segments after owner/repo in the github link", {
  entry <- list(input = list(cran_link = "", github_link = "https://github.com/datashield/dsBase/tree/main"))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_identical(res$repo, "datashield/dsBase/tree/main")
})

test_that("internal_catalogue_source treats an NA cran link as present and returns NA_character_ repo for an NA github link", {
  entry <- list(input = list(cran_link = NA_character_, github_link = NA_character_))
  res <- dsAnalysis:::internal_catalogue_source(entry)
  testthat::expect_identical(res$cran, TRUE)
  testthat::expect_identical(res$repo, NA_character_)
})
