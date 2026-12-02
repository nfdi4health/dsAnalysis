test_that("list_dsPackages returns an empty tibble invisibly and no message when the catalogue is NULL", {
  testthat::local_mocked_bindings(internal_ds_catalogue = function(refresh = FALSE) NULL)
  res <- withVisible(dsAnalysis::list_dsPackages())
  testthat::expect_false(res$visible)
  testthat::expect_s3_class(res$value, "tbl_df")
  testthat::expect_equal(nrow(res$value), 0L)
  testthat::expect_equal(ncol(res$value), 0L)
})

test_that("list_dsPackages filters by status case-insensitively and accepts several statuses", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "Active", description = "a"), repo = list(Version = "1")),
    dsB = list(input = list(status = "beta", description = "b"), repo = list(Version = "2")),
    dsC = list(input = list(status = "retired", description = "c"), repo = list(Version = "3"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(one <- dsAnalysis::list_dsPackages(status = "ACTIVE"), "1 DataSHIELD package")
  testthat::expect_equal(one$package, "dsA")
  testthat::expect_message(two <- dsAnalysis::list_dsPackages(status = c("active", "Beta")), "2 DataSHIELD package")
  testthat::expect_equal(two$package, c("dsA", "dsB"))
})

test_that("list_dsPackages search matches package name, client name and description case-insensitively", {
  fake_catalogue <- list(
    dsOmics = list(input = list(status = "active", description = "Genomics tools", client = "dsOmicsClient"),
                   repo = list(Version = "1.0")),
    dsOmicsClient = list(input = list(status = "active", description = "client side"), repo = list(Version = "1.0")),
    dsSurvival = list(input = list(status = "active", description = "Cox models for survival"), repo = list(Version = "2.0"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) {
      cl <- catalogue[[name]]$input$client
      if (is.null(cl)) NA_character_ else cl
    },
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(by_name <- dsAnalysis::list_dsPackages(search = "SURV"), "1 DataSHIELD package")
  testthat::expect_equal(by_name$package, "dsSurvival")
  testthat::expect_message(by_client <- dsAnalysis::list_dsPackages(search = "omicsclient"), "1 DataSHIELD package")
  testthat::expect_equal(by_client$package, "dsOmics")
  testthat::expect_message(by_desc <- dsAnalysis::list_dsPackages(search = "genomics"), "1 DataSHIELD package")
  testthat::expect_equal(by_desc$package, "dsOmics")
})

test_that("list_dsPackages returns a zero-row tibble with all six columns and a 'No DataSHIELD packages found' message when nothing matches", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "active", description = "a"), repo = list(Version = "1"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(search = "zzz-no-such-thing"),
                           "No DataSHIELD packages found")
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), 0L)
  testthat::expect_equal(names(res), c("package", "client", "status", "github_version", "source", "description"))
})

test_that("list_dsPackages names the alphabetically first package of the sorted result in the install hint message", {
  fake_catalogue <- list(
    dsZeta = list(input = list(status = "active", description = "z"), repo = list(Version = "1")),
    dsAlpha = list(input = list(status = "active", description = "a"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(),
                           'install_dsPackage\\("dsAlpha"\\)', fixed = FALSE)
  testthat::expect_equal(res$package, c("dsAlpha", "dsZeta"))
})

test_that("list_dsPackages passes refresh through to internal_ds_catalogue", {
  seen <- NULL
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) { seen <<- refresh; NULL }
  )
  res <- dsAnalysis::list_dsPackages(refresh = TRUE)
  testthat::expect_true(seen)
  testthat::expect_equal(nrow(res), 0L)
})

test_that("list_dsPackages lists a package the catalogue couldn't read (repo \"Error\") without a version", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "production", description = "a"), repo = list(Version = "1.2.0")),
    dsB = list(input = list(status = "development", description = "b"), repo = "Error")
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(), "2 DataSHIELD package")
  testthat::expect_equal(res$package, c("dsA", "dsB"))
  testthat::expect_equal(unname(res$github_version), c("1.2.0", ""))
})

test_that("list_dsPackages drops client packages from the listing and fills the client column for their parent package", {
  fake_catalogue <- list(
    dsBase = list(input = list(status = "production", description = "base", client = "dsBaseClient"), repo = list(Version = "6.3.0")),
    dsBaseClient = list(input = list(status = "production", description = "base client"), repo = list(Version = "6.3.0")),
    dsSurvival = list(input = list(status = "development", description = "survival"), repo = list(Version = "1.0"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) {
      cl <- catalogue[[name]]$input$client
      if (is.null(cl)) NA_character_ else cl
    },
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(), "2 DataSHIELD package")
  testthat::expect_equal(res$package, c("dsBase", "dsSurvival"))
  testthat::expect_equal(unname(res$client), c("dsBaseClient", ""))
})

test_that("list_dsPackages labels a package without a recorded status as 'unknown' and keeps it when that status is requested", {
  fake_catalogue <- list(
    dsA = list(input = list(description = "no status here"), repo = list(Version = "1")),
    dsB = list(input = list(status = "production", description = "b"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(all_pkgs <- dsAnalysis::list_dsPackages(), "2 DataSHIELD package")
  testthat::expect_equal(unname(all_pkgs$status), c("unknown", "production"))
  testthat::expect_message(only_unknown <- dsAnalysis::list_dsPackages(status = "UNKNOWN"), "1 DataSHIELD package")
  testthat::expect_equal(only_unknown$package, "dsA")
})

test_that("list_dsPackages reports CRAN, GitHub repo or empty string in the source column", {
  fake_catalogue <- list(
    dsCran = list(input = list(status = "production", description = "on cran"), repo = list(Version = "1")),
    dsGit = list(input = list(status = "production", description = "on github"), repo = list(Version = "2")),
    dsNone = list(input = list(status = "production", description = "nowhere"), repo = list(Version = "3"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) {
      if (identical(entry$input$description, "on cran")) list(cran = TRUE, repo = NA_character_)
      else if (identical(entry$input$description, "on github")) list(cran = FALSE, repo = "datashield/dsGit")
      else list(cran = FALSE, repo = NA_character_)
    }
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(), "3 DataSHIELD package")
  testthat::expect_equal(res$package, c("dsCran", "dsGit", "dsNone"))
  testthat::expect_equal(unname(res$source), c("CRAN", "GitHub: datashield/dsGit", ""))
})

test_that("list_dsPackages applies status and search filters together", {
  fake_catalogue <- list(
    dsOmics = list(input = list(status = "production", description = "omics tools"), repo = list(Version = "1")),
    dsOmicsDev = list(input = list(status = "development", description = "omics tools in progress"), repo = list(Version = "2")),
    dsSurvival = list(input = list(status = "production", description = "cox models"), repo = list(Version = "3"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(search = "omics", status = "production"), "1 DataSHIELD package")
  testthat::expect_equal(res$package, "dsOmics")
  testthat::expect_equal(nrow(res), 1L)
})

test_that("list_dsPackages returns one visible row per package with all six character columns filled from the catalogue", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "production", description = "package A", client = "dsAClient"), repo = list(Version = "1.2.3")),
    dsAClient = list(input = list(status = "production", description = "client of A"), repo = list(Version = "1.2.3"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) {
      cl <- catalogue[[name]]$input$client
      if (is.null(cl)) NA_character_ else cl
    },
    internal_catalogue_source = function(entry) list(cran = TRUE, repo = NA_character_)
  )
  testthat::expect_message(out <- withVisible(dsAnalysis::list_dsPackages()), "1 DataSHIELD package")
  testthat::expect_true(out$visible)
  res <- out$value
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(dim(res), c(1L, 6L))
  testthat::expect_true(all(vapply(res, is.character, logical(1))))
  testthat::expect_equal(unname(unlist(res[1, ])),
                         c("dsA", "dsAClient", "production", "1.2.3", "CRAN", "package A"))
})

test_that("list_dsPackages treats the search string as a fixed, not regular expression, match", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "production", description = "uses d.s notation"), repo = list(Version = "1")),
    dsB = list(input = list(status = "production", description = "plain text"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(search = "d.s"), "1 DataSHIELD package")
  testthat::expect_equal(res$package, "dsA")
})

test_that("list_dsPackages labels a catalogue entry with no input section as status 'unknown' with an empty description but keeps its repo version", {
  fake_catalogue <- list(
    dsA = list(repo = list(Version = "1.2.3")),
    dsB = list(input = list(status = "production", description = "b"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(), "2 DataSHIELD package")
  testthat::expect_equal(res$package, c("dsA", "dsB"))
  testthat::expect_equal(unname(res$status), c("unknown", "production"))
  testthat::expect_equal(unname(res$description), c("", "b"))
  testthat::expect_equal(unname(res$github_version), c("1.2.3", "2"))
})

test_that("list_dsPackages keeps a package whose named client is not itself a catalogue entry and still fills the client column", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "production", description = "a", client = "dsAClient"), repo = list(Version = "1")),
    dsB = list(input = list(status = "production", description = "b"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) {
      cl <- catalogue[[name]]$input$client
      if (is.null(cl)) NA_character_ else cl
    },
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(), "2 DataSHIELD package")
  testthat::expect_equal(nrow(res), 2L)
  testthat::expect_equal(res$package, c("dsA", "dsB"))
  testthat::expect_equal(unname(res$client), c("dsAClient", ""))
})

test_that("list_dsPackages returns a zero-row tibble with all six columns and the 'No DataSHIELD packages found' message when the status filter matches nothing", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "production", description = "a"), repo = list(Version = "1")),
    dsB = list(input = list(status = "development", description = "b"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(status = "retired"),
                           "No DataSHIELD packages found")
  testthat::expect_s3_class(res, "tbl_df")
  testthat::expect_equal(nrow(res), 0L)
  testthat::expect_equal(names(res), c("package", "client", "status", "github_version", "source", "description"))
})

test_that("list_dsPackages returns every package when search is the empty string", {
  fake_catalogue <- list(
    dsA = list(input = list(status = "production", description = "a"), repo = list(Version = "1")),
    dsB = list(input = list(status = "development", description = "b"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(search = ""), "2 DataSHIELD package")
  testthat::expect_equal(res$package, c("dsA", "dsB"))
  testthat::expect_equal(nrow(res), 2L)
})

test_that("list_dsPackages calls internal_ds_catalogue with refresh = FALSE when refresh is not given", {
  seen <- NULL
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) { seen <<- refresh; NULL }
  )
  res <- dsAnalysis::list_dsPackages()
  testthat::expect_identical(seen, FALSE)
  testthat::expect_equal(nrow(res), 0L)
})

test_that("list_dsPackages names the alphabetically first package of the status-filtered result, not of the whole catalogue, in the install hint", {
  fake_catalogue <- list(
    dsZeta = list(input = list(status = "production", description = "z"), repo = list(Version = "1")),
    dsAlpha = list(input = list(status = "development", description = "a"), repo = list(Version = "2")),
    dsMid = list(input = list(status = "production", description = "m"), repo = list(Version = "3"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) NA_character_,
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(status = "production"),
                           'install_dsPackage("dsMid")', fixed = TRUE)
  testthat::expect_equal(res$package, c("dsMid", "dsZeta"))
})

test_that("list_dsPackages does not search the description of a dropped client package", {
  fake_catalogue <- list(
    dsOmics = list(input = list(status = "production", description = "genomics", client = "dsOmicsClient"),
                   repo = list(Version = "1")),
    dsOmicsClient = list(input = list(status = "production", description = "client side helpers"),
                         repo = list(Version = "1")),
    dsSurvival = list(input = list(status = "production", description = "cox models"), repo = list(Version = "2"))
  )
  testthat::local_mocked_bindings(
    internal_ds_catalogue = function(refresh = FALSE) fake_catalogue,
    internal_catalogue_client = function(name, catalogue) {
      cl <- catalogue[[name]]$input$client
      if (is.null(cl)) NA_character_ else cl
    },
    internal_catalogue_source = function(entry) list(cran = FALSE, repo = NA_character_)
  )
  testthat::expect_message(res <- dsAnalysis::list_dsPackages(search = "client side helpers"),
                           "No DataSHIELD packages found")
  testthat::expect_equal(nrow(res), 0L)
  testthat::expect_message(all_pkgs <- dsAnalysis::list_dsPackages(), "2 DataSHIELD package")
  testthat::expect_equal(all_pkgs$package, c("dsOmics", "dsSurvival"))
})
