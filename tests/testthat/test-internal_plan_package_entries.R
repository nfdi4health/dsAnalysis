test_that("internal_plan_package_entries shares what all servers have and lists the rest per server", {
  on_server <- matrix(c(TRUE, TRUE, TRUE,
                        TRUE, TRUE, TRUE,
                        FALSE, FALSE, TRUE), nrow = 3, byrow = TRUE,
                      dimnames = list(c("dsBase", "dsSurvival", "dsMediation"), c("study1", "study2", "study3")))
  versions <- matrix(c("6.3.5", "6.3.5", "6.3.2",
                       "2.1.0", "2.1.0", "2.1.0",
                       NA, NA, "0.1.0"), nrow = 3, byrow = TRUE, dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  testthat::expect_equal(out$studies, c("study1", "study2", "study3"))
  testthat::expect_equal(out$packages, list(dsBase = "6.3.5", dsSurvival = "2.1.0"))
  testthat::expect_equal(out$specific, list(study3 = list(dsBase = "6.3.2", dsMediation = "0.1.0")))
})

test_that("internal_plan_package_entries picks the lowest version on a tie of equally common versions", {
  on_server <- matrix(TRUE, nrow = 1, ncol = 2,
                      dimnames = list("dsBase", c("study1", "study2")))
  versions <- matrix(c("6.3.10", "6.3.2"), nrow = 1,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list(dsBase = "6.3.2"))
  expect_equal(out$specific, list(study1 = list(dsBase = "6.3.10")))
  expect_equal(out$studies, c("study1", "study2"))
})

test_that("internal_plan_package_entries takes the most common version as shared and lists only the deviating servers", {
  on_server <- matrix(TRUE, nrow = 1, ncol = 3,
                      dimnames = list("dsBase", c("study1", "study2", "study3")))
  versions <- matrix(c("6.3.1", "6.3.5", "6.3.5"), nrow = 1,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list(dsBase = "6.3.5"))
  expect_equal(out$specific, list(study1 = list(dsBase = "6.3.1")))
  expect_equal(names(out$specific), "study1")
})

test_that("internal_plan_package_entries returns an empty specific list when all servers agree on every package", {
  on_server <- matrix(TRUE, nrow = 2, ncol = 2,
                      dimnames = list(c("dsBase", "dsSurvival"), c("study1", "study2")))
  versions <- matrix(c("6.3.5", "6.3.5",
                       "2.1.0", "2.1.0"), nrow = 2, byrow = TRUE,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list(dsBase = "6.3.5", dsSurvival = "2.1.0"))
  expect_equal(out$specific, list())
  expect_length(out$specific, 0)
})

test_that("internal_plan_package_entries ignores NA versions of a package all servers have", {
  on_server <- matrix(TRUE, nrow = 1, ncol = 3,
                      dimnames = list("dsBase", c("study1", "study2", "study3")))
  versions <- matrix(c(NA, "6.3.5", "6.3.5"), nrow = 1,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list(dsBase = "6.3.5"))
  expect_equal(out$specific, list(study1 = list(dsBase = NA_character_)))
})

test_that("internal_plan_package_entries returns no shared packages when no package is on every server", {
  on_server <- matrix(c(TRUE, FALSE,
                        FALSE, TRUE), nrow = 2, byrow = TRUE,
                      dimnames = list(c("dsBase", "dsSurvival"), c("study1", "study2")))
  versions <- matrix(c("6.3.5", NA,
                       NA, "2.1.0"), nrow = 2, byrow = TRUE,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list())
  expect_equal(out$specific, list(study1 = list(dsBase = "6.3.5"),
                                  study2 = list(dsSurvival = "2.1.0")))
})

test_that("internal_plan_package_entries handles a single server by sharing all its packages", {
  on_server <- matrix(c(TRUE, TRUE), nrow = 2,
                      dimnames = list(c("dsBase", "dsSurvival"), "study1"))
  versions <- matrix(c("6.3.5", "2.1.0"), nrow = 2,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$studies, "study1")
  expect_equal(out$packages, list(dsBase = "6.3.5", dsSurvival = "2.1.0"))
  expect_equal(out$specific, list())
})

test_that("internal_plan_package_entries keeps the row order of the packages matrix in packages and specific", {
  on_server <- matrix(c(TRUE, TRUE,
                        TRUE, TRUE,
                        TRUE, FALSE), nrow = 3, byrow = TRUE,
                      dimnames = list(c("dsSurvival", "dsBase", "dsMediation"), c("study1", "study2")))
  versions <- matrix(c("2.1.0", "2.1.0",
                       "6.3.5", "6.3.5",
                       "0.1.0", NA), nrow = 3, byrow = TRUE,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(names(out$packages), c("dsSurvival", "dsBase"))
  expect_equal(out$packages, list(dsSurvival = "2.1.0", dsBase = "6.3.5"))
  expect_equal(out$specific, list(study1 = list(dsMediation = "0.1.0")))
})

test_that("internal_plan_package_entries returns the studies with empty packages and specific lists for a matrix without packages", {
  on_server <- matrix(logical(0), nrow = 0, ncol = 2,
                      dimnames = list(character(0), c("study1", "study2")))
  versions <- matrix(character(0), nrow = 0, ncol = 2, dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$studies, c("study1", "study2"))
  expect_equal(out$packages, list())
  expect_equal(out$specific, list())
  expect_equal(names(out), c("studies", "packages", "specific"))
})

test_that("internal_plan_package_entries omits a package that is on no server from both packages and specific", {
  on_server <- matrix(c(TRUE, TRUE,
                        FALSE, FALSE), nrow = 2, byrow = TRUE,
                      dimnames = list(c("dsBase", "dsOld"), c("study1", "study2")))
  versions <- matrix(c("6.3.5", "6.3.5",
                       NA, NA), nrow = 2, byrow = TRUE, dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list(dsBase = "6.3.5"))
  expect_equal(names(out$packages), "dsBase")
  expect_equal(out$specific, list())
  expect_false("dsOld" %in% names(out$packages))
})

test_that("internal_plan_package_entries keeps a server without any package in studies but not in specific", {
  on_server <- matrix(c(TRUE, FALSE), nrow = 1,
                      dimnames = list("dsBase", c("study1", "study2")))
  versions <- matrix(c("6.3.5", NA), nrow = 1, dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$studies, c("study1", "study2"))
  expect_equal(out$packages, list())
  expect_equal(out$specific, list(study1 = list(dsBase = "6.3.5")))
  expect_equal(names(out$specific), "study1")
})

test_that("internal_plan_package_entries shares the lower version and lists both deviating servers in column order when two versions are equally common", {
  on_server <- matrix(TRUE, nrow = 1, ncol = 4,
                      dimnames = list("dsBase", c("study1", "study2", "study3", "study4")))
  versions <- matrix(c("1.0.0", "1.0.0", "2.0.0", "2.0.0"), nrow = 1,
                     dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list(dsBase = "1.0.0"))
  expect_equal(names(out$specific), c("study3", "study4"))
  expect_equal(out$specific, list(study3 = list(dsBase = "2.0.0"),
                                  study4 = list(dsBase = "2.0.0")))
})

test_that("internal_plan_package_entries shares the parseable version and lists the server with an unparseable version string", {
  on_server <- matrix(TRUE, nrow = 1, ncol = 2,
                      dimnames = list("dsBase", c("study1", "study2")))
  versions <- matrix(c("1.0.0", "devel"), nrow = 1, dimnames = dimnames(on_server))
  out <- internal_plan_package_entries(on_server, versions)
  expect_equal(out$packages, list(dsBase = "1.0.0"))
  expect_equal(out$specific, list(study2 = list(dsBase = "devel")))
})
