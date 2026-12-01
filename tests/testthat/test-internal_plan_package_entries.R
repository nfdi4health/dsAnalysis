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
