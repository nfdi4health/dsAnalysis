entries <- list(studies = c("study1", "study2", "study3"),
                packages = list(dsBase = "6.3.5", dsSurvival = "2.1.0"),
                specific = list(study3 = list(dsBase = "6.3.2")))

test_that("internal_plan_set_entries replaces the older studies list and keeps comments", {
  lines <- c("# my plan", "symbol: D", "", "studies:                # servers",
             "  - server: study1", "    packages: {dsBase: \"6.3.2\"}",
             "  - server: study2", "    packages: {dsBase: \"6.3.2\"}", "",
             "# which packages may be suggested", "package-status: [production]")
  out <- internal_plan_set_entries(lines, entries)
  testthat::expect_equal(out, c("# my plan", "symbol: D", "",
    "studies: [study1, study2, study3]",
    "packages: {dsBase: \"6.3.5\", dsSurvival: \"2.1.0\"}",
    "study-specific-packages:", "  study3: {dsBase: \"6.3.2\"}", "",
    "# which packages may be suggested", "package-status: [production]"))
})

test_that("internal_plan_set_entries updates existing entries and drops study-specific ones no longer needed", {
  lines <- c("studies: [a]", "packages: {dsBase: \"6.3.0\"}", "study-specific-packages:", "  a: {dsBase: \"6.2.0\"}", "steps: []")
  same <- list(studies = "a", packages = list(dsBase = "6.3.5"), specific = list())
  out <- internal_plan_set_entries(lines, same)
  testthat::expect_equal(out, c("studies: [a]", "packages: {dsBase: \"6.3.5\"}", "study-specific-packages:", "  a: {dsBase: \"6.2.0\"}", "steps: []")[c(1, 2, 5)])
})
