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

test_that("internal_plan_set_entries appends all three entries at the end when none are present", {
  lines <- c("# my plan", "symbol: D")
  out <- internal_plan_set_entries(lines, entries)
  testthat::expect_equal(out, c("# my plan", "symbol: D",
    "studies: [study1, study2, study3]",
    "packages: {dsBase: \"6.3.5\", dsSurvival: \"2.1.0\"}",
    "study-specific-packages:", "  study3: {dsBase: \"6.3.2\"}"))
})

test_that("internal_plan_set_entries inserts the missing packages entries directly after an existing studies entry", {
  lines <- c("symbol: D", "studies: [old]", "steps:", "  - call: ds.mean", "# end")
  out <- internal_plan_set_entries(lines, entries)
  testthat::expect_equal(out, c("symbol: D",
    "studies: [study1, study2, study3]",
    "packages: {dsBase: \"6.3.5\", dsSurvival: \"2.1.0\"}",
    "study-specific-packages:", "  study3: {dsBase: \"6.3.2\"}",
    "steps:", "  - call: ds.mean", "# end"))
})

test_that("internal_plan_set_entries writes one line per study for several study-specific packages", {
  many <- list(studies = c("s1", "s2"),
               packages = list(dsBase = "6.3.5"),
               specific = list(s1 = list(dsBase = "6.3.0", dsSurvival = "2.0.0"),
                               s2 = list(dsBase = "6.2.0")))
  out <- internal_plan_set_entries(character(0), many)
  testthat::expect_equal(out, c("studies: [s1, s2]",
    "packages: {dsBase: \"6.3.5\"}",
    "study-specific-packages:",
    "  s1: {dsBase: \"6.3.0\", dsSurvival: \"2.0.0\"}",
    "  s2: {dsBase: \"6.2.0\"}"))
  testthat::expect_length(out, 5)
})

test_that("internal_plan_set_entries keeps the blank line after a replaced block with trailing blank lines", {
  lines <- c("studies:", "  - server: old", "", "", "steps: []")
  same <- list(studies = "a", packages = list(dsBase = "6.3.5"), specific = list())
  out <- internal_plan_set_entries(lines, same)
  testthat::expect_equal(out, c("studies: [a]",
    "packages: {dsBase: \"6.3.5\"}", "", "", "steps: []"))
})

test_that("internal_plan_set_entries replaces only the first of two studies keys", {
  lines <- c("studies: [a]", "other: 1", "studies: [b]")
  same <- list(studies = "a", packages = list(dsBase = "6.3.5"), specific = list())
  out <- internal_plan_set_entries(lines, same)
  testthat::expect_equal(out, c("studies: [a]",
    "packages: {dsBase: \"6.3.5\"}", "other: 1", "studies: [b]"))
})

test_that("internal_plan_set_entries replaces an existing study-specific block including its indented lines", {
  lines <- c("studies: [x]", "packages: {dsBase: \"1.0.0\"}",
             "study-specific-packages:", "  x: {dsBase: \"0.9.0\"}", "  y: {dsBase: \"0.8.0\"}",
             "package-status: [production]")
  out <- internal_plan_set_entries(lines, entries)
  testthat::expect_equal(out, c("studies: [study1, study2, study3]",
    "packages: {dsBase: \"6.3.5\", dsSurvival: \"2.1.0\"}",
    "study-specific-packages:", "  study3: {dsBase: \"6.3.2\"}",
    "package-status: [production]"))
})

test_that("internal_plan_set_entries writes an empty studies list for no studies", {
  none <- list(studies = character(0), packages = list(dsBase = "6.3.5"), specific = list())
  out <- internal_plan_set_entries(c("symbol: D"), none)
  testthat::expect_equal(out, c("symbol: D", "studies: []",
    "packages: {dsBase: \"6.3.5\"}"))
})
