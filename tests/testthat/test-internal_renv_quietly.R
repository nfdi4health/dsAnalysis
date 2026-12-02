test_that("internal_renv_quietly suppresses messages and warnings of the expression and still returns its value", {
  testthat::expect_silent(res <- dsAnalysis:::internal_renv_quietly({message("a message"); warning("a warning"); "done"}))
  testthat::expect_identical(res, "done")
})

test_that("internal_renv_quietly propagates an error raised by the expression", {
  testthat::expect_error(dsAnalysis:::internal_renv_quietly(stop("boom")), "boom", fixed = TRUE)
})

test_that("internal_renv_quietly returns NULL when the expression evaluates to NULL", {
  res <- dsAnalysis:::internal_renv_quietly({cat("noise\n"); NULL})
  testthat::expect_null(res)
})

test_that("internal_renv_quietly evaluates the expression exactly once and keeps its side effects on files", {
  tmp <- withr::local_tempdir()
  counter <- 0L
  res <- dsAnalysis:::internal_renv_quietly({
    counter <- counter + 1L
    writeLines(as.character(counter), file.path(tmp, "count.txt"))
    cat("writing\n")
    file.path(tmp, "count.txt")
  })
  testthat::expect_identical(counter, 1L)
  testthat::expect_true(file.exists(file.path(tmp, "count.txt")))
  testthat::expect_identical(readLines(file.path(tmp, "count.txt")), "1")
  testthat::expect_identical(res, file.path(tmp, "count.txt"))
})

test_that("internal_renv_quietly returns a complex value such as a data.frame unchanged", {
  df <- data.frame(server = c("dsBase", "dsSurvival"), client = c("dsBaseClient", "dsSurvivalClient"), stringsAsFactors = FALSE)
  res <- dsAnalysis:::internal_renv_quietly({print(df); df})
  testthat::expect_identical(res, df)
  testthat::expect_equal(nrow(res), 2L)
  testthat::expect_identical(names(res), c("server", "client"))
})

test_that("internal_renv_quietly returns its value invisibly", {
  vis <- withVisible(dsAnalysis:::internal_renv_quietly({cat("noise\n"); "value"}))
  testthat::expect_false(vis$visible)
  testthat::expect_identical(vis$value, "value")
})

test_that("internal_renv_quietly discards everything the expression prints on stdout and still returns its value", {
  out <- utils::capture.output(res <- dsAnalysis:::internal_renv_quietly({print("noisy"); cat("more output\n"); 42L}))
  testthat::expect_identical(out, character(0))
  testthat::expect_identical(res, 42L)
})

test_that("internal_renv_quietly evaluates the expression in the calling environment even when the caller's variables are named result or expr", {
  result <- "caller result"
  expr <- "caller expr"
  testthat::expect_identical(dsAnalysis:::internal_renv_quietly(result), "caller result")
  testthat::expect_identical(dsAnalysis:::internal_renv_quietly(expr), "caller expr")
})

test_that("internal_renv_quietly leaves no output sink open after the expression raised an error", {
  sinks_before <- sink.number()
  testthat::expect_error(dsAnalysis:::internal_renv_quietly({cat("before the error\n"); stop("boom")}), "boom", fixed = TRUE)
  testthat::expect_identical(sink.number(), sinks_before)
  testthat::expect_output(print("visible again"), "visible again", fixed = TRUE)
})

test_that("internal_renv_quietly can be nested inside itself, suppressing the output of both levels and returning the outer value", {
  testthat::expect_silent(res <- dsAnalysis:::internal_renv_quietly({
    inner <- dsAnalysis:::internal_renv_quietly({cat("inner output\n"); message("inner message"); "in"})
    cat("outer output\n")
    paste(inner, "out")
  }))
  testthat::expect_identical(res, "in out")
})
