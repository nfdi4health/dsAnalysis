#### file name of a plan step's script
#' @title File name for a plan step's script
#' @description Builds the name of the R script for one step of the analysis plan, e.g. "R/03_descriptive_statistics.R".
#' @param number The step's position in the plan, a whole number from 1 to 99.
#' @param title The step's title from the plan, e.g. "Descriptive statistics".
#' @return A character string giving the relative file path for the step's script, built from "R", a slash (via file.path), the step number as two digits, an underscore, the slugified title (lower case, runs of non-alphanumeric characters replaced by a single underscore, or "step" if that yields an empty string), and the ".R" extension; no file is created on disk.
internal_step_filename <- function(number, title){

  if (length(number) != 1 || is.na(number) || number < 1 || number > 99 || number != round(number)) {
    stop("'number' must be a whole number from 1 to 99.", call. = FALSE)
  }

  slug <- tolower(trimws(title))
  slug <- gsub("[^a-z0-9]+", "_", slug)
  slug <- gsub("^_+|_+$", "", slug)
  if (!nzchar(slug)) slug <- "step"

  file.path("R", sprintf("%02d_%s.R", as.integer(number), slug))
}
