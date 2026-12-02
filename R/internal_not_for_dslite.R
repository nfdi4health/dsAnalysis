#### server packages that are not for analysis and stay out of the DSLite setup
#' @title Server packages kept out of the DSLite setup
#' @description Names the packages a DataSHIELD server can report that are not used for analysis, so they are never added to the DSLite setup, dependencies.R or the analysis plan.
#' @details resourcer imports data that isn't stored in Opal itself (resources such as databases or files); it isn't an analysis package and has no client package. DSLite runs on the mock data in utils/mock_data/, so it never needs it. Purely local: no files, no network, no server calls.
#' @return A character vector of package names.
internal_not_for_dslite <- function(){
  c("resourcer")
}
