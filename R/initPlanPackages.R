#' @title Writes the studies' DataSHIELD server packages into the analysis plan
#' @description Asks the connected DataSHIELD servers which server packages they have, at which versions, and writes the `studies`, `packages` and `study-specific-packages` entries of the analysis plan (config/analysis-plan.yml) from the answer, so they don't have to be typed by hand.
#' @details `packages` lists the packages every server has, each at the version most servers have; `study-specific-packages` lists, per server, the packages it has at another version or that only some servers have (omitted when all servers agree). Packages the servers use for data import rather than analysis (resourcer) are left out, as they don't belong in the DSLite setup. The rest of the plan, comments included, is kept; an older list of studies with their own packages is replaced by the shorter form. Server function called: `datashield.pkg_status` (from DSI), which only reports package names and versions, no data. Writes only the given file in the project (resolved via here::here()); stops with an error if no connections are found or if the file does not already exist.
#' @param datasources A list of DSI::DSConnection-class objects obtained after login; if NULL (the default), the connections found by DSI::datashield.connections_find() are used.
#' @param file Path of the analysis plan, relative to the project; defaults to "config/analysis-plan.yml".
#' @return Invisibly, the path of the plan file written.
#' @examples
#' \dontrun{
#' # after logging in with R/01_DS_Login.R (R_CONFIG_ACTIVE = "production")
#' initPlanPackages(datasources = conns)
#' }
#' @export
initPlanPackages <- function(datasources = NULL, file = "config/analysis-plan.yml"){

  if (is.null(datasources)){
    datasources <- DSI::datashield.connections_find()
  }
  if (length(datasources) == 0){
    stop("No DataSHIELD connections found. Log in first (R/01_DS_Login.R with R_CONFIG_ACTIVE = 'production').",
         call. = FALSE)
  }

  path <- here::here(file)
  if (!file.exists(path)){
    stop("No analysis plan at ", path, ": initProject() creates one (config/analysis-plan.yml).", call. = FALSE)
  }

  status <- DSI::datashield.pkg_status(datasources)
  #### packages for data import (resourcer), not analysis: not in the plan, so not in the DSLite setup
  keep <- !(rownames(status$package_status) %in% internal_not_for_dslite())
  left_out <- rownames(status$package_status)[!keep]
  entries <- internal_plan_package_entries(status$package_status[keep, , drop = FALSE],
                                           status$version_status[keep, , drop = FALSE])
  writeLines(internal_plan_set_entries(readLines(path, warn = FALSE), entries), path)

  message("Wrote the packages of ", length(entries$studies), " studies into ", file, ": ",
          paste0(names(entries$packages), " ", unlist(entries$packages), collapse = ", "),
          if (length(entries$specific) > 0) paste0("; differing on ", paste(names(entries$specific), collapse = ", ")) else "",
          ".")
  if (length(left_out) > 0){
    message("Left out (data import on the servers, not used for analysis or in DSLite): ",
            paste(left_out, collapse = ", "), ".")
  }
  invisible(path)
}
