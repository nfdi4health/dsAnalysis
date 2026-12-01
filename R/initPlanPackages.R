#' @title Writes the studies' DataSHIELD server packages into the analysis plan
#' @description Asks the connected DataSHIELD servers which server packages they have, at which versions, and writes the `studies`, `packages` and `study-specific-packages` entries of the analysis plan (config/analysis-plan.yml) from the answer, so they don't have to be typed by hand.
#' @details `packages` lists the packages every server has, each at the version most servers have; `study-specific-packages` lists, per server, the packages it has at another version or that only some servers have (omitted when all servers agree). The rest of the plan, comments included, is kept; an older list of studies with their own packages is replaced by the shorter form. Server function called: `datashield.pkg_status` (from DSI), which only reports package names and versions, no data. Writes only the given file in the project (resolved via here::here()); stops with an error if no connections are found or if the file does not already exist.
#' @param datasources A list of DSI::DSConnection-class objects obtained after login; if NULL (the default), the connections found by DSI::datashield.connections_find() are used.
#' @param file Path of the analysis plan, relative to the project; defaults to "config/analysis-plan.yml".
#' @return Invisibly, the path of the plan file written.
#' @examples
#' \dontrun{
#' require('DSI')
#' require('DSOpal')
#' require('dsAnalysis')
#' 
#' builder <- DSI::newDSLoginBuilder()
#' builder$append(server = "study1",
#'                url = "https://opal-demo.obiba.org/",
#'                user = "dsuser", password = "P@ssw0rd",
#'                table = "CNSIM.CNSIM1", driver = "OpalDriver")
#' builder$append(server = "study2",
#'                url = "https://opal-demo.obiba.org/",
#'                user = "dsuser", password = "P@ssw0rd",
#'                table = "CNSIM.CNSIM2", driver = "OpalDriver")
#' builder$append(server = "study3",
#'                url = "https://opal-demo.obiba.org/",
#'                user = "dsuser", password = "P@ssw0rd",
#'                table = "CNSIM.CNSIM3", driver = "OpalDriver")
#' logindata <- builder$build()
#' connections <- DSI::datashield.login(logins = logindata, assign = TRUE, symbol = "D")
#' 
#' plan_file <- file.path(tempdir(), "analysis-plan.yml")
#' writeLines(c("studies:", "packages:", "study-specific-packages:"), plan_file)
#' initPlanPackages(datasources = connections, file = plan_file)
#' 
#' datashield.logout(connections)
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
  entries <- internal_plan_package_entries(status$package_status, status$version_status)
  writeLines(internal_plan_set_entries(readLines(path, warn = FALSE), entries), path)

  message("Wrote the packages of ", length(entries$studies), " studies into ", file, ": ",
          paste0(names(entries$packages), " ", unlist(entries$packages), collapse = ", "),
          if (length(entries$specific) > 0) paste0("; differing on ", paste(names(entries$specific), collapse = ", ")) else "",
          ".")
  invisible(path)
}
