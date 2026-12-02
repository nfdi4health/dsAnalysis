#### a variable's label from its server-side attributes
#' @title Read a variable's label through DataSHIELD
#' @description Returns the label a server attached to a variable, as dsBaseClient's ds.metadata() reports it.
#' @details Calls dsBaseClient::ds.metadata() for the variable on each datasource, wrapped in tryCatch so a server-side error yields NULL instead of stopping execution. If language is supplied, labels are first restricted to those whose Opal-style prefix matches, e.g. "(en)", falling back to all labels if none match. Any language prefix is then stripped locally in R, and the first non-empty label found (in datasource order) is returned. No files are written; this function only reads metadata already produced by the server function ds.metadata().
#' @param x Name of the variable on the server, e.g. "D$LAB_TSC", as a character string.
#' @param datasources A list of DSI::DSConnection-class objects representing the DataSHIELD connections to query; the first datasource with a usable label wins.
#' @param language Optional language code, e.g. "en", used to keep only labels tagged with a matching Opal-style prefix such as "(en)"; if NULL (the default) or no label matches, all labels are considered.
#' @return A character string with the first non-empty label found across datasources (after optional language filtering and prefix removal), or "" if no study returns a usable label.
internal_metadata_label <- function(x, datasources, language = NULL){

  metadata <- tryCatch(dsBaseClient::ds.metadata(x, datasources = datasources), error = function(e) NULL)
  labels <- unlist(lapply(metadata, function(m) m$label))
  if (!is.null(language)) {
    wanted <- labels[startsWith(labels, paste0("(", language, ")"))]
    if (length(wanted) > 0) labels <- wanted
  }
  labels <- trimws(sub("^\\([A-Za-z_-]+\\)\\s*", "", labels))
  labels <- labels[nzchar(labels)]

  if (length(labels) == 0) "" else labels[[1]]
}
