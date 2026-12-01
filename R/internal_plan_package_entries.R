#### The plan entries for the studies' server packages, from the servers' package and
#### version matrices (DSI::datashield.pkg_status(): packages x servers): `studies`
#### (the server names), `packages` (the packages every server has, each at the version
#### most servers have; ties: the lowest) and `specific` (per server, the packages it has
#### at another version or that not all servers have; only servers with differences).
#### Returns list(studies, packages, specific); packages are named lists name -> version.
internal_plan_package_entries <- function(on_server, versions){

  servers <- colnames(on_server)
  shared <- list()
  for (p in rownames(on_server)){
    if (!all(on_server[p, ])){
      next
    }
    v <- stats::na.omit(as.character(versions[p, ]))
    counts <- table(v)
    best <- names(counts)[counts == max(counts)]
    shared[[p]] <- best[order(numeric_version(best, strict = FALSE))][1]
  }

  specific <- list()
  for (s in servers){
    own <- list()
    for (p in rownames(on_server)[on_server[, s]]){
      v <- as.character(versions[p, s])
      if (is.null(shared[[p]]) || !identical(shared[[p]], v)){
        own[[p]] <- v
      }
    }
    if (length(own) > 0){
      specific[[s]] <- own
    }
  }

  list(studies = servers, packages = shared, specific = specific)
}
