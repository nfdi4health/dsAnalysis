#### Writes the plan's `studies`, `packages` and `study-specific-packages` entries into
#### the plan's lines (`lines`), keeping everything else, comments included: each entry
#### replaces the existing one (its line and the indented lines below it; a list of
#### study entries in the older form too) or, if there is none, goes after the one
#### before it (studies first, at the end of the file). `entries` is
#### internal_plan_package_entries()'s result. Returns the new lines.
internal_plan_set_entries <- function(lines, entries){

  flow <- function(x){
    paste0("{", paste0(names(x), ": \"", unlist(x), "\"", collapse = ", "), "}")
  }
  new <- list(
    "studies" = paste0("studies: [", paste(entries$studies, collapse = ", "), "]"),
    "packages" = paste0("packages: ", flow(entries$packages)),
    "study-specific-packages" = if (length(entries$specific) > 0){
      c("study-specific-packages:", paste0("  ", names(entries$specific), ": ", vapply(entries$specific, flow, "")))
    }
  )

  #### where an entry starts and ends: its key at the start of a line, then every line
  #### that is indented, blank or a list item, up to the next line starting in column 1
  find_block <- function(lines, key){
    start <- which(startsWith(lines, paste0(key, ":")))
    if (length(start) == 0){
      return(NULL)
    }
    end <- start[1]
    while (end < length(lines) && grepl("^(\\s|-|$)", lines[end + 1])){
      end <- end + 1
    }
    #### trailing blank lines belong to what follows
    while (end > start[1] && !nzchar(trimws(lines[end]))){
      end <- end - 1
    }
    c(start[1], end)
  }

  previous <- NULL
  for (key in names(new)){
    block <- find_block(lines, key)
    if (!is.null(block)){
      lines <- c(lines[seq_len(block[1] - 1)], new[[key]], lines[-seq_len(block[2])])
    } else if (length(new[[key]]) > 0){
      at <- if (is.null(previous)) NULL else find_block(lines, previous)
      lines <- if (is.null(at)) c(lines, new[[key]]) else append(lines, new[[key]], after = at[2])
    }
    if (length(new[[key]]) > 0){
      previous <- key
    }
  }
  lines
}
