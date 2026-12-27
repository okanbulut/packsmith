# What a value looks like, in at most `room` characters. Every part of a list is
# named, with less detail the more parts there are. This runs in other R processes,
# so it can use nothing else from packsmith.
overview <- function(value, room) {
  look <- function(x, depth) {
    utils::capture.output(utils::str(
      x, max.level = depth, vec.len = 2, list.len = 100, give.attr = FALSE
    ))
  }
  join <- function(lines) paste(lines, collapse = "\n")
  text <- join(look(value, 2))
  if (nchar(text) > room && is.list(value)) {
    value <- unclass(value)
    called <- if (is.null(names(value))) seq_along(value) else names(value)
    parts <- lapply(value, look, depth = 1)
    for (most in c(20, 8, 4, 1)) {
      shown <- unlist(lapply(seq_along(parts), function(i) {
        lines <- parts[[i]]
        inside <- names(value[[i]])
        if (length(lines) > most) {
          lines <- c(lines[seq_len(most)], if (length(inside)) {
            paste("  ... all its names:", paste(utils::head(inside, 40), collapse = ", "))
          })
        }
        lines[1] <- paste0("$ ", called[i], ":", lines[1])
        lines
      }))
      text <- join(c(paste("List of", length(value)), shown))
      if (nchar(text) <= room) break
    }
  }
  substr(text, 1, room)
}
environment(overview) <- baseenv()

# Help pages do not always describe a result correctly. This runs a function's own
# example and describes what the function returned the first time it was called.
observe_return <- function(id) {
  part <- split_ids(id)
  if (!nzchar(system.file(package = part$package))) return(NULL)
  tryCatch(
    run_child(function(package, name, overview) {
      grDevices::pdf(NULL)
      setwd(tempdir())
      suppressPackageStartupMessages(library(package, character.only = TRUE))
      lines <- suppressWarnings(eval(call(
        "example", name, package = package, give.lines = TRUE
      ), asNamespace("utils")))
      original <- getExportedValue(package, name)
      seen <- NULL
      run <- new.env(parent = globalenv())
      # Stands in for the function, so that its first result can be described.
      assign(name, function(...) {
        value <- original(...)
        if (is.null(seen)) {
          made_by <- paste(deparse(sys.call()), collapse = " ")
          seen <<- paste0(
            substr(made_by, 1, 300), " returned:\n", overview(value, 2500)
          )
        }
        value
      }, run)
      for (expression in parse(text = lines)) {
        utils::capture.output(suppressMessages(suppressWarnings(
          try(eval(expression, run), silent = TRUE)
        )))
        if (!is.null(seen)) break
      }
      seen
    }, list(package = part$package, name = part$name, overview = overview), timeout = 20),
    error = function(e) NULL
  )
}

# Adds what was seen to the help that the AI reads.
add_returns <- function(plan) {
  ids <- unique(c(planned_uses(plan), planned_comparisons(plan)))
  for (id in ids[!split_ids(ids)$package %in% base_packages()]) {
    seen <- observe_return(id)
    if (!is.null(seen)) {
      plan$help[[id]] <- paste0(
        plan$help[[id]], "\nSeen when its example was run (trust this over the text above): ", seen
      )
    }
  }
  plan
}
