# Help pages do not always describe a result correctly. This runs a function's own
# example and describes what the function returned the first time it was called.
observe_return <- function(id) {
  part <- split_ids(id)
  if (!nzchar(system.file(package = part$package))) return(NULL)
  tryCatch(
    run_child(function(package, name) {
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
          text <- utils::capture.output(
            utils::str(value, max.level = 2, vec.len = 2, list.len = 20, give.attr = FALSE)
          )
          made_by <- paste(deparse(sys.call()), collapse = " ")
          seen <<- paste0(
            substr(made_by, 1, 300), " returned:\n",
            substr(paste(text, collapse = "\n"), 1, 1500)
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
    }, list(package = part$package, name = part$name), timeout = 20),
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
