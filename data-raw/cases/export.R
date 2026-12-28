# Writes inst/extdata/cases.json, the part of the cases that packsmith uses: definitions,
# data and answers. check.R calls it when all cases are in order.
folder <- "data-raw/cases"
files <- setdiff(list.files(folder, "\\.R$"), c("check.R", "readme.R", "export.R"))
exported <- lapply(files, function(file) {
  method <- eval(parse(file.path(folder, file), encoding = "UTF-8"))
  list(
    method = method$method, title = method$title, definition = method$definition,
    keep_in_mind = as.list(method$warnings),
    cases = lapply(method$cases, function(case) {
      within <- if (is.null(names(case$within))) stats::setNames(rep(case$within, length(case$truth)), names(case$truth)) else case$within
      # The lines between the braces, as text.
      data <- unlist(lapply(as.list(case$data)[-1], deparse, width.cutoff = 80))
      list(
        name = case$name, given = as.list(case$given), data = as.list(data), only_if = case$only_if,
        warns = case$warns, working = case$working,
        asks = lapply(stats::setNames(names(case$truth), names(case$truth)), function(q) {
          list(what = case$asks[[q]], answer = as.list(case$truth[[q]]), within = within[[q]])
        })
      )
    })
  )
})
writeLines(
  jsonlite::toJSON(exported, auto_unbox = TRUE, pretty = TRUE, digits = NA, na = "null", null = "null"),
  "inst/extdata/cases.json", useBytes = TRUE
)
cat("inst/extdata/cases.json written\n")
