# Live builds with a real AI model, for the requests in requests.csv. Costs money:
# about 10 cents for each request.
# Usage: Rscript data-raw/benchmark.R <number> [provider] [without]
# "without" leaves out the definitions and test cases for common methods.
# Builds land in the usual drafts folder; set R_USER_DATA_DIR to redirect them.
# Stands in for a person who approves every plan and installation, but no code that
# writes files, runs system commands or uses the internet.
pkgload::load_all(quiet = TRUE)
arguments <- commandArgs(TRUE)
id <- as.integer(arguments[1])
provider <- if (length(arguments) > 1) arguments[2] else "openai"
options(packsmith.cases = !"without" %in% arguments)
requests <- read.csv("data-raw/requests.csv")
request <- requests$request[requests$id == id]

asked <- character()
assignInNamespace("choose", function(question, choices) {
  answer <- if (question == "Run it?") "no" else choices[1]
  asked <<- c(asked, paste(question, "->", answer))
  answer
}, "packsmith")
assignInNamespace("read_answer", function(question) {
  asked <<- c(asked, question)
  "Whatever is most common."
}, "packsmith")
judge <- known_problems
assignInNamespace("known_problems", function(label, code, ...) {
  problems <- judge(label, code, ...)
  if (length(problems)) cat("REFUSED", label, "\n", code, "\n", paste("-", problems, collapse = "\n"), "\n")
  problems
}, "packsmith")
install <- install_from_cran
waited <- 0
assignInNamespace("install_from_cran", function(packages) {
  # Builds that run at the same time take turns to install.
  start <- Sys.time()
  lock <- file.path(Sys.getenv("PACKSMITH_LOCK", tempdir()), "installing")
  while (!dir.create(lock, showWarnings = FALSE)) Sys.sleep(1)
  on.exit(unlink(lock, recursive = TRUE))
  utils::capture.output(install(packages))
  waited <<- waited + as.numeric(difftime(Sys.time(), start, units = "mins"))
}, "packsmith")

started <- Sys.time()
failure <- NULL
path <- tryCatch(
  make_package(request, chat = provider, ask = TRUE),
  error = function(e) {
    failure <<- conditionMessage(e)
    NULL
  }
)
minutes <- as.numeric(difftime(Sys.time(), started, units = "mins"))
marker <- if (!is.null(path)) read_marker(path)
plan <- if (!is.null(path)) saved_plan(path)
evidence <- unlist(marker$evidence)
result <- list(
  id = id, cases = getOption("packsmith.cases"), name = marker$name, stopped = failure,
  minutes = round(minutes - waited, 1), installing = round(waited, 1),
  cost = sum(as.numeric(sub("\\$", "", ellmer::token_usage()$price))),
  labels = as.list(evidence), remarks = marker$remarks, repairs = marker$repairs,
  corrected = NROW(marker$corrected_checks), errors = marker$errors,
  uses = planned_uses(plan), compared = planned_comparisons(plan),
  asked = asked, path = path
)
cat("\nRESULT", jsonlite::toJSON(result, auto_unbox = TRUE, null = "null"), "\n")
