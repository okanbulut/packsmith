# The full path with forward slashes, so that it can be compared, and written into
# code, on every system.
plain_path <- function(path) {
  file.path(normalizePath(dirname(path), "/"), basename(path))
}

# Send everything packsmith stores to a temporary folder for one test.
local_packsmith_dir <- function(env = parent.frame()) {
  dir <- plain_path(withr::local_tempdir(.local_envir = env))
  withr::local_envvar(R_USER_DATA_DIR = dir, .local_envir = env)
  dir
}

local_kb <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".sqlite", .local_envir = env)
  con <- kb_create(path)
  withr::defer(DBI::dbDisconnect(con), envir = env)
  con
}

package_row <- function(name, version = "1.0", title = name, description = "",
                        license = "MIT", psychometric = 1L, source = "cran") {
  data.frame(name, version, title, description, license,
    url = paste0("https://cran.r-project.org/package=", name),
    psychometric, source
  )
}

function_row <- function(id, title, description = NA_character_, callable = "") {
  parts <- strsplit(id, "::", fixed = TRUE)[[1]]
  data.frame(
    id, package = parts[1], name = parts[2], callable, title, description,
    usage = NA_character_, arguments = NA_character_, value = NA_character_,
    examples = NA_character_, url = NA_character_
  )
}

# A small knowledge base with a few realistic entries.
local_toy_kb <- function(env = parent.frame()) {
  con <- local_kb(env)
  packages <- rbind(
    package_row("careless", license = "GPL-2"),
    package_row("difR", license = "GPL (>= 2)"),
    package_row("lordif", license = "GPL-3"),
    package_row("psych", license = "GPL (>= 2)"),
    package_row("zoo", psychometric = 0L)
  )
  packages$depends <- list("psych", character(), "psych", character(), character())
  functions <- rbind(
    function_row("careless::longstring",
      "Identifies the longest string of identical consecutive responses",
      "Longest run of the same answer.", "|longstring|"),
    function_row("careless::mahad", "Find and graph Mahalanobis Distance (D)",
      "Flags outliers.", "|mahad|"),
    function_row("careless::careless_dataset", "Simulated dataset",
      "Simulated data with careless responses."),
    function_row("difR::difMH", "Mantel-Haenszel DIF method",
      "Performs DIF detection using the Mantel-Haenszel method.", "|difMH|"),
    function_row("difR::difLogistic", "Logistic regression DIF method",
      "Performs DIF detection.", "|difLogistic|difLogReg|"),
    function_row("lordif::lordif", "Logistic Ordinal Regression DIF",
      "Differential item functioning with IRT.", "|lordif|"),
    function_row("psych::alpha", "Cronbach's alpha",
      "Internal consistency.", "|alpha|")
  )
  kb_fill(con, packages, functions)
  con
}

# Stands in for an ellmer chat. Hands out `replies` in order, whichever
# conversation asks, and records every prompt with its conversation.
fake_chat <- function(replies) {
  log <- new.env()
  log$replies <- replies
  log$prompts <- character()
  log$conversation <- integer()
  log$started <- 0L
  start <- function() {
    log$started <- log$started + 1L
    id <- log$started
    answer <- function(..., type = NULL, convert = TRUE, echo = NULL) {
      if (length(log$replies) == 0) stop("The fake chat has no reply left.")
      log$prompts <- c(log$prompts, paste(..., collapse = "\n"))
      log$conversation <- c(log$conversation, id)
      reply <- log$replies[[1]]
      log$replies <- log$replies[-1]
      if (is.function(reply)) reply() else reply
    }
    list(chat = answer, chat_structured = answer, log = log,
         clone = function(...) start(), set_turns = function(turns) invisible())
  }
  start()
}

look_reply <- function(..., question = NULL, named = list(), suggested = list()) {
  list(question = question, queries = list(...), named = named, suggested = suggested)
}

# Stands in for CRAN: every package has the same help page. Returns the names of
# the packages that were asked for.
local_fake_cran <- function(failing = character(), env = parent.frame()) {
  asked <- new.env()
  asked$names <- character()
  local_mocked_bindings(fetch_all = function(urls, ...) {
    asked$names <- c(asked$names, names(urls))
    pages <- rep(list(testthat::test_path("fixtures/toyrasch.html")), length(urls))
    names(pages) <- names(urls)
    pages[names(urls) %in% failing] <- list(NULL)
    pages
  }, .env = env)
  asked
}

# Replace whole fields. modifyList() would merge nested lists instead.
replace_fields <- function(x, new) {
  x[names(new)] <- new
  x
}

plan_reply <- function(...) {
  replace_fields(list(
    name = "flagcare",
    title = "Flag Careless Respondents",
    question = NULL,
    existing = NULL,
    functions = list(list(
      name = "flag_careless",
      purpose = "Flags respondents with long runs of identical answers.",
      arguments = list(list(name = "x", description = "A response matrix.")),
      returns = "A logical vector.",
      missing = "Missing answers end a run.",
      uses = list("careless::longstring")
    )),
    checks = list(list(
      fun = "flag_careless", kind = "recover", against = NULL,
      description = "Simulated straightliners are flagged."
    ))
  ), list(...))
}

# A tiny real package on disk: one function, and the given check files.
local_toy_package <- function(code, checks = list(), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  path <- file.path(dir, "toypkg")
  plan <- structure(list(
    name = "toypkg", title = "Toy Package", description = "Average scores.",
    functions = list(list(
      name = "average", purpose = "Averages scores.",
      arguments = list(list(name = "x", description = "Scores.")),
      returns = "One number.", missing = "Missing scores are dropped.",
      uses = list()
    )),
    checks = list(list(fun = "average", kind = "match", against = "base::mean",
                       description = "Equal to base::mean.")),
    help = list(), packages = data.frame(name = character(), license = character())
  ), class = "packsmith_plan")
  header <- c("#' Average", "#' @param x Scores.", "#' @return One number.", "#' @export")
  dir.create(file.path(path, "R"), recursive = TRUE)
  write_code(path, list(average = paste(c(header, code), collapse = "\n")))
  write_description(path, plan, character())
  write_marker(path, name = "toypkg", title = "Toy Package", status = "draft")
  tests <- file.path(path, "tests", "testthat")
  dir.create(tests, recursive = TRUE)
  for (file in names(checks)) writeLines(checks[[file]], file.path(tests, file))
  list(path = path, plan = plan)
}

code_reply <- function(code, name) {
  list(functions = list(list(name = name, code = paste(code, collapse = "\n"))))
}
