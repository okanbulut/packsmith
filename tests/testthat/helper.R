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

# Packages a to d, and which of them use a function of another one.
local_graph <- function(env = parent.frame()) {
  con <- local_kb(env)
  packages <- rbind(
    package_row("aaa"), package_row("bbb"), package_row("ccc"), package_row("ddd"), package_row("zzz")
  )
  packages$depends <- list("bbb", "ccc", character(), "bbb", "nowhere")
  packages$minimum <- list(">= 1.2", NA, character(), NA, NA)
  packages$links <- list(character(), "zzz", character(), character(), character())
  packages$needs_r <- c(NA, NA, "99.1", NA, NA)
  packages$system <- c(NA, "GNU make", NA, NA, "JAGS (>= 4.3)")
  kb_fill(con, packages, rbind(
    function_row("aaa::one", "Tetrachoric correlation", "", "|one|"),
    function_row("bbb::two", "Tetrachoric correlation", "", "|two|also_two|"),
    function_row("ccc::three", "Tetrachoric correlation", "", "|three|")
  ))
  kb_add_uses(con, data.frame(
    from = c("aaa", "aaa::one", "ddd", "ddd", "aaa", "gone", "aaa::gone"),
    to = c("bbb::also_two", "bbb::also_two", "bbb::two", "bbb::also_two", "ccc::gone", "bbb::two", "bbb::two")
  ))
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

# Every function has main results, and every check says which ones it confirms. Most
# tests are about something else, so this names one result where a test names none.
name_results <- function(reply) {
  compared <- unlist(lapply(reply$checks, function(check) if (check$kind == "match") check$fun))
  reply$functions <- lapply(reply$functions, function(f) {
    if (is.null(f$results)) f$results <- list(list(
      name = "result",
      not_compared = if (!f$name %in% compared) "stats::median() comes closest, but does something else."
    ))
    f
  })
  reply$checks <- lapply(reply$checks, function(check) {
    if (is.null(check$results)) check$results <- list("result")
    check
  })
  reply
}

plan_reply <- function(...) {
  name_results(replace_fields(list(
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
  ), list(...)))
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

# ---- Building a small package with a fake AI ----------------------------------

average_plan <- function(...) {
  plan_reply(
    name = "toypkg", title = "Average Scores",
    functions = list(list(
      name = "average", purpose = "Averages scores.",
      arguments = list(list(name = "x", description = "Scores.")),
      returns = "One number.", missing = "Missing scores are dropped.",
      uses = list()
    )),
    checks = list(list(fun = "average", kind = "match", against = "base::mean",
                       description = "Equal to the mean.")),
    ...
  )
}

average_code <- function(body = "sum(x, na.rm = TRUE) / sum(!is.na(x))") {
  code_reply(c("#' Average scores", "#' @param x Scores.", "#' @return One number.",
    "#' @export", sprintf("average <- function(x) %s", body)), "average")
}

average_checks <- function() list(
  checks = list(list(number = 1L, code = paste(
    'test_that("mean", { expect_equal(average(c(1, 2, 6)),',
    "base::mean(c(1, 2, 6))) })"
  ))),
  missing = list(list(fun = "average", code =
    'test_that("missing", { expect_equal(average(c(1, NA, 3)), 2) })'))
)

# R's own package check takes several seconds. The first test runs it for real,
# and so does test-check.R. The others skip it.
local_home <- function(full = FALSE, env = parent.frame()) {
  if (!full) {
    local_mocked_bindings(run_package_check = function(path) {
      list(errors = character(), warnings = character())
    }, .env = env)
  }
  local_packsmith_dir(env)
  con <- kb_create(kb_path())
  packages <- package_row("mirt")
  packages$depends <- list(character())
  kb_fill(con, packages, function_row("mirt::mirt", "Item response model", "", "|mirt|"))
  DBI::dbDisconnect(con)
}

# Answer questions in order, recording what was asked.
local_answers <- function(..., env = parent.frame()) {
  answers <- list(...)
  asked <- new.env()
  asked$questions <- character()
  local_mocked_bindings(read_answer = function(question, ...) {
    if (length(answers) == 0) stop("No answer left for: ", question)
    asked$questions <- c(asked$questions, question)
    out <- answers[[1]]
    answers <<- answers[-1]
    out
  }, .env = env)
  asked
}

quietly <- function(code) {
  utils::capture.output(out <- suppressMessages(code))
  out
}

# What the AI answers when asked to plan a change.
change_reply <- function(functions = list(), checks = list(), remove = list(), ...) {
  name_results(list(functions = functions, checks = checks, remove = remove, ...))
}

one_function <- function(name, uses = list(), arguments = "x", ...) {
  replace_fields(list(
    name = name, purpose = paste("Calculates the", name, "of scores."),
    arguments = lapply(arguments, function(a) list(name = a, description = "Scores.")),
    returns = "One number.", missing = "Missing scores are dropped.", uses = uses
  ), list(...))
}

one_check <- function(fun, against) {
  list(fun = fun, kind = "match", against = against, description = paste("Equal to", against))
}

code_for <- function(name, arguments = "x", body) {
  list(name = name, code = paste(c(
    paste("#' The", name), "#'", paste("#' Calculates the", name, "of scores."),
    paste("#' @param", trimws(sub("=.*", "", strsplit(arguments, ",")[[1]])), "Scores."),
    "#' @return One number.", "#' @export",
    sprintf("%s <- function(%s) %s", name, arguments, body)
  ), collapse = "\n"))
}

test_code <- function(expectation) sprintf('test_that("it works", { %s })', expectation)

# The replies that build toypkg with average(), and then add spread().
built <- function() list(look_reply("mean"), average_plan(), average_code(), average_checks())
adding_spread <- function(number = 2L) list(
  look_reply("standard deviation"),
  change_reply(list(one_function("spread")), list(one_check("spread", "stats::sd"))),
  list(functions = list(code_for("spread", body =
    "{ x <- x[!is.na(x)]; sqrt(sum((x - sum(x) / length(x))^2) / (length(x) - 1)) }"))),
  list(
    checks = list(list(number = number, code = test_code(
      "expect_equal(spread(c(1, 2, 6)), stats::sd(c(1, 2, 6)))"))),
    missing = list(list(fun = "spread", code = test_code(
      "expect_equal(spread(c(1, NA, 3)), sqrt(2))")))
  )
)

# ---- A function with two main results ------------------------------------------

# describe() returns the mean, which base::mean() confirms, and the spread.
two_results <- function(spread = NULL, against = NULL, ...) {
  plan_reply(
    name = "toypkg", title = "Mean and Spread",
    functions = list(one_function(
      "describe", returns = "A list with mean and spread.",
      results = list(list(name = "mean"), list(name = "spread", not_compared = spread))
    )),
    checks = list(
      list(fun = "describe", kind = "match", against = "base::mean", results = list("mean"),
           description = "Equal to the mean."),
      list(fun = "describe", kind = if (is.null(against)) "recover" else "match",
           against = against, results = list("spread"), description = "Worked out by hand.")
    ), ...
  )
}

describe_code <- function() list(functions = list(code_for("describe", body =
  "{ x <- x[!is.na(x)]; m <- sum(x) / length(x); list(mean = m, spread = sqrt(sum((x - m)^2) / (length(x) - 1))) }")))

# Whole numbers would look like counts, which packsmith leaves alone when it tests how
# strict a check is.
describe_checks <- function() list(
  checks = list(
    list(number = 1L, code = test_code("expect_equal(describe(c(1, 2, 7))$mean, base::mean(c(1, 2, 7)))")),
    list(number = 2L, code = test_code("expect_equal(describe(c(1, 2, 4))$spread, sqrt(7 / 3))"))
  ),
  missing = list(list(fun = "describe", code = test_code("expect_equal(describe(c(1, NA, 3))$mean, 2)")))
)
