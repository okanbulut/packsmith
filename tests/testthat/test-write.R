toy_plan <- function(...) {
  plan <- c(plan_reply(...), list(description = "Flag careless respondents"))
  plan$packages <- data.frame(
    name = c("careless", "psych"), license = c("GPL-2", "GPL (>= 2)")
  )
  plan$help <- list("careless::longstring" = "longstring(x)")
  structure(plan, class = "packsmith_plan")
}

base_plan <- function() {
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("stats::median")
  plan$packages <- plan$packages[0, ]
  plan
}

base_code <- c(
  "#' Flag careless respondents", "#' @param x A response matrix.",
  "#' @return A logical vector.", "#' @export",
  "flag_careless <- function(x) {",
  "  runs <- apply(x, 1, function(r) max(rle(r)$lengths))",
  "  runs > stats::median(runs)", "}"
)

flag_reply <- function(code = base_code) code_reply(code, "flag_careless")

description_of <- function(path) read.dcf(file.path(path, "DESCRIPTION"))[1, ]

test_that("a package is written with its code, description and marker", {
  dir <- withr::local_tempdir()
  path <- write_package(base_plan(), fake_chat(list(flag_reply())), dir)
  expect_equal(basename(path), "flagcare")
  expect_equal(readLines(file.path(path, "R", "flag_careless.R")), base_code)
  d <- description_of(path)
  expect_equal(d[["Package"]], "flagcare")
  expect_equal(d[["Imports"]], "stats")
  expect_equal(d[["License"]], "MIT + file LICENSE")
  marker <- read_marker(path)
  expect_equal(marker$name, "flagcare")
  expect_equal(marker$status, "unfinished")
  expect_match(marker$created, "^\\d{4}-\\d{2}-\\d{2}")
})

test_that("reusing a GPL package makes the new package GPL-3", {
  skip_if_not_installed("psych")
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("psych::alpha")
  code <- sub("stats::median(runs)", "psych::alpha(x)$total[[1]]", base_code, fixed = TRUE)
  path <- write_package(plan, fake_chat(list(flag_reply(code))), withr::local_tempdir())
  d <- description_of(path)
  expect_equal(d[["License"]], "GPL-3")
  expect_equal(d[["Imports"]], "psych")
})

test_that("code that strays from the plan is sent back once, then refused", {
  stray <- sub("stats::median", "psych::alpha", base_code, fixed = TRUE)
  chat <- fake_chat(list(flag_reply(stray), flag_reply()))
  write_package(base_plan(), chat, withr::local_tempdir())
  expect_match(chat$log$prompts[2], "psych::alpha", fixed = TRUE)

  bad <- list(
    "psych::alpha" = stray,
    "does not exist" = sub("stats::median", "stats::nope", base_code, fixed = TRUE),
    "library" = c("library(stats)", base_code),
    "not valid R" = "flag_careless <- function( {",
    "flag_careless" = sub("flag_careless <-", "other <-", base_code, fixed = TRUE)
  )
  for (reason in names(bad)) {
    chat <- fake_chat(rep(list(flag_reply(bad[[reason]])), 3))
    expect_error(
      write_package(base_plan(), chat, withr::local_tempdir()), reason,
      fixed = TRUE, info = reason
    )
  }
})

test_that("helpers from a package in the plan may be used, if they exist", {
  skip_if_not_installed("psych")
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("psych::alpha")
  helped <- function(helper) sub(
    "stats::median(runs)", paste0("psych::alpha(", helper, "(x))$total[[1]]"),
    base_code, fixed = TRUE
  )
  expect_length(files_problems(list(flag_careless = helped("psych::reverse.code")), plan), 0)
  expect_match(files_problems(list(flag_careless = helped("psych::nope")), plan), "does not exist")
  expect_match(files_problems(list(flag_careless = helped("ellmer::chat")), plan), "not in the plan")
})

test_that("code that drops a planned reuse is sent back, and refused if the package was named", {
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("psych::alpha", "stats::median")
  chat <- fake_chat(rep(list(flag_reply()), 3))
  expect_message(write_package(plan, chat, withr::local_tempdir()), "does without")
  expect_length(chat$log$prompts, 3)
  expect_match(chat$log$prompts[2], "plan reuses psych::alpha", fixed = TRUE)

  plan$named <- "psych"
  chat <- fake_chat(rep(list(flag_reply()), 3))
  expect_error(
    write_package(plan, chat, withr::local_tempdir()),
    "plan reuses psych::alpha", fixed = TRUE
  )
})

test_that("an existing folder is never overwritten", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "flagcare"))
  writeLines("mine", file.path(dir, "flagcare", "notes.txt"))
  chat <- fake_chat(list(flag_reply()))
  expect_error(write_package(base_plan(), chat, dir), "already exists")
  expect_equal(readLines(file.path(dir, "flagcare", "notes.txt")), "mine")
  expect_length(chat$log$prompts, 0)
})

test_that("packages that are not installed are listed", {
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("notInstalledAnywhere::f", "stats::median")
  expect_equal(check_installed(plan), "notInstalledAnywhere")
})

test_that("packages needed only for a comparison count too", {
  plan <- base_plan()
  plan$checks <- list(list(fun = "flag_careless", kind = "match",
                           against = "alsoNotInstalled::g", description = "x"))
  expect_equal(check_installed(plan), "alsoNotInstalled")
})

test_that("planned functions that an installed package does not offer are found", {
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("xml2::no_such_function", "xml2::read_xml", "stats::sd")
  expect_equal(not_offered(plan), "xml2::no_such_function")
  plan$functions[[1]]$uses <- list("notInstalledAnywhere::f")
  expect_equal(not_offered(plan), character())
})

test_that("the author can be set and is otherwise a placeholder", {
  withr::local_options(packsmith.author = NULL)
  path <- write_package(base_plan(), fake_chat(list(flag_reply())), withr::local_tempdir())
  expect_match(description_of(path)[["Authors@R"]], "example.org")
  withr::local_options(
    packsmith.author = utils::person("Ada", "Example", email = "ada@example.com")
  )
  path <- write_package(base_plan(), fake_chat(list(flag_reply())), withr::local_tempdir())
  expect_match(description_of(path)[["Authors@R"]], "ada@example.com")
})

test_that("code that calls the function it is compared with is refused", {
  plan <- base_plan()
  plan$checks <- list(list(fun = "flag_careless", kind = "match", against = "stats::median"))
  expect_match(files_problems(list(flag_careless = base_code), plan), "independent")
  plain <- sub("stats::median", "median", base_code, fixed = TRUE)
  expect_match(files_problems(list(flag_careless = plain), plan), "independent")
  plan$checks[[1]]$against <- "stats::sd"
  expect_length(files_problems(list(flag_careless = base_code), plan), 0)
})

test_that("the author of the code does not see help for the comparison", {
  plan <- base_plan()
  plan$checks <- list(list(fun = "flag_careless", kind = "match", against = "careless::longstring"))
  plan$help <- list("careless::longstring" = "Title: Secret comparison")
  chat <- fake_chat(list(flag_reply()))
  write_package(plan, chat, withr::local_tempdir())
  expect_no_match(chat$log$prompts, "Secret comparison")
})

test_that("help comments that run code are sent back", {
  tagged <- sub("#' @export", "#' @eval f()", base_code, fixed = TRUE)
  tagged <- c("#' @eval f()", base_code)
  expect_match(files_problems(list(flag_careless = tagged), base_plan()), "@eval")
})

test_that("an updated package is recognised without restarting R", {
  lib <- withr::local_tempdir()
  withr::local_libpaths(lib, action = "prefix")
  make <- function(version, name) {
    path <- file.path(withr::local_tempdir(), "updated")
    dir.create(file.path(path, "R"), recursive = TRUE)
    writeLines(c("Package: updated", paste("Version:", version), "Title: X", "Description: X.",
                 "License: GPL-3", "Author: X", "Maintainer: X <x@example.org>"),
               file.path(path, "DESCRIPTION"))
    writeLines(sprintf("export(%s)", name), file.path(path, "NAMESPACE"))
    writeLines(sprintf("%s <- function() 1", name), file.path(path, "R", "a.R"))
    install_package(path, lib)
  }
  make("1.0", "old_name")
  loadNamespace("updated")
  withr::defer(unloadNamespace("updated"))
  expect_equal(exports("updated"), "old_name")
  make("2.0", "new_name")
  expect_equal(exports("updated"), "new_name")
  expect_true(all(c("sd", "median") %in% exports("stats")))
  expect_true("mean" %in% exports("base"))
})

test_that("a helper that is called but not defined is noticed", {
  plan <- base_plan()
  problems <- function(...) files_problems(list(flag_careless = paste(c(...), collapse = "\n")), plan)
  body <- c(
    "flag_careless <- function(x, method = mean) {", "  y <- lapply(x, method)",
    "  add <- function(a) a + 1", "  stats::median(add(method(x))) %in% prepare(y)", "}"
  )
  expect_match(problems(body), "calls prepare\\(\\), which is not defined", all = FALSE)
  helper <- "prepare <- function(y) unlist(y)"
  expect_length(problems(body, helper), 0)
  # A helper may stand in the file of another function.
  files <- list(flag_careless = paste(body, collapse = "\n"), other = helper)
  expect_length(files_problems(files, plan, "flag_careless"), 0)
})
