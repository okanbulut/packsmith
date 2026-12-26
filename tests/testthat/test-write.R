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

test_that("code that drops a planned reuse is refused", {
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("psych::alpha", "stats::median")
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

test_that("an installed package without the planned function needs updating", {
  plan <- toy_plan()
  plan$functions[[1]]$uses <- list("xml2::no_such_function")
  expect_error(check_installed(plan), "Update")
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
