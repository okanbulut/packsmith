# toypkg 0.0.1, with one function: average().
local_toy <- function(env = parent.frame()) {
  local_home(env = env)
  lib <- withr::local_tempdir(.local_envir = env)
  withr::local_libpaths(lib, action = "prefix", .local_envir = env)
  withr::defer(if ("toypkg" %in% loadedNamespaces()) unloadNamespace("toypkg"), envir = env)
  path <- quietly(make_package("Average scores", chat = fake_chat(built()), ask = FALSE))
  list(path = path, lib = lib)
}

change <- function(replies, what = "Add the standard deviation", ask = FALSE) {
  chat <- fake_chat(replies)
  path <- quietly(change_package("toypkg", what, chat = chat, ask = ask))
  list(path = path, prompts = chat$log$prompts)
}

files_in <- function(path) list.files(file.path(path, c("R", "tests/testthat")), "\\.R$")
version <- function(path) read.dcf(file.path(path, "DESCRIPTION"), "Version")[[1]]

test_that("a new function is added, and nothing else is rewritten", {
  toy <- local_toy()
  file <- file.path(toy$path, "R", "average.R")
  write("# My own note.", file, append = TRUE)
  before <- readLines(file)

  got <- change(adding_spread())
  expect_equal(got$path, toy$path)
  expect_equal(readLines(file), before)
  expect_equal(my_packages()$evidence, "average: matched, spread: matched")
  expect_equal(my_packages()$version, "0.0.2")
  expect_setequal(files_in(got$path), c(
    "average.R", "spread.R", "test-average-1.R", "test-average-missing.R",
    "test-spread-2.R", "test-spread-missing.R"
  ))
  description <- paste(readLines(file.path(got$path, "DESCRIPTION")), collapse = " ")
  expect_match(description, "Add the standard deviation")

  # The coder sees the existing code; the author of the checks never does.
  expect_length(got$prompts, 4)
  expect_match(got$prompts[3], "My own note.", fixed = TRUE)
  expect_no_match(got$prompts[4], "My own note.", fixed = TRUE)
  expect_match(got$prompts[4], "2. spread()", fixed = TRUE)
  expect_no_match(got$prompts[4], "1. average()", fixed = TRUE)
})

test_that("a changed function gets new code and new checks", {
  toy <- local_toy()
  got <- change(what = "Let average() take weights", list(
    look_reply("weighted mean"),
    change_reply(
      list(one_function("average", arguments = c("x", "w"))),
      list(one_check("average", "stats::weighted.mean"))
    ),
    list(functions = list(code_for("average", "x, w = rep(1, length(x))",
      "sum((x * w)[!is.na(x)]) / sum(w[!is.na(x)])"))),
    list(
      checks = list(list(number = 1L, code = test_code(
        "expect_equal(average(c(1, 5), c(3, 1)), stats::weighted.mean(c(1, 5), c(3, 1)))"))),
      missing = list(list(fun = "average", code = test_code(
        "expect_equal(average(c(1, NA, 3)), 2)")))
    )
  ))
  expect_equal(my_packages()$evidence, "average: matched")
  check <- readLines(file.path(got$path, "tests", "testthat", "test-average-1.R"))
  expect_match(check, "weighted.mean")
})

test_that("removing a function removes its code, checks and help", {
  toy <- local_toy()
  change(adding_spread())
  got <- change(list(look_reply("mean"), change_reply(remove = list("average"))),
                "Remove average()")
  expect_length(got$prompts, 2)
  expect_setequal(files_in(got$path), c("spread.R", "test-spread-1.R", "test-spread-missing.R"))
  expect_equal(list.files(file.path(got$path, "man")), "spread.Rd")
  expect_equal(my_packages()$evidence, "spread: matched")
  expect_equal(my_packages()$version, "0.0.3")
})

test_that("undoing a change brings back the version before it", {
  toy <- local_toy()
  change(adding_spread())
  quietly(undo_change("toypkg"))
  expect_equal(version(toy$path), "0.0.1")
  expect_equal(my_packages()$evidence, "average: matched")
  expect_equal(my_packages()$status, "draft")
  expect_false("spread.R" %in% files_in(toy$path))
  expect_error(undo_change("toypkg"), "first version")
  # And the package can be changed again.
  change(adding_spread())
  expect_equal(my_packages()$version, "0.0.2")
})

test_that("a kept package stays in use until its new version is kept", {
  toy <- local_toy()
  quietly(keep_package("toypkg"))
  installed <- file.path(toy$lib, "toypkg")
  change(adding_spread())
  expect_equal(my_packages()$status, c("draft", "kept"))
  expect_equal(my_packages()$version, c("0.0.2", "0.0.1"))
  expect_equal(version(installed), "0.0.1")

  # Undoing now only takes away the draft.
  quietly(undo_change("toypkg"))
  expect_equal(my_packages()$status, "kept")
  expect_equal(version(installed), "0.0.1")

  change(adding_spread())
  quietly(keep_package("toypkg"))
  expect_equal(my_packages()$status, "kept")
  expect_equal(version(installed), "0.0.2")
  con <- kb_open()
  withr::defer(DBI::dbDisconnect(con))
  expect_true(kb_has("toypkg::spread", con))

  # Undoing after keeping gives the old version back as a draft.
  quietly(undo_change("toypkg"))
  expect_equal(my_packages()$status, c("draft", "kept"))
  expect_equal(my_packages()$version, c("0.0.1", "0.0.2"))
  quietly(keep_package("toypkg"))
  expect_equal(version(installed), "0.0.1")
  expect_false(kb_has("toypkg::spread", con))
})

test_that("nothing changes when the person cancels or the AI cannot plan it", {
  toy <- local_toy()
  before <- files_in(toy$path)
  local_answers("cancel")
  expect_null(change(adding_spread(), ask = TRUE)$path)
  idle <- list(look_reply("mean"), change_reply(), change_reply(), change_reply())
  expect_error(change(idle), "changes nothing")
  unknown <- change_reply(remove = list("nope"))
  expect_error(change(list(look_reply("mean"), unknown, unknown, unknown)), "nope")
  stray <- change_reply(list(one_function("spread")), list(
    one_check("spread", "stats::sd"), one_check("average", "stats::median")
  ))
  expect_error(change(list(look_reply("mean"), stray, stray, stray)), "average")
  expect_equal(files_in(toy$path), before)
  expect_equal(my_packages()$version, "0.0.1")
  expect_equal(nrow(my_packages()), 1)
})

test_that("a change that stops half way leaves the package as it was", {
  toy <- local_toy()
  replies <- adding_spread()
  replies[[3]] <- function() stop("The connection broke.")
  expect_error(change(replies), "connection broke")
  expect_equal(my_packages()$version, "0.0.1")
  expect_equal(my_packages()$status, "draft")
})

test_that("a vague change is clarified, or stops when nobody can answer", {
  local_toy()
  vague <- list(look_reply(question = "Better in what way?"))
  expect_error(change(vague, "Make it better"), "Better in what way?")
})

test_that("the person sees what is new and what stays", {
  local_toy()
  local_answers("yes")
  chat <- fake_chat(adding_spread())
  shown <- paste(utils::capture.output(suppressMessages(
    change_package("toypkg", "Add the standard deviation", chat = chat, ask = TRUE)
  )), collapse = "\n")
  expect_match(shown, "New: spread()", fixed = TRUE)
  expect_match(shown, "Stays as it is: average()", fixed = TRUE)
  expect_match(shown, "compared with stats::sd()", fixed = TRUE)
})

test_that("a corrected check of an unchanged function stays noted", {
  toy <- local_toy()
  write_marker(toy$path, corrected_checks = data.frame(
    file = "test-average-1.R", mistake = "A slip.", before = "1", after = "2"
  ))
  change(adding_spread())
  expect_equal(my_packages()$evidence,
               "average: matched (a check was corrected), spread: matched")
  expect_equal(read_marker(toy$path)$corrected_checks$file, "test-average-1.R")
})

test_that("a package from before changes were possible is explained", {
  toy <- local_toy()
  write_marker(toy$path, plan = NULL)
  expect_error(change(adding_spread()), "earlier version of packsmith")
})

test_that("dropping a package drops its earlier versions, after a question", {
  toy <- local_toy()
  change(adding_spread())
  asked <- local_answers("no", "yes")
  quietly(drop_package("toypkg"))
  expect_match(asked$questions, "earlier version")
  expect_equal(nrow(my_packages()), 1)
  quietly(drop_package("toypkg"))
  expect_equal(nrow(my_packages()), 0)
  expect_false(dir.exists(packsmith_dir("earlier", "toypkg")))
})

test_that("dropping a changed draft leaves the kept version alone", {
  toy <- local_toy()
  quietly(keep_package("toypkg"))
  change(adding_spread())
  quietly(drop_package("toypkg"))
  expect_equal(my_packages()$status, "kept")
  expect_equal(version(file.path(toy$lib, "toypkg")), "0.0.1")
})

test_that("a package from before main results were named can still be changed", {
  local_home()
  quietly(make_package("Average scores", fake_chat(built()), ask = FALSE))
  path <- find_made("toypkg")
  plan <- jsonlite::fromJSON(read_marker(path)$plan, simplifyVector = FALSE)
  plan$functions[[1]]$results <- plan$checks[[1]]$results <- NULL
  write_marker(path, plan = as.character(jsonlite::toJSON(plan, auto_unbox = TRUE)), confirmed = NULL)
  expect_equal(my_packages()$evidence, "average: matched")

  chat <- fake_chat(adding_spread())
  said <- capture_messages(capture.output(change_package("toypkg", "Add the spread", chat, ask = FALSE)))
  said <- gsub("\\s+", " ", paste(said, collapse = " "))
  expect_length(chat$log$replies, 0)
  expect_match(said, "average(): matched, agrees with an independent existing function", fixed = TRUE)
  expect_match(said, "spread(): matched, agrees with stats::sd()", fixed = TRUE)
  expect_equal(my_packages()$evidence, "average: matched, spread: matched")
})
