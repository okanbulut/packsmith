test_that("a description becomes a checked draft", {
  local_home(full = TRUE)
  chat <- fake_chat(list(look_reply("mean"), average_plan(), average_code(), average_checks()))
  path <- quietly(make_package("Average scores", chat = chat, ask = FALSE))
  got <- my_packages()
  expect_equal(got$name, "toypkg")
  expect_equal(got$status, "draft")
  expect_equal(got$evidence, "average: matched")
  expect_equal(basename(path), "toypkg")
})

test_that("a package may be written without building on any other", {
  local_home()
  plan <- average_plan(checks = list(list(
    fun = "average", kind = "recover", against = NULL, description = "The mean of 1, 2, 6 is 3."
  )))
  checks <- average_checks()
  checks$checks[[1]]$code <- 'test_that("mean", { expect_equal(average(c(1, 2, 6)), 3) })'
  chat <- fake_chat(list(look_reply("mean"), plan, average_code(), checks))
  quietly(make_package("Average scores", chat = chat, ask = FALSE))
  expect_equal(my_packages()$evidence, "average: recovered")
})

test_that("the report states the evidence and what to do next", {
  local_home()
  chat <- fake_chat(list(look_reply("mean"), average_plan(), average_code(), average_checks()))
  utils::capture.output(
    said <- testthat::capture_messages(make_package("Average scores", chat, ask = FALSE))
  )
  said <- paste(said, collapse = "")
  expect_match(said, "matched")
  expect_match(said, "try_package")
  expect_match(said, "drop_package")
})

test_that("cancelling writes nothing", {
  local_home()
  local_answers("cancel")
  chat <- fake_chat(list(look_reply("mean"), average_plan()))
  expect_null(quietly(make_package("Average scores", chat = chat, ask = TRUE)))
  expect_equal(nrow(my_packages()), 0)
  expect_false(dir.exists(draft_dir()))
})

test_that("a change leads to a new plan before anything is built", {
  local_home()
  local_answers("change", "Call it something else", "cancel")
  chat <- fake_chat(list(
    look_reply("mean"), average_plan(), look_reply("mean"), average_plan()
  ))
  quietly(make_package("Average scores", chat = chat, ask = TRUE))
  expect_match(chat$log$prompts[3], "Call it something else")
})

test_that("a vague request is clarified, or stops when nobody can answer", {
  local_home()
  question <- look_reply(question = "Which scores?")
  chat <- fake_chat(list(question))
  expect_error(quietly(make_package("Do it", chat = chat, ask = FALSE)), "Which scores?")

  local_answers("Exam scores", "cancel")
  chat <- fake_chat(list(question, look_reply("mean"), average_plan()))
  quietly(make_package("Do it", chat = chat, ask = TRUE))
  expect_match(chat$log$prompts[2], "Exam scores")
})

test_that("an existing answer stops a build that nobody is watching", {
  local_home()
  chat <- fake_chat(list(look_reply("mean"), average_plan(existing = "mirt::mirt")))
  expect_error(
    quietly(make_package("Average scores", chat = chat, ask = FALSE)), "mirt::mirt"
  )
  expect_equal(nrow(my_packages()), 0)
})

test_that("without an AI key nothing starts", {
  local_home()
  withr::local_envvar(OPENAI_API_KEY = NA, ANTHROPIC_API_KEY = NA, GOOGLE_API_KEY = NA)
  withr::local_options(packsmith.chat = NULL)
  expect_error(make_package("Average scores", ask = FALSE), "OPENAI_API_KEY")
})

test_that("without a knowledge base the message says how to get one", {
  local_packsmith_dir()
  chat <- fake_chat(list())
  expect_error(make_package("Average scores", chat = chat, ask = FALSE), "kb_build")
  expect_length(chat$log$prompts, 0)
})

test_that("missing packages are installed only after a yes", {
  local_home()
  installed <- character()
  local_mocked_bindings(
    check_installed = function(plan) setdiff("someMissingPackage", installed),
    install_from_cran = function(packages) installed <<- packages
  )
  replies <- function() list(look_reply("mean"), average_plan(), average_code(), average_checks())
  expect_error(
    quietly(make_package("Average scores", chat = fake_chat(replies()), ask = FALSE)),
    "someMissingPackage"
  )
  expect_length(installed, 0)
  local_answers("yes", "no")
  expect_error(
    quietly(make_package("Average scores", chat = fake_chat(replies()), ask = TRUE)),
    "someMissingPackage"
  )
  expect_length(installed, 0)
  local_answers("yes", "yes")
  quietly(make_package("Average scores", chat = fake_chat(replies()), ask = TRUE))
  expect_equal(installed, "someMissingPackage")
  expect_equal(my_packages()$status, "draft")
})

test_that("a function that a new package does not offer leads to another plan", {
  local_home()
  # Like irtQ::ctt_item(): it has a help page, but only its own package can call it.
  con <- kb_open()
  packages <- package_row("xml2")
  packages$depends <- list(character())
  kb_fill(con, packages, function_row("xml2::hidden", "Mean of scores", "", "|hidden|"))
  DBI::dbDisconnect(con)
  installed <- FALSE
  local_mocked_bindings(
    is_installed = function(packages) installed | packages != "xml2",
    install_from_cran = function(packages) installed <<- TRUE
  )
  hidden <- average_plan(checks = list(one_check("average", "xml2::hidden")))
  chat <- fake_chat(c(
    list(look_reply("mean"), hidden, look_reply("mean"), hidden, average_plan()),
    list(average_code(), average_checks())
  ))
  asked <- local_answers("yes", "yes", "yes")
  said <- testthat::capture_messages(utils::capture.output(
    make_package("Average scores", chat = chat, ask = TRUE)
  ))
  expect_match(paste(said, collapse = ""), "`xml2::hidden()` cannot be used", fixed = TRUE)
  expect_match(chat$log$prompts[5], "xml2::hidden", fixed = TRUE)
  expect_no_match(chat$log$prompts[4], "xml2::hidden", fixed = TRUE)
  expect_equal(my_packages()$evidence, "average: matched")
  expect_length(asked$questions, 3)
})

test_that("an author who says that the plan cannot work is heard", {
  local_home(full = TRUE)
  no_code <- code_reply(c("# The help does not say which {mean} this", "# function calculates."), "average")
  chat <- fake_chat(list(
    look_reply("mean"), average_plan(), no_code,
    look_reply("mean"), average_plan(), average_code(), average_checks()
  ))
  said <- testthat::capture_messages(utils::capture.output(
    path <- make_package("Average scores", chat = chat, ask = FALSE)
  ))
  reason <- "The help does not say which {mean} this function calculates."
  expect_match(gsub("\\s+", " ", paste(said, collapse = "")), reason, fixed = TRUE)
  expect_match(chat$log$prompts[4], reason, fixed = TRUE)
  expect_equal(my_packages()$evidence, "average: matched")
  # The reason is not part of what the researcher asked for.
  expect_equal(saved_plan(path)$description, "Average scores")
  drop_package("toypkg")

  # Planning again helps once at most. Then the person hears the reason.
  chat <- fake_chat(rep(list(look_reply("mean"), average_plan(), no_code), 2))
  expect_error(
    quietly(make_package("Average scores", chat = chat, ask = FALSE)), "does not say which"
  )
  expect_length(chat$log$replies, 0)
})

test_that("a package that cannot be installed leads to another plan", {
  local_home()
  con <- kb_open()
  packages <- package_row("hardToInstall")
  packages$depends <- list(character())
  kb_fill(con, packages, function_row("hardToInstall::m", "Mean of scores", "", "|m|"))
  DBI::dbDisconnect(con)
  local_mocked_bindings(install_from_cran = function(packages) NULL)
  withr::defer(session$broken <- character())
  hard <- average_plan(checks = list(one_check("average", "hardToInstall::m")))
  chat <- fake_chat(c(
    list(look_reply("mean"), hard, look_reply("mean", named = list("hardToInstall"))),
    list(average_plan(), average_code(), average_checks())
  ))
  local_answers("yes", "yes", "yes")
  said <- testthat::capture_messages(utils::capture.output(
    make_package("Average scores", chat = chat, ask = TRUE)
  ))
  expect_match(paste(said, collapse = ""), "hardToInstall could not be installed", fixed = TRUE)
  # Not offered again, not even if the request names it.
  expect_match(chat$log$prompts[2], "hardToInstall::m", fixed = TRUE)
  expect_no_match(chat$log$prompts[4], "hardToInstall", fixed = TRUE)
  expect_equal(my_packages()$evidence, "average: matched")
})

test_that("a package that is only compared with may not bring in many others", {
  local_home()
  con <- kb_open()
  packages <- package_row("heavy")
  packages$depends <- list(character())
  kb_fill(con, packages, function_row("heavy::m", "Mean of scores", "", "|m|"))
  DBI::dbDisconnect(con)
  local_mocked_bindings(
    comes_with = function(packages) stats::setNames(rep(36L, length(packages)), packages),
    install_from_cran = function(packages) stop("nothing should be installed")
  )
  withr::defer(session$broken <- character())
  plan <- average_plan(checks = list(one_check("average", "heavy::m")))
  chat <- fake_chat(c(
    list(look_reply("mean"), plan, look_reply("mean")),
    list(average_plan(), average_code(), average_checks())
  ))
  local_answers("yes", "yes")
  said <- testthat::capture_messages(utils::capture.output(
    make_package("Average scores", chat = chat, ask = TRUE)
  ))
  expect_match(paste(said, collapse = ""), "heavy would bring in 36 other packages", fixed = TRUE)
  expect_equal(my_packages()$evidence, "average: matched")

  # A package the person named, or that the package builds on, may be heavy.
  plan$checks[[1]]$against <- "heavy::m"
  expect_equal(too_heavy(plan), c(heavy = 36L))
  expect_length(too_heavy(plan, named = "heavy"), 0)
  plan$functions[[1]]$uses <- list("heavy::other")
  expect_length(too_heavy(plan), 0)
})

test_that("the question before an installation says how many packages come along", {
  asked <- NULL
  local_mocked_bindings(
    comes_with = function(packages) c(big = 20L, small = 0L)[packages],
    choose = function(question, choices, ...) {
      asked <<- c(asked, question)
      "yes"
    },
    install_from_cran = function(packages) NULL
  )
  get_missing(c("big", "small"), ask = TRUE)
  get_missing("small", ask = TRUE)
  expect_match(asked[1], "needs big, small and about 20 others that they need. Install", fixed = TRUE)
  expect_match(asked[2], "needs small. Install", fixed = TRUE)
})

test_that("the number of packages that come along is counted", {
  db <- cbind(
    Package = c("a", "b", "c"), Depends = c("R (>= 4.0)", NA, NA),
    Imports = c("b, stats, cli", "c", NA), LinkingTo = NA, Suggests = NA
  )
  rownames(db) <- db[, "Package"]
  expect_equal(comes_with(c("a", "c"), db), c(a = 2L, c = 0L))
})

test_that("a check that cannot be written does not stop the build", {
  local_home()
  bad <- average_checks()
  bad$checks[[1]]$code <- "test_that('mean', { expect_equal(average(1), 1) })"
  chat <- fake_chat(c(
    list(look_reply("mean"), average_plan(), average_code()), rep(list(bad), 3)
  ))
  path <- quietly(make_package("Average scores", chat = chat, ask = FALSE))
  expect_equal(my_packages()$evidence, "average: unverified")
  # The plan that is kept with the package says so too.
  expect_equal(saved_plan(path)$checks[[1]]$kind, "none")
})

test_that("risky code is shown, and runs only if accepted", {
  local_home()
  touched <- plain_path(withr::local_tempfile())
  body <- sprintf("{ file.create('%s'); unlink('no-such-file'); sum(x, na.rm = TRUE) / sum(!is.na(x)) }", touched)
  replies <- function() list(
    look_reply("mean"), average_plan(), average_code(body), average_checks()
  )
  expect_error(
    quietly(make_package("Average scores", chat = fake_chat(replies()), ask = FALSE)), "unlink"
  )
  expect_false(file.exists(touched))
  expect_equal(my_packages()$status, "unfinished")
  expect_error(try_package("toypkg"), "not finished")
  expect_error(keep_package("toypkg", force = TRUE), "not finished")
  suppressMessages(drop_package("toypkg"))

  asked <- local_answers("yes", "yes")
  quietly(make_package("Average scores", chat = fake_chat(replies()), ask = TRUE))
  expect_true(file.exists(touched))
  expect_equal(my_packages()$evidence, "average: matched")
})

test_that("a build that cannot be repaired is reported as failed, with the reason", {
  local_home()
  wrong <- function(i) average_code(sprintf("sum(x, na.rm = TRUE) + %d", i))
  chat <- fake_chat(list(
    look_reply("mean"), average_plan(), wrong(0), average_checks(),
    list(files = list()), wrong(1), wrong(2), wrong(3)
  ))
  utils::capture.output(
    said <- testthat::capture_messages(make_package("Average scores", chat, ask = FALSE))
  )
  said <- paste(said, collapse = "")
  expect_equal(my_packages()$evidence, "average: failed")
  expect_match(said, "failed")
  expect_match(said, "to equal")
  expect_match(said, "code or the check may be wrong")
  expect_match(gsub("\\s", "", said), "toypkg/tests/testthat", fixed = TRUE)
  expect_length(chat$log$replies, 0)
})

test_that("corrected checks are reported", {
  local_home()
  slip <- average_checks()
  slip$checks[[1]]$code <- sub("base::mean(c(1, 2, 6))", "base::mean(c(1, 2, 7))",
                               slip$checks[[1]]$code, fixed = TRUE)
  chat <- fake_chat(list(
    look_reply("mean"), average_plan(), average_code(), slip,
    list(files = list(list(file = "test-average-1.R", mistake = "I mistyped a score.",
                           code = average_checks()$checks[[1]]$code)))
  ))
  utils::capture.output(
    said <- testthat::capture_messages(make_package("Average scores", chat, ask = FALSE))
  )
  said <- paste(said, collapse = "")
  expect_match(said, "I mistyped a score.")
  expect_match(said, "before:.*1, 2, 7.*after:.*1, 2, 6")
  expect_equal(my_packages()$evidence, "average: matched (a check was corrected)")
})

test_that("a question that nobody can answer stops instead of waiting forever", {
  skip_if(interactive())
  expect_error(choose("Build this?", c("yes", "no")), "ask = FALSE")
})

test_that("a yes covers only the code that was shown", {
  file <- withr::local_tempfile(fileext = ".R", lines = "f <- function() unlink('scratch')")
  asked <- local_answers("yes", "no")
  approve <- approver(TRUE)
  shown <- utils::capture.output(first <- approve(scan_code(file)))
  expect_true(first)
  expect_match(paste(shown, collapse = " "), "unlink('scratch')", fixed = TRUE)
  expect_match(paste(shown, collapse = " "), dirname(plain_path(file)), fixed = TRUE)
  expect_true(approve(scan_code(file)))
  expect_length(asked$questions, 1)

  writeLines("f <- function() unlink('~', recursive = TRUE)", file)
  utils::capture.output(second <- approve(scan_code(file)))
  expect_false(second)
  expect_length(asked$questions, 2)
})

test_that("code that does without a planned function is accepted in the end", {
  local_home()
  unused <- average_plan(functions = list(one_function("average", uses = list("jsonlite::toJSON"))))
  con <- kb_open()
  packages <- package_row("jsonlite")
  packages$depends <- list(character())
  kb_fill(con, packages, function_row("jsonlite::toJSON", "Scores as text", "", "|toJSON|"))
  DBI::dbDisconnect(con)
  replies <- function(look) {
    fake_chat(c(list(look, unused), rep(list(average_code()), 3), list(average_checks())))
  }
  said <- testthat::capture_messages(utils::capture.output(
    make_package("Average scores", chat = replies(look_reply("scores")), ask = FALSE)
  ))
  expect_match(paste(said, collapse = ""), "does without `jsonlite::toJSON()`", fixed = TRUE)
  expect_equal(my_packages()$evidence, "average: matched")
  path <- file.path(draft_dir(), "toypkg")
  expect_length(planned_uses(saved_plan(path)), 0)
  drop_package("toypkg")

  # Not if the person asked for that package.
  named <- look_reply("scores", named = list("jsonlite"))
  expect_error(
    quietly(make_package("Average scores", chat = replies(named), ask = FALSE)),
    "but the code does not"
  )
})

test_that("a build looks for another function if the planned one does not give a result", {
  local_home()
  con <- kb_open()
  packages <- package_row("stats")
  packages$depends <- list(character())
  kb_fill(con, packages, function_row("stats::sd", "Spread of scores", "", "|sd|"))
  DBI::dbDisconnect(con)
  plan <- two_results()
  plan$checks <- list(replace_fields(plan$checks[[1]], list(results = list("mean", "spread"))))
  first <- describe_checks()
  first$checks <- list(replace_fields(first$checks[[1]], list(own = list("spread"))))
  again <- list(checks = list(list(
    fun = "describe", results = list("spread"), against = "stats::sd", description = "Equal.",
    code = test_code("expect_equal(describe(c(1, 2, 7))$spread, stats::sd(c(1, 2, 7)))")
  )))
  said <- testthat::capture_messages(utils::capture.output(make_package(
    "Mean and spread", ask = FALSE,
    chat = fake_chat(list(look_reply("mean"), plan, describe_code(), first, again))
  )))
  expect_match(paste(said, collapse = ""), "spread: agrees with `?stats::sd\\(\\)")
})

test_that("the report says what confirmed each result", {
  local_home()
  build <- function(...) {
    said <- capture_messages(capture.output(make_package("Mean and spread", fake_chat(list(...)), ask = FALSE)))
    gsub("\\s+", " ", cli::ansi_strip(paste(said, collapse = " ")))
  }
  why <- "stats::median() comes closest, but is no spread."
  said <- build(look_reply("mean"), two_results(why), describe_code(), describe_checks())
  expect_match(said, paste(
    "describe(): matched, but not in every result mean: agrees with base::mean() spread:",
    "confirmed only by the AI's own calculation or simulation"
  ), fixed = TRUE)
  expect_equal(my_packages()$evidence, paste(
    "describe: matched (spread: confirmed only by the AI's own calculation or simulation)"
  ))
  expect_equal(read_marker(find_made("toypkg"))$confirmed$describe$mean, "agrees with base::mean()")
  suppressMessages(drop_package("toypkg"))

  checks <- describe_checks()
  checks$checks[[2]]$code <- test_code("expect_equal(describe(c(1, 2, 6))$spread, stats::sd(c(1, 2, 6)))")
  said <- build(look_reply("mean"), two_results(against = "stats::sd"), describe_code(), checks)
  expect_match(said, paste(
    "describe(): matched, agrees with independent existing functions mean: agrees with",
    "base::mean() spread: agrees with stats::sd()"
  ), fixed = TRUE)
  expect_equal(my_packages()$evidence, "describe: matched")
  suppressMessages(drop_package("toypkg"))

  # One result needs no list.
  said <- build(look_reply("mean"), average_plan(), average_code(), average_checks())
  expect_match(said, "average(): matched, agrees with base::mean() Try it", fixed = TRUE)
})
