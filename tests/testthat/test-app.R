# ---- The form of an answer ---------------------------------------------------

reply_form <- function() as_schema(ellmer::type_object(
  "A reply.",
  title = ellmer::type_string("A title."),
  kind = ellmer::type_enum(c("match", "none"), "What kind."),
  number = ellmer::type_integer("A number."),
  parts = ellmer::type_array(ellmer::type_object("A part.", name = ellmer::type_string("Its name."))),
  note = ellmer::type_string("A note.", required = FALSE)
))

good_reply <- function(...) {
  replace_fields(
    list(title = "A", kind = "none", number = 2L, parts = list(list(name = "p"))), list(...)
  )
}

test_that("the form that packsmith asks for is written as a JSON schema", {
  form <- reply_form()
  expect_equal(form$type, "object")
  expect_equal(unlist(form$required), c("title", "kind", "number", "parts"))
  expect_equal(unlist(form$properties$kind$enum), c("match", "none"))
  expect_equal(form$properties$parts$items$properties$name$description, "Its name.")
})

test_that("an answer in the right form is accepted, and any other one says what is wrong", {
  wrong <- function(...) paste(misfits(good_reply(...), reply_form()), collapse = "\n")
  expect_equal(wrong(), "")
  expect_equal(wrong(note = "x", parts = list()), "")
  expect_match(wrong(title = NULL), "`title` is missing", fixed = TRUE)
  expect_match(wrong(title = list("A")), "`title` must be a text", fixed = TRUE)
  expect_match(wrong(kind = "maybe"), "`kind` must be one of: match, none", fixed = TRUE)
  expect_match(wrong(number = "two"), "`number` must be a number", fixed = TRUE)
  expect_match(wrong(parts = list(name = "p")), "`parts` must be a list", fixed = TRUE)
  expect_match(wrong(parts = list(list(name = "p"), list())), "`parts[2]$name` is missing", fixed = TRUE)
  expect_match(misfits("A", reply_form()), "must be a JSON object")
})

# ---- Passing questions on ----------------------------------------------------

# Answers that are there before the question is asked, so that nothing has to wait.
local_box <- function(..., env = parent.frame()) {
  box <- withr::local_tempdir(.local_envir = env)
  answers <- list(...)
  for (i in seq_along(answers)) hand_in(box, i, answers[[i]])
  box
}

test_that("a chat that passes questions on works like any other", {
  box <- local_box(good_reply(title = "\u00dcber \"alles\"\nneu"))
  chat <- get_chat(relay_chat(box))
  got <- ask_ai(chat, "What do you think?", ellmer::type_object("R", title = ellmer::type_string("T")))
  expect_equal(got$title, "\u00dcber \"alles\"\nneu")
  asked <- question_in(box, 1)
  expect_equal(asked$text, "What do you think?")
  expect_equal(asked$kind, "ai")
  expect_equal(asked$schema$properties$title$type, "string")
})

test_that("only questions about checks are marked for the helper", {
  box <- local_box(list(), list(), list())
  type <- ellmer::type_object("R")
  chat <- relay_chat(box)
  ask_ai(chat, "plan", type)
  ask_ai(fresh_chat(chat, "checks"), "checks", type)
  ask_ai(fresh_chat(chat), "code", type)
  expect_equal(
    vapply(1:3, function(i) question_in(box, i)$for_checker, NA), c(FALSE, TRUE, FALSE)
  )
})

test_that("a later question about checks repeats what was said, for a helper that is new", {
  box <- local_box(list(code = "my first check"), list(code = "b"), list(code = "c"))
  type <- ellmer::type_object("R")
  chat <- fresh_chat(relay_chat(box), "checks")
  ask_ai(chat, "Write a check.", type)
  ask_ai(chat, "That cannot be used.", type)
  second <- question_in(box, 2)$text
  expect_match(second, "Write a check.", fixed = TRUE)
  expect_match(second, "my first check", fixed = TRUE)
  expect_match(second, "That cannot be used.", fixed = TRUE)
  chat$set_turns(list())
  ask_ai(chat, "Afresh.", type)
  expect_equal(question_in(box, 3)$text, "Afresh.")
})

test_that("questions for the person go to the app during its builds, and only then", {
  box <- local_box("yes", "my own words")
  local({
    local_person_in(box)
    expect_equal(choose("Build this?", c("yes", "no"), shown = "The plan"), "yes")
    expect_equal(read_answer("What should change?"), "my own words")
  })
  asked <- question_in(box, 1)
  expect_equal(asked$kind, "person")
  expect_match(asked$text, "The plan.*Build this\\?")
  expect_equal(unlist(asked$schema$properties$answer$enum), c("yes", "no"))
  expect_null(question_in(box, 2)$schema$properties$answer$enum)
  expect_error(read_answer("And now?"), "ask = FALSE")
})

test_that("installing and risky code ask for consent, with everything that it is for", {
  box <- local_box("yes", "yes")
  local_person_in(box)
  local_mocked_bindings(
    comes_with = function(packages) c(big = 20L), install_from_cran = function(packages) NULL
  )
  get_missing("big", ask = TRUE)
  file <- withr::local_tempfile(fileext = ".R", lines = "f <- function() unlink('scratch')")
  utils::capture.output(approver(TRUE)(scan_code(file)))
  expect_equal(question_in(box, 1)$kind, "consent")
  expect_match(question_in(box, 1)$text, "needs big and about 20 others", fixed = TRUE)
  expect_equal(question_in(box, 2)$kind, "consent")
  expect_match(question_in(box, 2)$text, "unlink('scratch')", fixed = TRUE)
  expect_match(question_in(box, 2)$text, "deletes files", fixed = TRUE)
})

test_that("a build that is left alone stops, even where a failed answer would not stop it", {
  withr::local_options(packsmith.patience = 0)
  box <- local_box()
  end <- ending(tryCatch(
    ask_ai(relay_chat(box), "Anyone?", ellmer::type_object("R")),
    error = function(e) "went on without an answer"
  ))
  expect_match(end$stopped, "Nobody answered")
})

test_that("a build ends with its report, or with the reason why it stopped", {
  expect_equal(ending("done")$value, "done")
  expect_match(ending(cli::cli_abort(c("No luck.", i = "Try {.code this}.")))$stopped, "No luck.*Try `this`")
})

test_that("a build without a knowledge base says how to get one", {
  local_packsmith_dir()
  box <- local_box()
  run_build("Average scores", box, "Codex", FALSE)
  expect_match(jsonlite::read_json(file.path(box, "end.json"))$stopped, "kb_build")
})

test_that("a build that is left alone halfway does not look finished", {
  local_home()
  withr::local_options(packsmith.patience = 0)
  box <- local_box(look_reply("mean"), average_plan(), "yes", average_code())
  quietly(run_build("Average scores", box, "Codex", FALSE))
  expect_match(jsonlite::read_json(file.path(box, "end.json"))$stopped, "Nobody answered")
  expect_true(question_in(box, 5)$for_checker)
  expect_equal(my_packages()$status, "unfinished")
  expect_error(try_package("toypkg"), "not finished")
})

test_that("the report of a build in an app says who may have seen the code", {
  expect_match(made_in("Codex", FALSE), "Made in Codex. The author of the checks may have seen", fixed = TRUE)
  expect_match(made_in("Claude Code", TRUE), "helper that cannot open the code", fixed = TRUE)
})

# ---- The tools ---------------------------------------------------------------

# An app with one build, whose R process is only pretended to run.
fake_app <- function(..., helper = FALSE, alive = TRUE, env = parent.frame()) {
  withr::local_options(packsmith.app_wait = 0, packsmith.helper_wait = 0, .local_envir = env)
  app <- new_app(helper)
  box <- withr::local_tempdir(.local_envir = env)
  questions <- list(...)
  for (i in seq_along(questions)) write_note(questions[[i]], box_file(box, "question", i))
  app$builds <- list(list(process = list(is_alive = function() alive), box = box))
  app
}

ai_question <- function(text = "Write the code.", for_checker = FALSE) {
  list(kind = "ai", for_checker = for_checker, text = text,
       schema = as_schema(ellmer::type_object("R", code = ellmer::type_string("Code."))))
}

person_question <- function(text = "Build this?", kind = "person") {
  list(kind = kind, for_checker = FALSE, text = text, schema = list(
    type = "object", required = list("answer"),
    properties = list(answer = list(type = "string", enum = list("yes", "no")))
  ))
}

use <- function(app, tool, ...) use_tool(app, tool, list(...))
box_of <- function(app) app$builds[[1]]$box

test_that("a question for the AI comes with the form of the answer", {
  app <- fake_app(ai_question())
  got <- use(app, "next_step", build = 1)
  expect_false(got$failed)
  expect_match(got$text, "Write the code.", fixed = TRUE)
  expect_match(got$text, "\"code\"", fixed = TRUE)
  expect_match(got$text, "build 1 and question 1", fixed = TRUE)
})

test_that("a usable answer reaches the build, and any other comes back with the reason", {
  app <- fake_app(ai_question())
  got <- use(app, "answer", build = 1, question = 1, answer = list(coed = "f"))
  expect_true(got$failed)
  expect_match(got$text, "`code` is missing", fixed = TRUE)
  expect_false(is_answered(box_of(app), 1))
  got <- use(app, "answer", build = 1, question = 1, answer = "{not json")
  expect_match(got$text, "not valid JSON")
  got <- use(app, "answer", build = 1, question = 2, answer = list(code = "f"))
  expect_match(got$text, "Question 2 is not open")
  got <- use(app, "answer", build = 1, question = 1, answer = "{\"code\": \"f\"}")
  expect_false(got$failed)
  expect_match(got$text, "still working")
  expect_equal(jsonlite::read_json(box_file(box_of(app), "answer", 1))$answer$code, "f")
  got <- use(app, "answer", build = 1, question = 1, answer = list(code = "g"))
  expect_match(got$text, "Question 1 is not open")
})

test_that("the main AI is told of a question about checks, but not what it says", {
  secret <- ai_question("Compare it with psych::alpha.", for_checker = TRUE)
  for (helper in c(TRUE, FALSE)) {
    app <- fake_app(secret, helper = helper)
    got <- use(app, "next_step", build = 1)$text
    expect_no_match(got, "psych")
    expect_match(got, if (helper) "packsmith:checker" else "another agent", fixed = TRUE)
    expect_match(use(app, "check_question", build = 1)$text, "psych::alpha", fixed = TRUE)
  }
})

test_that("the helper sees only questions about checks", {
  app <- fake_app(ai_question("Here is the code."))
  got <- use(app, "check_question", build = 1)$text
  expect_no_match(got, "Here is the code")
  expect_match(got, "no question about checks")
  # Nor after an answer, when the next question is one for the main AI.
  app <- fake_app(ai_question(for_checker = TRUE))
  write_note(ai_question("Here is the code."), box_file(box_of(app), "question", 2))
  hand_in(box_of(app), 1, list(code = "a"))
  expect_no_match(use(app, "check_question", build = 1)$text, "Here is the code")
})

test_that("the helper is told that its checks were handed in", {
  # The build asks the next question only once it has an answer.
  next_question <- ai_question("Here is the code.")
  local_mocked_bindings(hand_in = function(box, number, answer) {
    write_note(list(answer = answer), box_file(box, "answer", number))
    write_note(next_question, box_file(box, "question", number + 1))
  })
  app <- fake_app(ai_question("Here is the code."))
  expect_no_match(use(app, "check_question", build = 1)$text, "handed in")

  app <- fake_app(ai_question(for_checker = TRUE))
  got <- use(app, "answer", build = 1, question = 1, answer = list(code = "a"))$text
  expect_match(got, "^The checks for this build are handed in")
  expect_match(got, "say only \"The checks are handed in.\"", fixed = TRUE)
  expect_no_match(got, "Here is the code")
  expect_match(use(app, "check_question", build = 1)$text, "handed in")

  # Another question about checks comes first.
  next_question <- ai_question("Look again.", for_checker = TRUE)
  app <- fake_app(ai_question(for_checker = TRUE))
  got <- use(app, "answer", build = 1, question = 1, answer = list(code = "a"))$text
  expect_match(got, "Look again.", fixed = TRUE)
  expect_no_match(got, "handed in")
})

test_that("what the person decides is shown to them and never decided by the AI", {
  app <- fake_app(person_question("The plan\n\nBuild this?"))
  got <- use(app, "next_step", build = 1)$text
  expect_match(got, "The plan\n\nBuild this?", fixed = TRUE)
  expect_match(got, "yes / no", fixed = TRUE)
  expect_match(got, "person", fixed = TRUE)
  got <- use(app, "answer", build = 1, question = 1, answer = list(answer = "maybe"))
  expect_match(got$text, "must be one of: yes, no")
  use(app, "answer", build = 1, question = 1, answer = list(answer = "yes"))
  expect_equal(jsonlite::read_json(box_file(box_of(app), "answer", 1))$answer, "yes")
})

test_that("a yes to an installation or risky code counts only for exactly what it is for", {
  ask <- person_question("The plan needs big.\nInstall from CRAN?", kind = "consent")
  app <- fake_app(ask)
  expect_match(use(app, "next_step", build = 1)$text, "get_consent")
  got <- use(app, "answer", build = 1, question = 1, answer = list(answer = "yes"))
  expect_true(got$failed)
  expect_match(got$text, "get_consent")
  got <- use(app, "get_consent", build = 1, question = 1, request = "Install a package?")
  expect_true(got$failed)
  expect_match(got$text, "The plan needs big.", fixed = TRUE)
  expect_false(is_answered(box_of(app), 1))
  got <- use(app, "get_consent", build = 1, question = 1,
             request = "The plan needs big. Install from CRAN?")
  expect_false(got$failed)
  expect_equal(jsonlite::read_json(box_file(box_of(app), "answer", 1))$answer, "yes")

  app <- fake_app(ask)
  use(app, "answer", build = 1, question = 1, answer = list(answer = "no"))
  expect_equal(jsonlite::read_json(box_file(box_of(app), "answer", 1))$answer, "no")

  app <- fake_app(person_question())
  got <- use(app, "get_consent", build = 1, question = 1, request = "Build this?")
  expect_match(got$text, "`answer`", fixed = TRUE)
})

test_that("a long question comes in parts that together are the whole", {
  lines <- sprintf("Line %05d of a long question.", 1:2000)
  app <- fake_app(ai_question(paste(lines, collapse = "\n")))
  first <- use(app, "next_step", build = 1)$text
  expect_lt(nchar(first), 26000)
  expect_match(first, "Part 1 of 3", fixed = TRUE)
  expect_match(first, "call `next_step` with part 2", fixed = TRUE)
  rest <- vapply(2:3, function(i) use(app, "next_step", build = 1, part = i)$text, "")
  whole <- paste(c(first, rest), collapse = "\n")
  expect_true(all(vapply(lines, grepl, NA, whole, fixed = TRUE)))
  expect_match(rest[2], "\"code\"", fixed = TRUE)
  expect_true(use(app, "next_step", build = 1, part = 4)$failed)
  # One endless line is divided as well.
  expect_equal(paste(in_parts(strrep("x", 50000)), collapse = ""), strrep("x", 50000))
})

test_that("a step says what has happened, once, and how the build ended", {
  app <- fake_app()
  box <- box_of(app)
  writeLines(c("\u2192 Searching", "! big could not be installed"), file.path(box, "progress.log"), useBytes = TRUE)
  got <- use(app, "next_step", build = 1)$text
  expect_match(got, "big could not be installed", fixed = TRUE)
  expect_match(got, "still working")
  expect_no_match(use(app, "next_step", build = 1)$text, "big could not")
  write_note(list(report = "toypkg took 1 minute.", package = "toypkg"), file.path(box, "end.json"))
  got <- use(app, "next_step", build = 1)$text
  expect_match(got, "toypkg took 1 minute.", fixed = TRUE)
  expect_match(got, "keep_or_drop", fixed = TRUE)
  write_note(list(stopped = "Nobody answered."), file.path(box, "end.json"))
  got <- use(app, "next_step", build = 1)$text
  expect_match(got, "stopped.*Nobody answered.")
  expect_no_match(got, "keep_or_drop")
})

test_that("a build that crashed says so instead of going on forever", {
  app <- fake_app(ai_question(), alive = FALSE)
  got <- use(app, "next_step", build = 1)$text
  expect_match(got, "stopped unexpectedly")
  expect_match(use(app, "answer", build = 1, question = 1, answer = list(code = "f"))$text, "not open")
})

test_that("a helper is not kept waiting as long as the main AI", {
  app <- fake_app()
  withr::local_options(packsmith.app_wait = 45, packsmith.helper_wait = 0.5)
  expect_lt(system.time(use(app, "check_question", build = 1))[["elapsed"]], 5)
})

test_that("mistakes in a call are explained", {
  app <- fake_app()
  expect_match(use(app, "next_step", build = 7)$text, "no build 7")
  expect_match(use(app, "next_step")$text, "`build` is missing", fixed = TRUE)
  expect_match(use(app, "answer", build = "one", question = 1, answer = list())$text, "`build` must be a number", fixed = TRUE)
})

test_that("functions are found for the AI in plain text", {
  local_packsmith_dir()
  app <- fake_app()
  expect_match(use(app, "find_functions", query = "alpha")$text, "kb_build")
  con <- local_toy_kb()
  dir.create(packsmith_dir(), recursive = TRUE, showWarnings = FALSE)
  file.copy(con@dbname, kb_path())
  got <- use(app, "find_functions", query = "Mantel-Haenszel DIF", n = 2)$text
  expect_match(got, "difR::difMH: Mantel-Haenszel DIF method", fixed = TRUE)
  expect_length(gregexpr("::", got)[[1]], 2)
  expect_match(use(app, "find_functions", query = "zzzz")$text, "Nothing")
})

test_that("a draft is kept or dropped, but a kept package is not deleted from an app", {
  local_packsmith_dir()
  app <- fake_app()
  toy <- local_toy_package("average <- function(x) mean(x)")
  dir.create(draft_dir(), recursive = TRUE)
  file.copy(toy$path, draft_dir(), recursive = TRUE)
  expect_match(use(app, "keep_or_drop", package = "other", decision = "drop")$text, "No package called")
  expect_match(use(app, "keep_or_drop", package = "toypkg", decision = "maybe")$text, "one of: keep, drop")
  expect_match(use(app, "keep_or_drop", package = "toypkg", decision = "drop")$text, "Dropped")
  expect_equal(nrow(my_packages()), 0)
  dir.create(kept_dir(), recursive = TRUE)
  file.copy(toy$path, kept_dir(), recursive = TRUE)
  got <- use(app, "keep_or_drop", package = "toypkg", decision = "drop")
  expect_true(got$failed)
  expect_match(got$text, "in R")
  expect_true(dir.exists(file.path(kept_dir(), "toypkg")))
})
