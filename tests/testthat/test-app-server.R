# ---- Messages ----------------------------------------------------------------

message_to <- function(app, method, params = NULL, id = 1L) {
  text <- jsonlite::toJSON(
    c(list(jsonrpc = "2.0", method = method), if (length(id)) list(id = id),
      if (length(params)) list(params = params)),
    auto_unbox = TRUE, null = "null"
  )
  reply <- respond(app, text)
  if (!is.null(reply)) jsonlite::parse_json(reply)
}

test_that("the first message agrees on a version and notes the name of the app", {
  app <- new_app()
  hello <- function(wanted, ...) message_to(app, "initialize", list(
    protocolVersion = wanted, capabilities = structure(list(), names = character()),
    clientInfo = list(...)
  ))$result
  got <- hello("2025-06-18", name = "claude-code", version = "2")
  expect_equal(got$protocolVersion, "2025-06-18")
  expect_equal(got$serverInfo$name, "packsmith")
  expect_match(got$instructions, "start_package")
  expect_lt(nchar(got$instructions), 4000)
  expect_equal(app$name, "Claude Code")
  expect_equal(hello("2099-01-01", name = "codex-mcp-client", title = "Codex")$protocolVersion, "2025-11-25")
  expect_equal(app$name, "Codex")
  hello("2025-06-18", name = "other-app")
  expect_equal(app$name, "other-app")
})

test_that("messages without a reply, and those that packsmith does not know, are handled", {
  app <- new_app()
  expect_null(message_to(app, "notifications/initialized", id = NULL))
  expect_length(message_to(app, "ping", id = "a")$result, 0)
  expect_equal(message_to(app, "ping", id = "a")$id, "a")
  # A newer app sends this first, and takes the older way after an error.
  expect_equal(message_to(app, "server/discover")$error$code, -32601)
  expect_equal(jsonlite::parse_json(respond(app, "{oops"))$error$code, -32700)
  expect_null(respond(app, ""))
  # An app's reply to a question that packsmith never asked.
  expect_null(respond(app, '{"jsonrpc":"2.0","id":5,"result":{}}'))
})

test_that("every tool is described, and only consent always goes to the person", {
  tools <- message_to(new_app(), "tools/list")$result$tools
  names(tools) <- vapply(tools, function(tool) tool$name, "")
  expect_setequal(names(tools), names(app_tools()))
  always <- vapply(tools, function(tool) {
    isTRUE(tool$`_meta`$`anthropic/requiresUserInteraction`)
  }, NA)
  expect_equal(names(tools)[always], "get_consent")
  expect_equal(unlist(tools$answer$inputSchema$required), c("build", "question", "answer"))
  expect_equal(unlist(tools$next_step$inputSchema$required), "build")
  expect_null(tools$next_step$inputSchema$properties$build$needed)
  expect_true(all(vapply(tools, function(tool) nchar(tool$description) < 500, NA)))
})

test_that("a tool that fails says so in its result", {
  got <- message_to(new_app(), "tools/call", list(name = "next_step", arguments = list(build = 3)))
  expect_true(got$result$isError)
  expect_match(got$result$content[[1]]$text, "no build 3")
  got <- message_to(new_app(), "tools/call", list(name = "nothing"))
  expect_true(got$result$isError)
})

# ---- A build over the real connection ----------------------------------------

# The server and the build are R processes that load the installed packsmith. While it is
# being developed, only its source is loaded here, so that is installed first.
local_installed <- function(env = parent.frame()) {
  source <- getNamespaceInfo("packsmith", "path")
  if (!dir.exists(file.path(source, "tests")) || !file.exists(file.path(source, "R", "make.R"))) {
    return(invisible())
  }
  lib <- withr::local_tempdir(.local_envir = env)
  callr::rcmd("INSTALL", c("--no-docs", "--no-test-load", paste0("--library=", lib), source))
  withr::local_libpaths(lib, action = "prefix", .local_envir = env)
}

# An app that starts packsmith like Claude Code does, without any settings for the language.
local_client <- function(helper = TRUE, env = parent.frame()) {
  library_paths <- paste(.libPaths(), collapse = .Platform$path.sep)
  server <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("--no-init-file", "-e", sprintf("packsmith::packsmith_server(helper=%s)", helper)),
    env = c("current", R_LIBS = library_paths, LANG = "", LC_ALL = "C"),
    stdin = "|", stdout = "|", stderr = NULL, encoding = "UTF-8"
  )
  withr::defer(server$kill(), envir = env)
  client <- new.env()
  client$server <- server
  client$lines <- character()
  client$slowest <- 0
  client$ask <- function(method, params = NULL) {
    id <- length(client$lines) + 1
    text <- jsonlite::toJSON(
      list(jsonrpc = "2.0", id = id, method = method, params = params), auto_unbox = TRUE, null = "null"
    )
    server$write_input(paste0(text, "\n"))
    started <- Sys.time()
    repeat {
      server$poll_io(1000)
      line <- server$read_output_lines(1)
      if (length(line)) break
      if (!server$is_alive()) stop("The server has stopped.")
      if (difftime(Sys.time(), started, units = "secs") > 100) stop("The server does not reply.")
    }
    client$slowest <- max(client$slowest, as.numeric(difftime(Sys.time(), started, units = "secs")))
    client$lines <- c(client$lines, line)
    jsonlite::parse_json(line)$result
  }
  client$use <- function(tool, ...) {
    client$ask("tools/call", list(name = tool, arguments = list(...)))$content[[1]]$text
  }
  client$ask("initialize", list(
    protocolVersion = "2025-11-25", clientInfo = list(name = "claude-code", version = "2")
  ))
  client
}

# Answer every question of a build in turn, and return everything that was shown.
play <- function(client, text, answers, checks) {
  shown <- list(main = text, helper = character())
  number <- 0
  for (step in 1:60) {
    if (grepl("The build has ended|The build stopped", text)) break
    if (grepl("still working", text)) {
      text <- client$use("next_step", build = 1)
    } else {
      number <- number + 1
      helping <- grepl("packsmith:checker", text)
      if (helping) shown$helper <- c(shown$helper, client$use("check_question", build = 1))
      reply <- if (helping) checks[[1]] else answers[[1]]
      if (helping) checks <- checks[-1] else answers <- answers[-1]
      text <- if (identical(reply, "consent")) {
        client$use("get_consent", build = 1, question = number,
                   request = sub("\n----.*", "", sub(".*?----\n", "", text)))
      } else {
        client$use("answer", build = 1, question = number, answer = reply)
      }
      if (helping) {
        shown$helper <- c(shown$helper, text)
        text <- client$use("next_step", build = 1)
      }
    }
    shown$main <- c(shown$main, text)
  }
  shown
}

files_of <- function(path) {
  files <- list.files(path, "\\.R$|^NAMESPACE$", recursive = TRUE)
  stats::setNames(lapply(file.path(path, files), readLines, encoding = "UTF-8"), files)
}

test_that("a build in an app gives the same package as one in R", {
  local_home(full = TRUE)
  local_installed()
  # Text that is not English must survive the way there and back.
  plan <- average_plan(title = "Average Scores (M\u00fcller)")
  code <- average_code()
  chat <- fake_chat(list(look_reply("mean"), plan, code, average_checks()))
  path <- quietly(make_package("Average scores", chat = chat, ask = FALSE))
  in_r <- list(files = files_of(path), evidence = my_packages()$evidence)
  suppressMessages(drop_package("toypkg"))

  client <- local_client()
  first <- client$use("start_package", request = "Average scores for M\u00fcller")
  shown <- play(client, first, list(look_reply("mean"), plan, list(answer = "yes"), code), list(average_checks()))
  expect_equal(my_packages()$evidence, "average: matched")
  expect_equal(files_of(path), in_r$files)
  expect_equal(my_packages()$evidence, in_r$evidence)
  expect_equal(read_marker(path)$made_in, "Claude Code")

  main <- paste(shown$main, collapse = "\n")
  expect_match(main, "Average scores for M\u00fcller", fixed = TRUE)
  expect_match(main, "average(): matched", fixed = TRUE)
  expect_match(main, "Made in Claude Code", fixed = TRUE)
  # Neither side sees what only the other one should.
  helper <- paste(shown$helper, collapse = "\n")
  expect_match(helper, "Averages scores")
  expect_no_match(helper, "sum(x, na.rm", fixed = TRUE)
  expect_no_match(main, "base::mean(c(1, 2, 6))", fixed = TRUE)

  # Each line was one message, and none took longer than apps allow.
  expect_true(all(vapply(client$lines, jsonlite::validate, NA)))
  expect_lt(client$slowest, 55)
  expect_match(client$use("keep_or_drop", package = "toypkg", decision = "drop"), "Dropped")
  expect_equal(nrow(my_packages()), 0)
})

test_that("in an app, risky code does not run without a yes", {
  local_home()
  local_installed()
  touched <- plain_path(withr::local_tempfile())
  body <- sprintf("{ file.create('%s'); sum(x, na.rm = TRUE) / sum(!is.na(x)) }", touched)
  answers <- list(look_reply("mean"), average_plan(), list(answer = "yes"), average_code(body))
  client <- local_client(helper = FALSE)
  # Without packsmith's helper, the main AI asks for the question about checks itself.
  text <- client$use("start_package", request = "Average scores")
  for (i in 1:4) {
    while (grepl("still working", text)) text <- client$use("next_step", build = 1)
    text <- client$use("answer", build = 1, question = i, answer = answers[[i]])
  }
  while (grepl("still working", text)) text <- client$use("next_step", build = 1)
  expect_match(text, "check_question")
  client$use("answer", build = 1, question = 5, answer = average_checks())
  repeat if (!grepl("still working", text <- client$use("next_step", build = 1))) break
  expect_match(text, "file.create", fixed = TRUE)
  expect_match(text, "get_consent")
  expect_false(file.exists(touched))
  text <- client$use("answer", build = 1, question = 6, answer = list(answer = "no"))
  while (grepl("still working", text)) text <- client$use("next_step", build = 1)
  expect_match(text, "was not run")
  expect_false(file.exists(touched))
  expect_equal(my_packages()$status, "unfinished")
})

test_that("the server stops, with its builds, when the app closes the connection", {
  local_home()
  local_installed()
  client <- local_client()
  client$use("start_package", request = "Average scores")
  close(client$server$get_input_connection())
  client$server$wait(10000)
  expect_false(client$server$is_alive())
})

# ---- Setting it up -----------------------------------------------------------

test_that("the lines to paste fit this computer", {
  local_packsmith_dir()
  said <- function(...) paste(utils::capture.output(suppressMessages(connect_app(...))), collapse = "\n")
  codex <- said("codex")
  expect_match(codex, "[mcp_servers.packsmith]", fixed = TRUE)
  expect_match(codex, "tools.get_consent]\napproval_mode = \"prompt\"", fixed = TRUE)
  expect_match(codex, "startup_timeout_sec", fixed = TRUE)
  command <- sub('.*command = "([^"]*)".*', "\\1", codex)
  expect_true(any(file.exists(paste0(command, c("", ".exe")))))
  claude <- said("claude")
  expect_match(claude, "claude plugin install packsmith --marketplace okanbulut/packsmith", fixed = TRUE)
  # The app would not find another R by itself.
  local_mocked_bindings(rscript_found = function() "")
  expect_match(said("claude"), "PACKSMITH_RSCRIPT", fixed = TRUE)
  local_mocked_bindings(rscript_found = function() rscript())
  expect_no_match(said("claude"), "PACKSMITH_RSCRIPT", fixed = TRUE)
  expect_message(utils::capture.output(connect_app("codex")), "kb_build")
})
