http_error <- function(status) {
  structure(
    class = c(paste0("httr2_http_", status), "httr2_http", "httr2_error", "error", "condition"),
    list(message = paste("HTTP", status), status = status, call = NULL)
  )
}
no_connection <- structure(
  class = c("httr2_failure", "httr2_error", "error", "condition"),
  list(message = "Could not resolve host", call = NULL)
)

test_that("a passing problem at the AI service is tried again", {
  withr::local_options(packsmith.wait = 0)
  chat <- fake_chat(list(
    function() stop(http_error(520)), function() stop(no_connection), "fine"
  ))
  expect_equal(suppressMessages(ask_ai(chat, "hello", type = NULL)), "fine")
})

test_that("a lasting problem stops with a plain message", {
  withr::local_options(packsmith.wait = 0)
  chat <- fake_chat(rep(list(function() stop(http_error(503))), 9))
  expect_error(suppressMessages(ask_ai(chat, "hello", type = NULL)), "not responding")
  expect_length(chat$log$prompts, 4)
})

test_that("other errors are passed on at once", {
  chat <- fake_chat(list(function() stop(http_error(401)), "never reached"))
  expect_error(ask_ai(chat, "hello", type = NULL), "HTTP 401")
  expect_length(chat$log$prompts, 1)
})

test_that("the last try starts from a clean conversation", {
  cleared <- 0
  chat <- fake_chat(list("bad", "bad", "good"))
  chat$set_turns <- function(turns) cleared <<- cleared + 1
  got <- ask_until_usable(
    chat, "the task", NULL, read = identity,
    problems_in = function(x) if (x == "bad") "it is bad", failure = "Gave up."
  )
  expect_equal(got, "good")
  expect_equal(cleared, 1)
  expect_match(chat$log$prompts[2], "it is bad")
  expect_equal(chat$log$prompts[3], "the task")
})

test_that("giving up says what was wrong last", {
  expect_error(
    ask_until_usable(
      fake_chat(list("a", "b", "c")), "x", NULL, read = identity,
      problems_in = function(x) paste("problem", x), failure = "Gave up."
    ),
    "problem c"
  )
})

failing_chat <- function(message, url = "https://api.example.org/v1", class = character()) {
  chat <- fake_chat(list())
  chat$tries <- new.env()
  chat$tries$n <- 0
  chat$chat_structured <- function(...) {
    chat$tries$n <- chat$tries$n + 1
    chat$tries$timeout <- getOption("ellmer_timeout_s")
    stop(errorCondition(message, class = class))
  }
  chat$get_provider <- function() structure(list(), base_url = url)
  chat
}

test_that("a model with too little room says how to give it more", {
  for (message in c(
    "HTTP 400 Bad Request.\nrequest (12986 tokens) exceeds the available context size (4096 tokens), try increasing it",
    "This model's maximum context length is 8192 tokens. However, you requested 9000 tokens."
  )) {
    expect_error(ask_ai(failing_chat(message), "x", NULL), "OLLAMA_CONTEXT_LENGTH")
  }
})

test_that("a model that cannot give structured replies is named as the problem", {
  for (message in c(
    "lexical error: invalid char in json text.\n   Sure! Here is {your} plan",
    "HTTP 400 Bad Request.\nresponse_format is not supported by this model"
  )) {
    expect_error(ask_ai(failing_chat(message), "x", NULL), "structured output")
  }
})

test_that("any other problem is passed on as it is", {
  expect_error(ask_ai(failing_chat("HTTP 401 Unauthorized."), "x", NULL),
               "^HTTP 401 Unauthorized.$")
})

test_that("a model on this computer gets more time, unless the person chose a limit", {
  waited <- function(url) {
    chat <- failing_chat("no", url)
    try(ask_ai(chat, "x", NULL), silent = TRUE)
    chat$tries$timeout
  }
  withr::local_options(ellmer_timeout_s = NULL)
  expect_equal(waited("http://localhost:11434/v1"), 3600)
  expect_equal(waited("http://127.0.0.1:8000/v1"), 3600)
  expect_null(waited("https://api.example.org/v1"))
  expect_null(getOption("ellmer_timeout_s"))
  withr::local_options(ellmer_timeout_s = 60)
  expect_equal(waited("http://localhost:11434/v1"), 60)
})
