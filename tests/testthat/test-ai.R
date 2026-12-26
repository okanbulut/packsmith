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
