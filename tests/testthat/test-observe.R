test_that("what a function really returns is seen by running its own example", {
  seen <- observe_return("jsonlite::fromJSON")
  expect_match(seen, "fromJSON(", fixed = TRUE)
  expect_match(seen, "data.frame")
})

test_that("a function whose example cannot be run is simply left out", {
  expect_null(observe_return("jsonlite::notThere"))
  expect_null(observe_return("notInstalledAnywhere::thing"))
})

test_that("an example that takes too long is given up on", {
  local_mocked_bindings(run_child = function(...) stop("timed out"))
  expect_null(observe_return("jsonlite::fromJSON"))
})

test_that("the AI is shown what reused and compared functions return", {
  plan <- list(
    functions = list(list(uses = list("jsonlite::fromJSON", "stats::sd"))),
    checks = list(list(against = "jsonlite::notThere")),
    help = list("jsonlite::fromJSON" = "Title: From JSON", "stats::sd" = "Title: SD")
  )
  help <- add_returns(plan)$help
  expect_match(help[["jsonlite::fromJSON"]], "Title: From JSON.*data.frame")
  expect_equal(help[["stats::sd"]], "Title: SD")
  expect_null(help[["jsonlite::notThere"]])
})
