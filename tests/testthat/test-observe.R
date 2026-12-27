test_that("what a function really returns is seen by running its own example", {
  seen <- observe_return("jsonlite::fromJSON")
  expect_match(seen, "fromJSON(", fixed = TRUE)
  expect_match(seen, "data.frame")
  expect_match(seen, "returned:", fixed = TRUE)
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

test_that("every part of a large result is named, also the columns of its tables", {
  parts <- stats::setNames(lapply(1:40, function(i) list(a = i, b = letters, c = 1:9)), paste0("part", 1:40))
  parts$answers <- data.frame(item.first = 1:3, answer.first = c(0, 1, 1), time.first = 1:3)
  text <- overview(parts, 2500)
  expect_lte(nchar(text), 2500)
  for (name in c("part1", "part40", "answers", "item.first", "time.first")) {
    expect_match(text, name, fixed = TRUE)
  }
  # A small result is shown as it is, and a huge one never takes more room.
  expect_match(overview(list(value = 3L), 2500), "$ value: int 3", fixed = TRUE)
  expect_match(overview(c(1.5, 2), 2500), "num [1:2] 1.5 2", fixed = TRUE)
  expect_lte(nchar(overview(stats::setNames(as.list(1:5000), paste0("long_name_", 1:5000)), 2500)), 2500)
  expect_type(overview(list(1, NULL, list()), 40), "character")
})
