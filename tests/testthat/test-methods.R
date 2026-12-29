toy_methods <- data.frame(
  name = c("mantel_haenszel_dif", "computerized_adaptive_testing"),
  area = c("Differential item functioning", "Adaptive testing"),
  synonyms = c("mantel haenszel|MH DIF", "adaptive test|CAT")
)

test_that("a function is linked to its method, with the words that show why", {
  got <- tag_methods(
    function_row("a::mh", "Mantel-Haenszel test for DIF"), toy_methods
  )
  expect_equal(got$from_id, "a::mh")
  expect_equal(got$type, "implements")
  expect_equal(got$to_id, "mantel_haenszel_dif")
  expect_equal(got$evidence, "Mantel-Haenszel")
})

test_that("the description counts as well as the title", {
  got <- tag_methods(
    function_row("a::sim", "Simulate", "Runs adaptive  tests."), toy_methods
  )
  expect_equal(got$to_id, "computerized_adaptive_testing")
})

test_that("acronyms match only as whole words in capitals", {
  rows <- rbind(
    function_row("a::one", "Models for categorical data"),
    function_row("a::two", "Feed the cat"),
    function_row("a::three", "Simulate a CAT")
  )
  expect_equal(tag_methods(rows, toy_methods)$from_id, "a::three")
})

test_that("no match gives no links", {
  expect_equal(nrow(tag_methods(function_row("a::b", "Plot"), toy_methods)), 0)
})

test_that("the methods list covers every area without ambiguous synonyms", {
  m <- read_methods()
  areas <- c(
    "Item response theory", "Correspondence analysis and optimal scaling",
    "Factor analysis", "Structural equation models",
    "Multidimensional scaling", "Classical test theory",
    "Knowledge structures", "Latent class and profile analysis",
    "Paired comparisons and rankings", "Network psychometrics",
    "Bayesian psychometrics", "Differential item functioning",
    "Linking and equating", "Adaptive testing", "Cognitive diagnosis",
    "Reliability", "Careless responding"
  )
  expect_setequal(unique(m$area), areas)
  expect_true(all(table(m$area) >= 3))
  expect_gte(nrow(m), 60)
  expect_equal(anyDuplicated(m$name), 0)
  synonyms <- tolower(unlist(strsplit(m$synonyms, "|", fixed = TRUE)))
  expect_equal(synonyms[duplicated(synonyms)], character())
})

test_that("the words of a method must stand next to each other", {
  methods <- data.frame(
    name = c("g_theory", "linking"), area = "x", synonyms = c("D stud", "mean mean|mantel haenszel")
  )
  apart <- rbind(
    function_row("a::one", "Simulate data, not a real study"),
    function_row("a::two", "The mean of each item and the mean of the test"),
    function_row("a::three", "Mantel and Haenszel")
  )
  expect_equal(nrow(tag_methods(apart, methods)), 0)
  together <- rbind(
    function_row("a::one", "A D study"), function_row("a::two", "D-studies"),
    function_row("a::three", "Mean\u2013mean linking"), function_row("a::four", "Mantel \u2010 Haenszel")
  )
  expect_equal(tag_methods(together, methods)$from_id, paste0("a::", c("one", "two", "three", "four")))
})

test_that("linear equating is recognised however a help page words it", {
  pages <- rbind(
    function_row("a::one", "The linear method of equating"),
    function_row("a::two", "Equate", "The linear method of test equating."),
    function_row("a::three", "The mean method of equating"),
    function_row("a::four", "Equate", "The mean method of test equating."),
    function_row("a::five", "The equipercentile method of equating"),
    function_row("a::six", "Linear methods for regression")
  )
  got <- tag_methods(pages, read_methods())
  expect_equal(
    got$from_id[got$to_id == "linear_equating"],
    paste0("a::", c("one", "two", "three", "four"))
  )
})

test_that("observed score linking and equating counts as test equating", {
  pages <- rbind(
    function_row("a::one", "Observed Score Linking and Equating"),
    function_row("a::two", "Equate", "Methods for observed-score linking and equating."),
    function_row("a::three", "Linking observed scores to a database")
  )
  got <- tag_methods(pages, read_methods())
  expect_equal(got$from_id[got$to_id == "test_equating"], c("a::one", "a::two"))
  expect_false("linear_equating" %in% got$to_id)
})
