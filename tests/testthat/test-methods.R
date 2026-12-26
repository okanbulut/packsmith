function_row <- function(id, title, description = NA_character_, callable = "") {
  parts <- strsplit(id, "::", fixed = TRUE)[[1]]
  data.frame(
    id, package = parts[1], name = parts[2], callable, title, description,
    usage = NA_character_, arguments = NA_character_, value = NA_character_,
    examples = NA_character_, url = NA_character_
  )
}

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
