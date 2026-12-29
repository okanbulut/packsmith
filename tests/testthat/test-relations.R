test_that("the list of relations is sound", {
  rel <- read_relations()
  expect_gt(nrow(rel), 100)
  expect_setequal(c(rel$method, rel$other), intersect(read_methods()$name, c(rel$method, rel$other)))
  expect_setequal(unique(rel$relation), method_links)
  expect_equal(anyDuplicated(rel[c("method", "relation", "other")]), 0)
  expect_false(any(rel$method == rel$other))
  # Equal numbers always depend on a condition.
  expect_true(all(nzchar(rel$note[rel$relation %in% c("same_if", "close_if")])))
  # Nothing is a kind of itself, also not through others.
  kinds <- rel[rel$relation == "kind_of", ]
  above <- function(m, seen = character()) {
    expect_false(m %in% seen)
    for (one in kinds$other[kinds$method == m]) above(one, c(seen, m))
  }
  for (m in unique(kinds$method)) above(m)
})

test_that("the relations that were reviewed are kept as decided", {
  rel <- read_relations()
  has <- function(one, relation, other) {
    any(rel$method == one & rel$relation == relation & rel$other == other)
  }
  expect_true(has("irt_linking", "kind_of", "test_equating"))
  expect_true(has("intraclass_correlation", "kind_of", "reliability"))
  expect_true(has("measurement_invariance", "alternative", "differential_item_functioning"))
  # Principal components and factor analysis stay apart.
  pair <- c("principal_component_analysis", "exploratory_factor_analysis")
  expect_false(any(rel$method %in% pair & rel$other %in% pair))
})

test_that("relations between methods are part of the knowledge graph", {
  con <- local_toy_kb()
  got <- DBI::dbGetQuery(con, "SELECT * FROM edges WHERE type = 'same_if' AND from_id = 'generalizability_theory'")
  expect_setequal(got$to_id, c("cronbach_alpha", "intraclass_correlation"))
  expect_match(got$evidence[got$to_id == "cronbach_alpha"], "items are the only facet")
})

test_that("the AI is told which methods give the same numbers, and what to compare with", {
  con <- local_toy_kb()
  text <- describe_relations(c("a G study", "generalizability theory"), con)
  expect_match(text, "generalizability_theory gives the same numbers as cronbach_alpha if the items", fixed = TRUE)
  expect_match(text, "Functions for cronbach_alpha: psych::alpha", fixed = TRUE)
  # It works from the other side too, and names no function that cannot be called.
  text <- describe_relations("Cronbach's alpha", con)
  expect_match(text, "generalizability_theory gives the same numbers as cronbach_alpha", fixed = TRUE)
  expect_no_match(text, "Functions for")
})

test_that("the AI is told which methods only answer the same question", {
  con <- local_toy_kb()
  text <- describe_relations("measurement invariance", con)
  expect_match(text, "measurement_invariance and differential_item_functioning answer the same question in another way, so their numbers differ", fixed = TRUE)
  expect_match(text, "Functions for differential_item_functioning: lordif::lordif, difR::difLogistic.", fixed = TRUE)
  # Alpha and omega are alternatives, but the condition under which they agree says more.
  text <- describe_relations("coefficient omega", con)
  expect_match(text, "coefficient_omega gives the same numbers as cronbach_alpha if", fixed = TRUE)
  expect_no_match(text, "coefficient_omega and|cronbach_alpha and coefficient_omega")
  expect_null(describe_relations("wright map", con))
  expect_null(describe_relations("something else", con))
})

test_that("whoever plans sees the relations", {
  chat <- fake_chat(list(look_reply("generalizability theory"), plan_reply()))
  plan_package("Variance components of a G study", chat = chat, con = local_toy_kb())
  expect_match(chat$log$prompts[2], "gives the same numbers as cronbach_alpha if", fixed = TRUE)
  expect_match(chat$log$prompts[2], "special case")
})

test_that("a search names other ways to the same question", {
  con <- local_toy_kb()
  got <- kb_search("differential item functioning", con = con)
  expect_equal(attr(got, "also"), "measurement_invariance")
  expect_output(print(got), "See also: measurement invariance", fixed = TRUE)
  expect_no_match(paste(capture.output(print(kb_search("longest string", con = con))), collapse = ""), "See also")
})

test_that("a comparison is circular through a related method as well", {
  con <- local_kb()
  packages <- rbind(package_row("aaa"), package_row("bbb"))
  packages$depends <- list("bbb", character())
  kb_fill(con, packages, rbind(
    function_row("aaa::g", "Generalizability theory", "", "|g|"),
    function_row("aaa::h", "Wright map", "", "|h|"),
    function_row("bbb::alpha", "Cronbach's alpha", "", "|alpha|")
  ))
  kb_add(con, "edges", kb_link(c("aaa::g", "aaa::h"), "calls", rep("bbb::alpha", 2)))
  expect_equal(rests_on("bbb::alpha", "aaa::g", con), c("aaa::g", "bbb::alpha"))
  expect_equal(rests_on("bbb::alpha", "aaa::h", con), character())
})

test_that("the functions for a method are those that fit its name best, one of each package", {
  con <- local_kb()
  packages <- rbind(package_row("aaa"), package_row("bbb"))
  packages$depends <- list(character(), character())
  kb_fill(con, packages, rbind(
    function_row("aaa::smc", "Squared multiple correlations", "A lower bound, unlike Cronbach.", "|smc|"),
    function_row("aaa::help", "Cronbach alpha", "", "|alpha|alpha.ci|"),
    function_row("bbb::alpha", "Cronbach alpha", "", "|alpha|"),
    function_row("bbb::about", "Cronbach alpha", "", ""),
    function_row("bbb::hist", "Draw a histogram", "", "|hist|"),
    function_row("bbb::read", "Read answers from a file", "", "|read|"),
    function_row("bbb::fit", "Fit a model", "", "|fit|"),
    function_row("bbb::sim", "Simulate responses", "", "|sim|")
  ))
  callers <- paste0("caller", 1:5)
  kb_add(con, "edges", kb_link(callers, "uses", rep("aaa::smc", 5)))
  # A help topic may have another name than its functions.
  expect_setequal(functions_for("cronbach_alpha", con), c("aaa::alpha", "bbb::alpha"))
  expect_equal(functions_for("wright_map", con), character())
})
