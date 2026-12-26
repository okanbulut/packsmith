test_that("a plain description finds the right function first", {
  con <- local_toy_kb()
  got <- kb_search("long string careless responding", con = con)
  expect_equal(got$id[1], "careless::longstring")
  expect_equal(got$license[1], "GPL-2")
  expect_match(got$methods[1], "long_string_index")
  expect_named(got, c("id", "title", "methods", "license", "url", "score"))
})

test_that("a method's other names find functions that never use the query's words", {
  con <- local_toy_kb()
  expect_equal(kb_search("item bias", con = con)$id[1:3] |> sort(),
               c("difR::difLogistic", "difR::difMH", "lordif::lordif"))
})

test_that("punctuation and search operators in a query are harmless", {
  con <- local_toy_kb()
  expect_no_error(got <- kb_search("DIF (2PL) - what's \"best\"? AND NOT *", con = con))
  expect_gt(nrow(got), 0)
})

test_that("a search with no match, or no words, gives no rows", {
  con <- local_toy_kb()
  expect_equal(nrow(kb_search("xylophone", con = con)), 0)
  expect_equal(nrow(kb_search("?!", con = con)), 0)
})

test_that("n limits the number of results", {
  con <- local_toy_kb()
  expect_equal(nrow(kb_search("DIF", n = 2, con = con)), 2)
})

test_that("searching needs no AI key", {
  withr::local_envvar(OPENAI_API_KEY = NA, ANTHROPIC_API_KEY = NA, GOOGLE_API_KEY = NA)
  con <- local_toy_kb()
  expect_gt(nrow(kb_search("reliability alpha", con = con)), 0)
})

test_that("only real functions exist as far as the knowledge base is concerned", {
  con <- local_toy_kb()
  expect_equal(
    kb_has(c("careless::longstring", "careless::nope", "difR::difLogReg",
             "careless::careless_dataset", "nopkg::longstring", "junk"), con),
    c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("alternatives share a method and come from another package", {
  con <- local_toy_kb()
  expect_equal(kb_alternatives("difR::difLogReg", con), "lordif::lordif")
  expect_equal(kb_alternatives("psych::alpha", con), character())
})

test_that("dependencies between packages are stored as links", {
  con <- local_toy_kb()
  edges <- DBI::dbGetQuery(con, "SELECT from_id FROM edges WHERE type = 'depends' AND to_id = 'psych'")
  expect_setequal(edges$from_id, c("careless", "lordif"))
})

test_that("everyday wording for choosing the number of factors is understood", {
  con <- local_kb()
  packages <- rbind(package_row("psych"), package_row("other"))
  packages$depends <- list(character(), character())
  kb_fill(con, packages, rbind(
    function_row("psych::fa.parallel", "Scree plots compared to random matrices",
      "One way to determine the number of factors is parallel analysis.",
      "|fa.parallel|"),
    function_row("other::keep", "Keep many rows", "Keeps rows.", "|keep|")
  ))
  expect_equal(
    kb_search("how many factors should I keep", con = con)$id[1],
    "psych::fa.parallel"
  )
})

test_that("internal helpers rank below functions meant for users", {
  con <- local_kb()
  packages <- package_row("cat")
  packages$depends <- list(character())
  kb_fill(con, packages, rbind(
    function_row("cat::item_exposure_rate", "(Internal) Item exposure rate", "",
                 "|item_exposure_rate|"),
    function_row("cat::rates", "Exposure rates of a simulated test", "", "|rates|")
  ))
  expect_equal(kb_search("item exposure rate", con = con)$id[1], "cat::rates")
})

test_that("a widely used package wins when two functions match equally", {
  con <- local_kb()
  packages <- rbind(package_row("aaa"), package_row("bbb"), package_row("ccc"),
                    package_row("ddd"))
  packages$depends <- list(character(), character(), "bbb", "bbb")
  kb_fill(con, packages, rbind(
    function_row("aaa::f", "Tetrachoric correlation", "", "|f|"),
    function_row("bbb::f", "Tetrachoric correlation", "", "|f|")
  ))
  expect_equal(kb_search("tetrachoric correlation", con = con)$id[1], "bbb::f")
})
