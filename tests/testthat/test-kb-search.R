test_that("a plain description finds the right function first", {
  con <- local_toy_kb()
  got <- kb_search("long string careless responding", con = con)
  expect_equal(got$id[1], "careless::longstring")
  expect_equal(got$license[1], "GPL-2")
  expect_match(got$methods[1], "long_string_index")
  expect_named(got, c("id", "title", "methods", "license", "used_by", "url", "score"))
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

test_that("being popular does not make up for a poor match", {
  con <- local_kb()
  packages <- rbind(package_row("MASS"), package_row("eq"))
  packages$depends <- list(character(), character())
  kb_fill(con, packages, rbind(
    function_row("MASS::glm.nb", "Negative binomial generalized linear model", "", "|glm.nb|"),
    function_row("MASS::other", "Something else", "", "|other|"),
    function_row("eq::lin", "Put two test forms on one linear scale by equating", "", "|lin|"),
    function_row("eq::a", "Plot a histogram", "", "|a|"),
    function_row("eq::b", "Read answers from a file", "", "|b|")
  ))
  callers <- data.frame(
    from_id = paste0("caller", 1:600), type = "uses", to_id = "MASS::glm.nb", evidence = ""
  )
  kb_add(con, "edges", callers)
  # Only one word of the question fits the popular function.
  got <- kb_search("linear scale equating of test forms", con = con)
  expect_equal(got$id[1:2], c("eq::lin", "MASS::glm.nb"))
  expect_equal(kb_search("generalized linear model", con = con)$id[1], "MASS::glm.nb")
})

test_that("words with the same stem but another meaning are not mixed up", {
  con <- local_kb()
  packages <- package_row("aaa")
  packages$depends <- list(character())
  kb_fill(con, packages, rbind(
    function_row("aaa::system", "Linear equation system", "", "|system|"),
    function_row("aaa::forms", "Put scores on a linear scale", "Several designs for equated forms.", "|forms|"),
    function_row("aaa::lda", "Discriminant analysis", "", "|lda|"),
    function_row("aaa::items", "Difficulties and discriminations of items", "", "|items|"),
    function_row("aaa::plot", "Draw a histogram", "", "|plot|")
  ))
  # "equating", "equated" and "equation" share a stem in the index.
  expect_equal(kb_search("equating", con = con)$id, "aaa::forms")
  expect_equal(kb_search("structural equations", con = con)$id, "aaa::system")
  expect_equal(kb_search("linear equating", con = con)$id[1], "aaa::forms")
  expect_equal(kb_search("Item discrimination", con = con)$id, "aaa::items")
  # A word that is found counts no less when the question holds others.
  expect_setequal(kb_search("equating and discriminant", con = con)$id, c("aaa::forms", "aaa::lda"))
})

test_that("which function calls which is stored, and what no longer exists is left out", {
  con <- local_graph()
  got <- DBI::dbGetQuery(con, "SELECT * FROM edges WHERE type IN ('uses', 'calls') ORDER BY type, from_id")
  expect_equal(got$from_id, c("aaa::one", "aaa", "ddd"))
  expect_equal(got$type, c("calls", "uses", "uses"))
  expect_equal(unique(got$to_id), "bbb::two")
})

test_that("a function that other packages call comes first when two match equally", {
  con <- local_graph()
  got <- kb_search("tetrachoric correlation", con = con)
  expect_equal(got$id[1], "bbb::two")
  expect_equal(got$used_by[match(c("aaa::one", "bbb::two"), got$id)], c(0, 2))
})

test_that("everything a package needs is found, at every level", {
  con <- local_graph()
  expect_equal(kb_needs("aaa", con), c("bbb", "ccc", "zzz", "nowhere"))
  expect_equal(kb_needs("ccc", con), character())
  edges <- DBI::dbGetQuery(con, "SELECT evidence FROM edges WHERE from_id = 'aaa' AND type = 'depends'")
  expect_equal(edges$evidence, ">= 1.2")
})

test_that("a package that needs a newer R, itself or through another, is not on offer", {
  con <- local_graph()
  expect_equal(function_exists(c("aaa::one", "bbb::two", "ccc::three"), con), c(FALSE, FALSE, FALSE))
  DBI::dbExecute(con, "UPDATE packages SET needs_r = '3.0' WHERE name = 'ccc'")
  expect_equal(function_exists(c("aaa::one", "bbb::two", "ccc::three"), con), c(TRUE, TRUE, TRUE))
})

test_that("a request that names an author finds the functions whose help cites them", {
  con <- local_kb()
  packages <- rbind(package_row("two"), package_row("other"))
  packages$depends <- list(character(), character())
  functions <- rbind(
    function_row("two::simulated", "Number of factors by simulated data", "", "|simulated|"),
    function_row("other::count", "Number of factors", "", "|count|"),
    function_row("other::horn", "Horn plot of eigenvalues", "", "|horn|"),
    # Words count by how rare they are.
    function_row("other::hist", "Draw a histogram", "", "|hist|"),
    function_row("other::read", "Read answers from a file", "", "|read|"),
    function_row("other::fit", "Fit a model", "", "|fit|"),
    function_row("other::sim", "Simulate responses", "", "|sim|")
  )
  functions$cited <- c("Horn Revelle", "Kaiser", NA, NA, NA, "Rasch", NA)
  kb_fill(con, packages, functions)
  expect_equal(kb_search("Horn's method", con = con)$id, c("other::horn", "two::simulated"))
  expect_equal(kb_search("Horn's number of factors", con = con)$id[1], "two::simulated")
})
