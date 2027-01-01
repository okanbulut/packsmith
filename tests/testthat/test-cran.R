page <- function() {
  read_help_page(test_path("fixtures/toyrasch.html"), "toyrasch")
}

test_that("a help page becomes one row per topic", {
  f <- page()
  expect_equal(f$id, c("toyrasch::fit_rasch", "toyrasch::toy_data"))
  expect_equal(f$title, c("Fit a Rasch model", "Toy data"))
  expect_equal(f$value, c("A numeric vector.", NA))
  expect_match(f$usage[1], "fit_rasch(x, na = ", fixed = TRUE)
  expect_true(is.na(f$usage[2]))
  expect_equal(
    f$url[1],
    "https://cran.r-project.org/web/packages/toyrasch/refman/toyrasch.html#fit_rasch"
  )
})

test_that("the authors that a help page cites are kept", {
  expect_equal(page()$cited, c("Rasch Andersen Wright Panchapakesan", NA))

  names_in <- function(references, details = NA) strsplit(cited_names(details, references), " ")[[1]]
  expect_equal(names_in("Wright, B. D., & Stone, M. H. (1979). Best test design. Rasch Measurement, 82."),
               c("Wright", "Stone"))
  expect_equal(names_in("B.D. Wright and M. Stone (1979) Best test design. Mahwah, NJ: Erlbaum."), c("Wright", "Stone"))
  expect_equal(names_in("van der Flier H, Mellenbergh GJ (1984)."), c("Flier", "Mellenbergh"))
  expect_equal(names_in("Ma\u0159\u00edkov\u00e1, P., Maydeu-Olivares, A. (2020)."), c("Ma\u0159\u00edkov\u00e1", "Maydeu-Olivares"))
  expect_equal(names_in(NA, "As in Kim, Cohen and Park's (1995) work, and (Lord, 1980)."), c("Kim", "Cohen", "Park", "Lord"))
  expect_equal(cited_names("Nothing is cited here.", NA), NA_character_)
})

test_that("arguments keep their names and descriptions", {
  args <- jsonlite::fromJSON(page()$arguments[1])
  expect_equal(args$x, "a matrix of 0/1 responses")
  expect_named(args, c("x", "na"))
})

test_that("only documented names used as calls count as functions", {
  expect_equal(page()$callable, c("|fit_rasch|plot_rasch|", ""))
})

test_that("a page with no topics gives no rows", {
  expect_equal(nrow(read_help_page("<html><body><p>x</p></body></html>", "a")), 0)
})

test_that("CRAN's index is tidied, without duplicates or base packages", {
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(
    cbind(
      Package = c("a", "a", "b"), Version = c("2.0", "1.0", "1.0"),
      Title = "T", Description = "two\n  lines", License = "MIT",
      Depends = c("R (>= 3.5), mirt", NA, NA),
      Imports = c("stats, psych (>= 2.0)", NA, NA), LinkingTo = c("Rcpp (>= 1.0.0), psych", NA, NA),
      SystemRequirements = c("JAGS\n  4.x", NA, NA)
    ),
    rds
  )
  p <- read_cran_packages(rds)
  expect_equal(p$name, c("a", "b"))
  expect_equal(p$version[1], "2.0")
  expect_equal(p$description[1], "two lines")
  expect_equal(p$depends, list(c("mirt", "psych"), character()))
  expect_equal(p$minimum, list(c(NA, ">= 2.0"), character()))
  # Needed only to compile the package.
  expect_equal(p$links, list(c("Rcpp", "psych"), character()))
  expect_equal(p$needs_r, c("3.5", NA))
  expect_equal(p$system, c("JAGS 4.x", NA))
  expect_equal(p$url[1], "https://cran.r-project.org/package=a")
})

test_that("the psychometric set is the task view plus matches minus exclusions", {
  p <- data.frame(
    name = c("careless", "relsys", "mirt", "zoo", "irtlike"),
    title = c("Indices of Careless Responding", "Latent Trait Engines",
              "Multidimensional IRT", "Time Series", "Fits Models"),
    description = c("", "", "", "", "For item response theory.")
  )
  expect_setequal(
    select_psychometric(p, task_view = "mirt", exclude = "relsys"),
    c("careless", "mirt", "irtlike")
  )
})

test_that("a broad phrase counts in the title but not in the description", {
  p <- data.frame(
    name = c("a", "b"),
    title = c("Latent Variable Models", "Gene Expression"),
    description = c("", "Uses latent variable models.")
  )
  expect_equal(select_psychometric(p, character(), character()), "a")
})

test_that("downloads that fail are reported by name and returned as NULL", {
  good <- withr::local_tempfile(lines = "hello")
  urls <- paste0("file://", c(good, "/no/such/file"))
  names(urls) <- c("good", "bad")
  expect_message(got <- fetch_all(urls), "bad")
  expect_equal(readLines(got$good), "hello")
  expect_named(got, c("good", "bad"))
  expect_null(got$bad)
})

test_that("missing help pages are tried again, and too many of them stop the build", {
  chosen <- paste0("p", 1:20)
  tries <- 0
  flaky <- function(always) function(urls, ...) {
    tries <<- tries + 1
    out <- as.list(urls)
    out[names(urls) %in% (if (tries == 1) c("p1", "p2", always) else always)] <- list(NULL)
    out
  }
  local_mocked_bindings(fetch_all = flaky("p9"))
  pages <- fetch_help_pages(chosen)
  expect_length(pages, 19)
  expect_true(all(c("p1", "p2") %in% names(pages)))
  expect_equal(tries, 2)

  tries <- 0
  local_mocked_bindings(fetch_all = flaky(paste0("p", 1:8)))
  expect_error(fetch_help_pages(chosen), "unchanged")
})
