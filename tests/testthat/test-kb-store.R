test_that("a new knowledge base has every table", {
  con <- local_kb()
  expect_true(all(
    c("packages", "functions", "methods", "edges", "meta", "search") %in%
      DBI::dbListTables(con)
  ))
})

test_that("adding a package again replaces the older version", {
  con <- local_kb()
  kb_add(con, "packages", package_row("mirt", version = "1.0"))
  kb_add(con, "packages", package_row("mirt", version = "2.0"))
  got <- DBI::dbGetQuery(con, "SELECT version FROM packages WHERE name = 'mirt'")
  expect_equal(got$version, "2.0")
})

test_that("adding a search entry again does not duplicate it", {
  con <- local_kb()
  row <- data.frame(id = "a::b", name = "b", title = "old", body = "")
  kb_add(con, "search", row)
  row$title <- "new"
  kb_add(con, "search", row)
  expect_equal(DBI::dbGetQuery(con, "SELECT title FROM search")$title, "new")
})

test_that("opening a knowledge base that is not there explains what to do", {
  expect_error(kb_open("missing.sqlite"), "No knowledge base found")
  expect_false(file.exists("missing.sqlite"))
})

test_that("the default location follows R's user directory", {
  dir <- local_packsmith_dir()
  expect_true(startsWith(
    normalizePath(kb_path(), mustWork = FALSE),
    normalizePath(dir)
  ))
})
