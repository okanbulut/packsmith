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
  expect_true(startsWith(kb_path(), dir))
})

test_that("a knowledge base from an earlier version is brought up to date when it is opened", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "kb.sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  for (statement in kb_schema) {
    statement <- gsub("cited TEXT, |, cited(?=,)", "", statement, perl = TRUE)
    DBI::dbExecute(con, sub(",\\s*needs_r TEXT, system TEXT", "", statement))
  }
  expect_false("cited" %in% c(DBI::dbListFields(con, "functions"), DBI::dbListFields(con, "search")))
  expect_false("needs_r" %in% DBI::dbListFields(con, "packages"))
  uses <- read_function_use()
  caller <- setdiff(uses$from[uses$to == "psych::alpha"], grep("::", uses$from, value = TRUE))[1]
  packages <- rbind(package_row("psych"), package_row(caller))
  packages$depends <- list("mnormt", "psych")
  row <- function_row("psych::alpha", "Cronbach's alpha", "", "|alpha|")
  kb_add(con, "functions", row)
  kb_add(con, "search", data.frame(id = "psych::alpha", name = "alpha", title = "old", body = ""))
  packages$depends <- NULL
  kb_add(con, "packages", packages)
  wrong <- data.frame(
    from_id = "psych::alpha", type = "implements", to_id = "rasch_model", evidence = "rather long"
  )
  kb_add(con, "edges", wrong)
  DBI::dbExecute(con, "DELETE FROM meta")
  DBI::dbDisconnect(con)

  said <- capture_messages(con <- kb_open(path))
  expect_match(said, "kb_build", all = FALSE)
  links <- DBI::dbGetQuery(con, "SELECT to_id FROM edges WHERE type = 'implements'")$to_id
  expect_equal(links, "cronbach_alpha")
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM edges WHERE type = 'same_if'")$n,
    sum(read_relations()$relation == "same_if")
  )
  expect_equal(DBI::dbGetQuery(con, "SELECT from_id FROM edges WHERE type = 'uses'")$from_id, caller)
  expect_true(all(c("needs_r", "system") %in% DBI::dbListFields(con, "packages")))
  # What was there is found as before, and there is room for the authors that pages cite.
  expect_equal(kb_search("cronbach alpha", con = con)$id, "psych::alpha")
  expect_true("cited" %in% DBI::dbListFields(con, "search"))
  DBI::dbDisconnect(con)
  # Only once.
  expect_silent(con <- kb_open(path))
  DBI::dbDisconnect(con)
})
