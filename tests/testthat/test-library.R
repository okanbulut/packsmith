# Put a finished draft where make_package() would leave it.
local_draft <- function(evidence = list(average = "matched"), status = "draft",
                        env = parent.frame()) {
  local_packsmith_dir(env)
  con <- kb_create(kb_path())
  packages <- package_row("mirt")
  packages$depends <- list(character())
  kb_fill(con, packages, function_row("mirt::mirt", "Item response model", "", "|mirt|"))
  DBI::dbDisconnect(con)
  toy <- local_toy_package("average <- function(x) mean(x, na.rm = TRUE)", env = env)
  dir.create(draft_dir(), recursive = TRUE)
  file.copy(toy$path, draft_dir(), recursive = TRUE)
  path <- file.path(draft_dir(), "toypkg")
  file.copy(file.path(toy$path, marker_file), file.path(path, marker_file))
  write_marker(path, evidence = evidence, status = status)
  document_package(path)
  # Never touch the real R library from a test.
  lib <- withr::local_tempdir(.local_envir = env)
  withr::local_libpaths(lib, action = "prefix", .local_envir = env)
  withr::defer(if ("toypkg" %in% loadedNamespaces()) unloadNamespace("toypkg"), envir = env)
  list(path = path, lib = lib)
}

test_that("drafts are listed with their evidence", {
  local_draft()
  got <- my_packages()
  expect_named(got, c("name", "title", "status", "evidence", "created", "version"))
  expect_equal(got$name, "toypkg")
  expect_equal(got$status, "draft")
  expect_equal(got$evidence, "average: matched")
})

test_that("with nothing made yet the list is empty", {
  local_packsmith_dir()
  expect_equal(nrow(my_packages()), 0)
})

test_that("a draft can be tried without joining the user's library", {
  draft <- local_draft()
  try_package("toypkg")
  expect_equal(getExportedValue("toypkg", "average")(c(1, NA, 3)), 2)
  expect_false(dir.exists(file.path(draft$lib, "toypkg")))
})

test_that("keeping installs the package and makes it searchable", {
  draft <- local_draft()
  keep_package("toypkg")
  expect_true(dir.exists(file.path(draft$lib, "toypkg")))
  expect_false(dir.exists(draft$path))
  expect_equal(my_packages()$status, "kept")
  con <- kb_open()
  withr::defer(DBI::dbDisconnect(con))
  expect_equal(kb_search("average scores", con = con)$id[1], "toypkg::average")
  expect_true(kb_has("toypkg::average", con))
  source <- DBI::dbGetQuery(con, "SELECT source FROM packages WHERE name = 'toypkg'")
  expect_equal(source$source, "kept")
})

test_that("a package with a failed check is kept only on purpose", {
  draft <- local_draft(evidence = list(average = "failed"))
  expect_error(keep_package("toypkg"), "failed")
  expect_false(dir.exists(file.path(draft$lib, "toypkg")))
  expect_no_error(keep_package("toypkg", force = TRUE))
})

test_that("an installed package of the same name is never overwritten", {
  draft <- local_draft()
  other <- file.path(draft$lib, "toypkg")
  dir.create(other)
  writeLines(c("Package: toypkg", "Version: 9.9"), file.path(other, "DESCRIPTION"))
  expect_error(keep_package("toypkg"), "already installed")
  expect_match(readLines(file.path(other, "DESCRIPTION")), "9.9", all = FALSE)
})

test_that("dropping a draft removes it", {
  draft <- local_draft()
  drop_package("toypkg")
  expect_false(dir.exists(draft$path))
  expect_equal(nrow(my_packages()), 0)
})

test_that("dropping a kept package asks first, then removes every trace", {
  draft <- local_draft()
  keep_package("toypkg")
  expect_error(drop_package("toypkg"), "ask = FALSE")
  local_mocked_bindings(read_answer = function(question, ...) "no")
  drop_package("toypkg")
  expect_true(dir.exists(file.path(draft$lib, "toypkg")))
  drop_package("toypkg", ask = FALSE)
  expect_false(dir.exists(file.path(draft$lib, "toypkg")))
  con <- kb_open()
  withr::defer(DBI::dbDisconnect(con))
  expect_false(kb_has("toypkg::average", con))
  expect_equal(nrow(kb_search("average scores", con = con)), 0)
})

test_that("only packages made here can be dropped", {
  local_packsmith_dir()
  for (name in c("../x", "..", "", "stats", "unknown")) {
    expect_error(drop_package(name), "No package", info = name)
  }
  dir.create(file.path(draft_dir(), "mine"), recursive = TRUE)
  writeLines("keep me", file.path(draft_dir(), "mine", "notes.txt"))
  expect_error(drop_package("mine"), "No package")
  expect_true(file.exists(file.path(draft_dir(), "mine", "notes.txt")))
})

test_that("dropping a kept name leaves someone else's installed package alone", {
  draft <- local_draft()
  keep_package("toypkg")
  other <- file.path(draft$lib, "toypkg")
  unlink(other, recursive = TRUE)
  dir.create(other)
  writeLines(c("Package: toypkg", "Version: 9.9"), file.path(other, "DESCRIPTION"))
  drop_package("toypkg", ask = FALSE)
  expect_true(file.exists(file.path(other, "DESCRIPTION")))
})

test_that("rebuilding the knowledge base can bring kept packages back", {
  local_draft()
  keep_package("toypkg")
  con <- local_kb()
  kb_add_kept(con)
  expect_true(kb_has("toypkg::average", con))
})

test_that("a kept package is recognised however its folder is written", {
  local_draft()
  keep_package("toypkg")
  # R rewrites paths when it lists them, as it does with "~" and on Windows.
  local_mocked_bindings(kept_dir = function() paste0(packsmith_dir("kept"), "/"))
  expect_error(drop_package("toypkg"), "ask = FALSE")
  expect_equal(my_packages()$status, "kept")
})
