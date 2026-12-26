scan <- function(...) {
  file <- withr::local_tempfile(fileext = ".R", lines = c(...))
  scan_code(file)
}

test_that("ways of running commands or deleting files are flagged", {
  risky <- c(
    'base::system("ls")', 'do.call("unlink", list(x))', 'lapply(x, unlink)',
    'file.remove(x)', 'system2("ls")', '`system`("ls")', '"system"("ls")',
    'match.fun("system")("ls")', 'Sys.setenv(A = "1")', 'source(x)',
    'eval(parse(text = x))', 'eval(str2lang(x))', 'callr::r(f)',
    'httr2::request(u)', 'download.file(u, f)', 'url(x)',
    'read.csv("https://example.org/x.csv")', 'getExportedValue("base", "system")',
    'install.packages("x")', 'utils:::unlink(x)'
  )
  for (code in risky) expect_gt(nrow(scan(code)), 0, label = code)
})

test_that("words in comments, messages and ordinary names are not flagged", {
  fine <- c(
    '# system("ls") and unlink()', 'stop("the system failed")', 'x <- "system"',
    'data$source', 'url <- 1', 'parse_items(x)', 'mean(x)', 'stats::cov(x)',
    'message("see system.file")', 'eval(quote(x))'
  )
  for (code in fine) expect_equal(nrow(scan(code)), 0, label = code)
})

test_that("a finding says where it is and why it matters", {
  got <- scan("f <- function(x) {", "  unlink(x)", "}")
  expect_equal(got$line, 2)
  expect_equal(got$call, "unlink")
  expect_match(got$reason, "deletes files")
})
