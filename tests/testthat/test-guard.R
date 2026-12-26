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

test_that("ways of overwriting or creating files are flagged", {
  risky <- c(
    'utils::remove.packages("x")', 'sapply(x, "unlink")', 'Reduce("unlink", x)',
    'fs::dir_delete(x)', 'file.copy(a, b, overwrite = TRUE)', 'file.create(x)',
    'writeLines(x, "a.txt")', 'writeLines(x, con = f)', 'write.csv(x, "a.csv")',
    'x |> write.csv("a.csv")', 'utils::write.table(x, file = f)', 'saveRDS(x, f)',
    'save(x, file = f)', 'cat("a", file = f)', 'sink(f)', 'dput(x, f)',
    'grDevices::png(f)', 'pdf()', 'ggplot2::ggsave("a.png")', 'dir.create(x)',
    'readRenviron("~/.Renviron")'
  )
  for (code in risky) expect_gt(nrow(scan(code)), 0, label = code)
})

test_that("printing is not mistaken for writing files", {
  fine <- c(
    'cat("a", "b", sep = "")', 'writeLines(x)', 'writeLines(x, sep = "")',
    'write.csv(x)', 'dput(x)', 'x |> writeLines()', 'lapply(x, cat)',
    'grDevices::pdf(NULL)', 'x$save', 'cat <- 1', 'data.frame(file = 1)'
  )
  for (code in fine) expect_equal(nrow(scan(code)), 0, label = code)
})

test_that("code hidden in help comments is found", {
  body <- "f <- function(x) x"
  examples <- scan("#' Title", "#' @examples", "#' f(1)", "#' unlink('data')",
                   "#' @export", body)
  expect_equal(examples$call, "unlink")
  expect_equal(examples$line, 4)
  wrapped <- scan("#' Title", "#' @examples", "#' \\donttest{", "#' unlink('data')",
                  "#' }", body)
  expect_equal(wrapped$call, "unlink")
  for (line in c(
    "#' @eval {unlink('data')}", "#' @evalRd f()", "#' @md", "#' @template x",
    "#' @examplesIf unlink('data')", "#' @includeRmd x.Rmd", "#' @example x.R",
    "#' @useDynLib x", "#' @rawNamespace x", "  #' @eval f()",
    "#' Text with `r unlink('data')`", "#' \\Sexpr{unlink('data')}"
  )) {
    expect_gt(nrow(scan("#' Title", line, body)), 0, label = line)
  }
  expect_gt(nrow(scan("#' Title", "#' @examples", "#' f(1", body)), 0)
})

test_that("ordinary help comments are not flagged", {
  expect_equal(nrow(scan(
    "#' Title with `code` and an @ sign, 50\\% of the time",
    "#' @param x Scores. Mail a@@b.org about unlink().",
    "#' @return A number.", "#' @references Someone (1990).",
    "#' @examples", "#' f(10 \\%\\% 3)", "#' \\dontrun{", "#' f(1)", "#' }",
    "#' @export", "f <- function(x) x", "#' @noRd", "g <- function(x) x"
  )), 0)
})

test_that("a finding shows the code itself", {
  got <- scan("f <- function(x) {", "  unlink(", "    x, recursive = TRUE)", "}")
  expect_match(got$code, "unlink\\(\\s*x, recursive = TRUE\\)")
  expect_match(got$path, "^/|^[A-Z]:")
})
