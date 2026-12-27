right <- "average <- function(x) sum(x[!is.na(x)]) / sum(!is.na(x))"
wrong <- "average <- function(x) sum(x, na.rm = TRUE) / (length(x) - 1)"
compare <- list("test-average-1.R" = c(
  'test_that("average agrees with mean", {',
  "  expect_equal(average(c(1, 2, 6)), base::mean(c(1, 2, 6)))", "})"
))
evidence_for <- function(code, checks = compare, kind = "match", env = parent.frame()) {
  toy <- local_toy_package(code, checks, env)
  toy$plan$checks[[1]]$kind <- kind
  label_evidence(toy$plan, run_checks(toy$path, full = FALSE))
}
test_that("agreeing with an existing function is labelled matched", {
  expect_equal(evidence_for(right), c(average = "matched"))
})
test_that("nothing to confirm the numbers is labelled unverified", {
  expect_equal(evidence_for(right, list(), kind = "none"), c(average = "unverified"))
})
test_that("code that cannot be loaded is reported, and proves nothing", {
  toy <- local_toy_package("average <- stop('broken at load')", compare)
  results <- run_checks(toy$path, full = FALSE)
  expect_match(results$errors, "broken at load", all = FALSE)
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
})
test_that("generated code cannot see the user's keys", {
  withr::local_envvar(OPENAI_API_KEY = "secret-1", GITHUB_TOKEN = "secret-2")
  seen <- run_child(function() Sys.getenv(c("OPENAI_API_KEY", "GITHUB_TOKEN")))
  expect_equal(unname(seen), c("", ""))
  expect_equal(Sys.getenv("OPENAI_API_KEY"), "secret-1")
})
test_that("risky code in an example does not run unless it is approved", {
  target <- plain_path(withr::local_tempfile(lines = "keep me"))
  toy <- local_toy_package(right)
  file <- file.path(toy$path, "R", "average.R")
  writeLines(c("#' Average", "#' @param x Scores.", "#' @return One number.",
    "#' @examples", sprintf("#' unlink('%s')", target), "#' @export", right), file)
  expect_error(run_checks(toy$path), "unlink")
  expect_true(file.exists(target))
})
check_reply <- function(code, missing = "average(c(1, NA))") {
  wrap <- function(x) sprintf('test_that("x", { expect_equal(%s, 1) })', x)
  list(
    checks = list(list(number = 1L, code = wrap(code))),
    missing = list(list(fun = "average", code = wrap(missing)))
  )
}
test_that("checks come from the plan alone and are saved per function", {
  toy <- local_toy_package("average <- function(x) SECRET_CODE(x)")
  chat <- fake_chat(list(check_reply("average(base::mean(1))")))
  write_checks(toy$plan, chat, toy$path)
  expect_setequal(
    list.files(file.path(toy$path, "tests", "testthat")),
    c("test-average-1.R", "test-average-missing.R")
  )
  expect_false(any(grepl("SECRET_CODE", chat$log$prompts)))
  expect_false(chat$log$conversation[1] == 1L)
})
test_that("a check that could hide a failure is sent back", {
  plan <- list(
    name = "toypkg", functions = list(list(name = "average", uses = list())),
    checks = list(list(against = "base::mean"))
  )
  problems <- function(..., needs_na = FALSE) {
    check_problems("f.R", paste(c(...), collapse = "\n"), "average", "base::mean", needs_na, plan)
  }
  good <- "test_that('x', { expect_equal(average(1), base::mean(1)) })"
  expect_length(problems(good), 0)
  helper <- "test_that('x', { same <- function(a) expect_equal(average(a), base::mean(a)); same(1) })"
  expect_length(problems(helper), 0)
  expect_match(problems(good, "expect_equal(average(1), 99)"), "outside test_that")
  expect_match(
    problems("test_that('x', { try(expect_equal(average(1), base::mean(1))) })"), "try"
  )
  expect_match(problems(good, "test_that('y', { expect_true(TRUE) })"), "always true")
  expect_match(problems("average <- function(x) base::mean(x)", good), "defines average")
  expect_match(
    problems("test_that('x', { local_mocked_bindings(average = mean); expect_equal(average(1), base::mean(1)) })"),
    "local_mocked_bindings"
  )
  expect_match(problems("test_that('x', { unlink('a'); expect_equal(average(1), base::mean(1)) })"), "unlink")
  titled <- "test_that('NA is dropped', { expect_equal(average(1), base::mean(1)) })"
  expect_match(problems(titled, needs_na = TRUE), "does not use any NA")
  real <- "test_that('x', { expect_equal(average(c(1, NA)), base::mean(1)) })"
  expect_length(problems(real, needs_na = TRUE), 0)
})
test_that("a function that does not exist is an error, even in code that did not run", {
  toy <- local_toy_package(
    "average <- function(x) { if (length(x) > 99) return(fast_mean_nope(x)); sum(x[!is.na(x)]) / sum(!is.na(x)) }",
    compare
  )
  results <- run_checks(toy$path)
  expect_match(results$errors, "fast_mean_nope")
})
test_that("repairs stop after three tries", {
  toy <- local_toy_package(wrong, compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(lapply(1:5, function(i) code_reply(c("#' Average",
    "#' @param x Scores.", "#' @return One number.", "#' @export",
    sprintf("average <- function(x) sum(x, na.rm = TRUE) + %d", i)), "average")))
  results <- repair_package(toy$path, toy$plan, results, chat, full = FALSE)
  expect_length(chat$log$prompts, 3)
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
})
recheck_reply <- function(code, reason = "I added wrongly.") {
  list(files = list(list(
    file = "test-average-1.R", mistake = reason, code = paste(code, collapse = "\n")
  )))
}
mistaken <- list("test-average-1.R" = c(
  'test_that("hand-worked mean", {',
  "  base::mean(1)", "  expect_equal(average(c(1, 2, 6)), 77)", "})"
))
test_that("a check that crashes in its own code is told why, and tried again", {
  crash <- function(line) c(
    'test_that("mean", {', paste0("  ", line),
    "  expect_equal(average(c(1, 2, 6)), base::mean(c(1, 2, 6)))", "})"
  )
  toy <- local_toy_package(right, list("test-average-1.R" = crash("list(1)[, 1]")))
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(
    recheck_reply(crash("stop('second slip')"), "It is a list."),
    recheck_reply(compare[[1]], "That was wrong too.")
  ))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(chat$log$prompts[1], "incorrect number of dimensions")
  expect_match(chat$log$prompts[2], "second slip")
  expect_equal(results$revised$mistake, c("It is a list.", "That was wrong too."))
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
})
test_that("bounds in a reworked check may tighten but not widen", {
  old <- "test_that('x', { expect_lt(abs(average(1) - 1), 0.1); expect_gt(average(1), 0) })"
  expect_false(is_looser(sub("average(1) - 1", "average(1) - 2", old, fixed = TRUE), old))
  expect_false(is_looser(sub("0.1", "0.01", old, fixed = TRUE), old))
  expect_true(is_looser(sub("0.1", "5", old, fixed = TRUE), old))
  expect_true(is_looser(sub(", 0)", ", -9)", old, fixed = TRUE), old))
  yes <- "test_that('x', { expect_true(average(1) < 2) })"
  expect_true(is_looser(sub("2", "9", yes), yes))
  expect_false(is_looser(yes, yes))
})
test_that("nothing is reworked when the checks pass", {
  toy <- local_toy_package(right, compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list())
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_length(chat$log$prompts, 0)
  expect_equal(nrow(results$revised), 0)
})
