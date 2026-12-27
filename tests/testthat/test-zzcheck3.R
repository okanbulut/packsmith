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
test_that("a wrong result is labelled failed, never matched", {
  expect_equal(evidence_for(wrong), c(average = "failed"))
})
test_that("skipped or empty checks prove nothing", {
  skipped <- list("test-average-1.R" = c(
    'test_that("later", {', '  skip("not now")',
    "  expect_equal(average(1), 1)", "})"
  ))
  expect_equal(evidence_for(right, skipped), c(average = "unverified"))
  empty <- list("test-average-1.R" = 'test_that("nothing", {})')
  expect_equal(evidence_for(right, empty), c(average = "unverified"))
})
test_that("R's own package check is included", {
  toy <- local_toy_package(right, compare)
  file <- file.path(toy$path, "R", "average.R")
  writeLines(
    sub("#' @export", "#' @examples stop('bad example')\n#' @export", readLines(file)),
    file
  )
  results <- run_checks(toy$path)
  expect_match(results$errors, "bad example", all = FALSE)
})
test_that("saved settings reach generated code without keys and passwords", {
  expect_equal(
    safe_settings(c("R_LIBS=~/R", "SERVICE_API_KEY=x", " db_password = x", "# note",
                      "export MY_TOKEN=x", "AZURE_KEY=x", "PWD=here")),
    c("R_LIBS=~/R", "# note", "PWD=here")
  )
  # The child reads packsmith's filtered copy, never the person's own file.
  own <- withr::local_tempfile(lines = "PACKSMITH_DEMO=seen")
  withr::local_envvar(R_ENVIRON_USER = own)
  env <- child_env()
  expect_false(normalizePath(env[["R_ENVIRON_USER"]]) == normalizePath(own))
  expect_equal(readLines(env[["R_ENVIRON_USER"]]), "PACKSMITH_DEMO=seen")
  expect_equal(run_child(function() Sys.getenv("PACKSMITH_DEMO")), "seen")
  expect_true("R_ENVIRON" %in% names(env))
})
test_that("risky code does not run unless it is approved", {
  touched <- plain_path(withr::local_tempfile())
  code <- sprintf(
    "file.create('%s'); unlink('nothing')\naverage <- function(x) 1", touched
  )
  toy <- local_toy_package(code, compare)
  expect_error(run_checks(toy$path, full = FALSE), "unlink")
  expect_false(file.exists(touched))
  run_checks(toy$path, approve = function(findings) TRUE, full = FALSE)
  expect_true(file.exists(touched))
})
check_reply <- function(code, missing = "average(c(1, NA))") {
  wrap <- function(x) sprintf('test_that("x", { expect_equal(%s, 1) })', x)
  list(
    checks = list(list(number = 1L, code = wrap(code))),
    missing = list(list(fun = "average", code = wrap(missing)))
  )
}
test_that("a check that skips the comparison or the function is sent back", {
  toy <- local_toy_package(right)
  expect_bad <- function(reply, message) {
    expect_error(
      write_checks(toy$plan, fake_chat(rep(list(reply), 3)), toy$path), message
    )
  }
  expect_bad(check_reply("average(1)"), "base::mean")
  expect_bad(check_reply("base::mean(1)"), "never calls average")
  expect_bad(check_reply("average(base::mean(1))", missing = "average(1)"), "NA")
})
test_that("every planned check must pass for a label", {
  checks <- c(compare, list("test-average-2.R" = c(
    'test_that("known answer", {', "  skip('later')", "})"
  )))
  toy <- local_toy_package(right, checks)
  toy$plan$checks[[2]] <- list(fun = "average", kind = "recover", description = "Known.")
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(label_evidence(toy$plan, results), c(average = "unverified"))
})
test_that("a repair never leaves the package worse than it was", {
  toy <- local_toy_package(right, compare)
  results <- run_checks(toy$path, full = FALSE)
  results$warnings <- "Something cosmetic."
  before <- read_code(toy$path)
  bad <- function(i) code_reply(c("#' Average", "#' @param x Scores.", "#' @return One number.",
    "#' @export", sprintf("average <- function(x) %d", i)), "average")
  repaired <- repair_package(
    toy$path, toy$plan, results, fake_chat(list(bad(11), bad(12), bad(13))), full = FALSE
  )
  expect_equal(read_code(toy$path), before)
  expect_equal(label_evidence(toy$plan, repaired), c(average = "matched"))
  expect_equal(repaired$warnings, "Something cosmetic.")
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
test_that("a mistaken check is reworked without showing what the code returned", {
  toy <- local_toy_package(right, mistaken)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(recheck_reply(sub("77", "3", mistaken[[1]]))))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
  expect_equal(results$revised$file, "test-average-1.R")
  expect_equal(results$revised$mistake, "I added wrongly.")
  expect_match(chat$log$prompts, "77")
  expect_no_match(chat$log$prompts, "actual|Expected `average|sum\\(")
})
test_that("an error inside the package is not shown to the author of the checks", {
  toy <- local_toy_package("average <- function(x) stop('inner trouble')", compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(list(files = list())))
  recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_no_match(chat$log$prompts, "inner trouble")
  expect_match(problems_as_text(results), "inner trouble")
})
test_that("a check that disagreed gets no second chance by crashing", {
  off <- "average <- function(x) 4.5"
  claim <- function(value) c('test_that("mean", {', "  base::mean(1)",
                             sprintf("  expect_equal(average(c(1, 2, 6)), %s)", value), "})")
  toy <- local_toy_package(off, list("test-average-1.R" = claim("3")))
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(recheck_reply(claim("stop('oops')")), recheck_reply(claim("4.5"))))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_length(chat$log$prompts, 1)
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
})
test_that("repairs end when the AI stands by its code", {
  toy <- local_toy_package(wrong, compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(list(functions = list())))
  results <- repair_package(toy$path, toy$plan, results, chat, full = FALSE)
  expect_length(chat$log$prompts, 1)
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
})
