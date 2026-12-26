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

test_that("a wrong result is labelled failed, never matched", {
  expect_equal(evidence_for(wrong), c(average = "failed"))
})

test_that("recovering known answers is labelled recovered", {
  expect_equal(evidence_for(right, kind = "recover"), c(average = "recovered"))
})

test_that("nothing to confirm the numbers is labelled unverified", {
  expect_equal(evidence_for(right, list(), kind = "none"), c(average = "unverified"))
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

test_that("a missing-data test counts against a function but never for it", {
  missing <- function(expected) {
    list("test-average-missing.R" = c(
      'test_that("missing scores are dropped", {',
      sprintf("  expect_equal(average(c(1, NA, 3)), %s)", expected), "})"
    ))
  }
  expect_equal(evidence_for(right, missing("2")), c(average = "unverified"))
  expect_equal(evidence_for(right, c(compare, missing("99"))), c(average = "failed"))
})

test_that("code that cannot be loaded is reported, and proves nothing", {
  toy <- local_toy_package("average <- stop('broken at load')", compare)
  results <- run_checks(toy$path, full = FALSE)
  expect_match(results$errors, "broken at load", all = FALSE)
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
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

test_that("code that never ends is stopped", {
  withr::local_options(packsmith.timeout = 4)
  toy <- local_toy_package("average <- function(x) repeat {}", compare)
  results <- run_checks(toy$path, full = FALSE)
  expect_match(results$errors, "did not finish", all = FALSE)
})

test_that("generated code cannot see the user's keys", {
  withr::local_envvar(OPENAI_API_KEY = "secret-1", GITHUB_TOKEN = "secret-2")
  seen <- run_child(function() Sys.getenv(c("OPENAI_API_KEY", "GITHUB_TOKEN")))
  expect_equal(unname(seen), c("", ""))
  expect_equal(Sys.getenv("OPENAI_API_KEY"), "secret-1")
})

test_that("risky code does not run unless it is approved", {
  touched <- withr::local_tempfile()
  code <- sprintf(
    "file.create('%s'); unlink('nothing')\naverage <- function(x) 1", touched
  )
  toy <- local_toy_package(code, compare)
  expect_error(run_checks(toy$path, full = FALSE), "unlink")
  expect_false(file.exists(touched))
  run_checks(toy$path, approve = function(findings) TRUE, full = FALSE)
  expect_true(file.exists(touched))
})

test_that("risky code in a check file is caught as well", {
  toy <- local_toy_package(right, list("test-average-1.R" = 'system("ls")'))
  expect_error(run_checks(toy$path, full = FALSE), "system")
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

test_that("checks may prepare data with a reused package, but not take its answer", {
  plan <- list(
    name = "toypkg", functions = list(list(uses = list("equate::equate", "stats::sd"))),
    checks = list(list(against = "SNSequate::lin.eq"))
  )
  problems <- function(call) {
    code <- sprintf(
      "test_that('x', { r <- average(%s); expect_equal(r, SNSequate::lin.eq(1)) })", call
    )
    check_problems("f.R", code, "average", "SNSequate::lin.eq", FALSE, plan)
  }
  expect_length(problems("equate::freqtab(c(1, 2))"), 0)
  expect_length(problems("stats::sd(c(1, 2))"), 0)
  expect_match(problems("equate::equate(1)"), "itself uses equate::equate")
  expect_match(problems("psych::alpha(1)"), "psych, which is not part of the plan")
})

test_that("a repair fixes the code and leaves the checks alone", {
  toy <- local_toy_package(wrong, compare)
  checks <- file.path(toy$path, "tests", "testthat", "test-average-1.R")
  before <- tools::md5sum(checks)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(code_reply(c("#' Average", "#' @param x Scores.",
    "#' @return One number.", "#' @export", right), "average")))
  results <- repair_package(toy$path, toy$plan, results, chat, full = FALSE)
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
  expect_equal(tools::md5sum(checks), before)
  expect_match(chat$log$prompts[1], "average agrees with mean")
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

test_that("reworking a check cannot remove what it tests", {
  for (weaker in list(
    c('test_that("x", {', "  average(1); base::mean(1)", "})"),
    c('test_that("x", {', "  expect_equal(1, 1)", "})")
  )) {
    toy <- local_toy_package(right, mistaken)
    results <- run_checks(toy$path, full = FALSE)
    chat <- fake_chat(list(recheck_reply(weaker)))
    results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
    expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
    expect_equal(nrow(results$revised), 0)
  }
})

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

test_that("an error inside the package is not shown to the author of the checks", {
  toy <- local_toy_package("average <- function(x) stop('inner trouble')", compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(list(files = list())))
  recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_no_match(chat$log$prompts, "inner trouble")
  expect_match(problems_as_text(results), "inner trouble")
})

test_that("nothing is reworked when the checks pass", {
  toy <- local_toy_package(right, compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list())
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_length(chat$log$prompts, 0)
  expect_equal(nrow(results$revised), 0)
})

test_that("repairs end when the AI stands by its code", {
  toy <- local_toy_package(wrong, compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(list(functions = list())))
  results <- repair_package(toy$path, toy$plan, results, chat, full = FALSE)
  expect_length(chat$log$prompts, 1)
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
})
