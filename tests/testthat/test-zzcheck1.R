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
test_that("recovering known answers is labelled recovered", {
  expect_equal(evidence_for(right, kind = "recover"), c(average = "recovered"))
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
test_that("code that never ends is stopped", {
  withr::local_options(packsmith.timeout = 4)
  toy <- local_toy_package("average <- function(x) repeat {}", compare)
  results <- run_checks(toy$path, full = FALSE)
  expect_match(results$errors, "did not finish", all = FALSE)
})
test_that("settings that name another startup file do not reach a child session", {
  profile <- withr::local_tempfile(lines = "Sys.setenv(PACKSMITH_DEMO = 'loaded')")
  own <- withr::local_tempfile(lines = c(
    "PACKSMITH_OTHER=seen", paste0("R_PROFILE_USER=", plain_path(profile))
  ))
  withr::local_envvar(R_ENVIRON_USER = own)
  expect_equal(run_child(function() Sys.getenv("PACKSMITH_DEMO")), "")
  expect_equal(run_child(function() Sys.getenv("PACKSMITH_OTHER")), "seen")
  error <- tryCatch(run_child(function() stop("a plain error")), error = identity)
  expect_match(child_message(error, "It"), "a plain error")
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
test_that("checks may prepare data with a reused package, but not take its answer", {
  plan <- list(
    name = "toypkg", functions = list(list(name = "average", uses = list("equate::equate", "stats::sd"))),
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
test_that("what nothing can confirm is named beside the label", {
  toy <- local_toy_package(right, compare)
  toy$plan$checks[[2]] <- list(fun = "average", kind = "none", description = "The second column.")
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
  expect_equal(evidence_remarks(toy$plan, label_evidence(toy$plan, results), results$revised), list(average = "not all of it could be checked"))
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
recheck_reply <- function(code, reason = "I added wrongly.") {
  list(files = list(list(
    file = "test-average-1.R", mistake = reason, code = paste(code, collapse = "\n")
  )))
}
mistaken <- list("test-average-1.R" = c(
  'test_that("hand-worked mean", {',
  "  base::mean(1)", "  expect_equal(average(c(1, 2, 6)), 77)", "})"
))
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
test_that("reworking cannot loosen a check until wrong code passes", {
  off <- "average <- function(x) 4.5"
  original <- c('test_that("mean", {', "  base::mean(1)",
                "  expect_equal(average(c(1, 2, 6)), 3)", "})")
  for (looser in list(
    sub("3)", "3, tolerance = 1)", original, fixed = TRUE),
    sub("expect_equal(average(c(1, 2, 6)), 3)", "expect_true(is.numeric(average(1)))",
        original, fixed = TRUE),
    c('test_that("mean", {', "  base::mean(1); near <- 1",
      "  expect_equal(average(c(1, 2, 6)), 3, tolerance = near)", "})")
  )) {
    toy <- local_toy_package(off, list("test-average-1.R" = original))
    results <- run_checks(toy$path, full = FALSE)
    results <- recheck(toy$path, toy$plan, results, fake_chat(list(recheck_reply(looser))),
                       full = FALSE)
    expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
    expect_equal(nrow(results$revised), 0)
  }
})
test_that("a corrected check is shown before and after, and marks the label", {
  toy <- local_toy_package(right, mistaken)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(recheck_reply(sub("77", "3", mistaken[[1]]))))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(results$revised$before, "77")
  expect_match(results$revised$after, "3")
  expect_equal(evidence_remarks(toy$plan, label_evidence(toy$plan, results), results$revised), list(average = "a check was corrected"))
})
