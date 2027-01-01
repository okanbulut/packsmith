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
  expect_equal(results$results$failed, 1)
  expect_match(results$results$message, "did not finish")
})

test_that("one slow check does not take the others with it", {
  withr::local_options(packsmith.timeout = 8)
  toy <- local_toy_package(right, list(
    "test-average-1.R" = compare[[1]],
    "test-average-2.R" = c(
      'test_that("slow", {', "  Sys.sleep(30)", "  expect_equal(average(1), 1)", "})"
    )
  ))
  got <- run_checks(toy$path, full = FALSE)
  expect_true(got$ran)
  expect_equal(got$results$which, c("1", "2"))
  expect_equal(got$results$failed, c(0, 1))
  # Told to the author of the check, who can make it faster.
  expect_match(got$results$crash[2], "did not finish within 4 seconds")
})

test_that("generated code cannot see the user's keys", {
  withr::local_envvar(OPENAI_API_KEY = "secret-1", GITHUB_TOKEN = "secret-2")
  seen <- run_child(function() Sys.getenv(c("OPENAI_API_KEY", "GITHUB_TOKEN")))
  expect_equal(unname(seen), c("", ""))
  expect_equal(Sys.getenv("OPENAI_API_KEY"), "secret-1")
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

test_that("risky code in an example does not run unless it is approved", {
  target <- plain_path(withr::local_tempfile(lines = "keep me"))
  toy <- local_toy_package(right)
  file <- file.path(toy$path, "R", "average.R")
  writeLines(c("#' Average", "#' @param x Scores.", "#' @return One number.",
    "#' @examples", sprintf("#' unlink('%s')", target), "#' @export", right), file)
  expect_error(run_checks(toy$path), "unlink")
  expect_true(file.exists(target))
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
  expect_match(chat$log$prompts[1], "in nearly every sample")
  expect_false(chat$log$conversation[1] == 1L)
})

test_that("a check that fails on purpose is sent back", {
  plan <- list(functions = list(list(name = "average")))
  code <- c('test_that("mean", {', "  expect_equal(average(c(1, 2, 6)), 3)", "  %s", "})")
  problems <- function(line) {
    code <- sprintf(paste(code, collapse = "\n"), line)
    check_problems("test-average-1.R", code, "average", NULL, FALSE, plan)
  }
  expect_match(problems('fail("The plan does not say where the estimates are.")'), "always fails")
  expect_match(problems('testthat::fail("Incomplete.")'), "always fails")
  expect_length(problems("expect_gt(average(1:3), 0)"), 0)
})

test_that("a check that skips the comparison or the function is sent back", {
  toy <- local_toy_package(right)
  expect_bad <- function(reply, message) {
    chat <- fake_chat(list(reply, check_reply("average(base::mean(1))")))
    plan <- write_checks(toy$plan, chat, toy$path)
    expect_match(chat$log$prompts[2], message)
    expect_equal(plan$checks, toy$plan$checks)
  }
  expect_bad(check_reply("average(1)"), "base::mean")
  expect_bad(check_reply("base::mean(1)"), "never calls average")
  expect_bad(check_reply("average(base::mean(1))", missing = "average(1)"), "NA")
})

test_that("a check that cannot be written is left out of the evidence", {
  toy <- local_toy_package(right)
  files <- function() list.files(file.path(toy$path, "tests", "testthat"))
  unlink(file.path(toy$path, "tests"), recursive = TRUE)
  bad <- check_reply("average(1)")
  expect_message(
    plan <- write_checks(toy$plan, fake_chat(rep(list(bad), 3)), toy$path),
    "could not be written"
  )
  expect_equal(files(), "test-average-missing.R")
  expect_equal(plan$checks[[1]]$kind, "none")
  expect_equal(plan$checks[[1]]$description, toy$plan$checks[[1]]$description)
  expect_equal(
    label_evidence(plan, run_checks(toy$path, full = FALSE)), c(average = "unverified")
  )

  unlink(file.path(toy$path, "tests"), recursive = TRUE)
  bad <- check_reply("average(base::mean(1))", missing = "average(1)")
  suppressMessages(plan <- write_checks(toy$plan, fake_chat(rep(list(bad), 3)), toy$path))
  expect_equal(files(), "test-average-1.R")
  labels <- label_evidence(plan, run_checks(toy$path, full = FALSE))
  expect_equal(labels, c(average = "matched"))
  expect_equal(
    evidence_remarks(plan, labels, no_revisions(), run_checks(toy$path, full = FALSE)),
    list(average = "not all of it could be checked")
  )

  unlink(file.path(toy$path, "tests"), recursive = TRUE)
  bad <- check_reply("average(1)", missing = "average(1)")
  suppressMessages(plan <- write_checks(toy$plan, fake_chat(rep(list(bad), 3)), toy$path))
  labels <- label_evidence(plan, run_checks(toy$path, full = FALSE))
  expect_equal(labels, c(average = "unverified"))
})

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
  expect_match(
    problems("test_that('x', { trace('plot.xy', quote(1)); expect_equal(average(1), base::mean(1)) })"),
    "values that the function returns"
  )
  invented <- "test_that('x', { stats::no_such(1); expect_equal(average(1), base::mean(1)) })"
  expect_match(problems(invented), "stats::no_such, which does not exist")
  data <- "test_that('x', { x <- datasets::cars$dist; expect_equal(average(x), base::mean(x)) })"
  expect_length(problems(data), 0)
  titled <- "test_that('NA is dropped', { expect_equal(average(1), base::mean(1)) })"
  expect_match(problems(titled, needs_na = TRUE), "does not use any NA")
  real <- "test_that('x', { expect_equal(average(c(1, NA)), base::mean(1)) })"
  expect_length(problems(real, needs_na = TRUE), 0)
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

test_that("what nothing can confirm is named beside the label", {
  toy <- local_toy_package(right, compare)
  toy$plan$checks[[2]] <- list(fun = "average", kind = "none", description = "The second column.")
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
  expect_equal(evidence_remarks(toy$plan, label_evidence(toy$plan, results), results$revised, results), list(average = "not all of it could be checked"))
})

test_that("a function that does not exist is an error, even in code that did not run", {
  toy <- local_toy_package(
    "average <- function(x) { if (length(x) > 99) return(fast_mean_nope(x)); sum(x[!is.na(x)]) / sum(!is.na(x)) }",
    compare
  )
  results <- run_checks(toy$path)
  expect_match(results$errors, "fast_mean_nope")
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

test_that("a check that misreads its reference is told what the reference returned", {
  misread <- list("test-average-1.R" = c(
    'test_that("same mean", {',
    "  base::mean(1)",
    "  reference <- jsonlite::fromJSON('{\"value\": 3}')",
    "  expect_equal(average(c(1, 2, 6)), as.numeric(reference$Value))", "})"
  ))
  toy <- local_toy_package(right, misread)
  toy$plan$functions[[1]]$uses <- list("jsonlite::toJSON")
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(results$results$failed, 1)
  expect_match(results$results$crash, "expected value is empty")
  expect_match(results$results$seen, "jsonlite::fromJSON() returned:", fixed = TRUE)
  expect_match(results$results$seen, "$ value: int 3", fixed = TRUE)

  chat <- fake_chat(list(recheck_reply(sub("Value", "value", misread[[1]], fixed = TRUE))))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(chat$log$prompts, "$ value: int 3", fixed = TRUE)
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
  # What the package itself returned is still not shown.
  wrong <- local_toy_package("average <- function(x) 1234", misread)
  expect_no_match(run_checks(wrong$path, full = FALSE)$results$seen, "1234")
})

test_that("a check that would not notice wrong numbers is found out", {
  size_only <- c(
    'test_that("size", {', "  base::mean(1)", "  result <- average(c(1, 2, 6))",
    "  expect_equal(result$n, 3)", "})"
  )
  toy <- local_toy_package(
    "average <- function(x) list(n = length(x), mean = NA_real_)",
    list("test-average-1.R" = size_only)
  )
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(results$results$failed, 0)
  expect_true(results$results$blind)
  expect_equal(label_evidence(toy$plan, results), c(average = "unverified"))
  expect_equal(problems_as_text(results), "")

  # Its author may mend it, and sees the names of what is returned, not the values.
  better <- append(size_only, "  expect_equal(result$mean, 3)", 4)
  chat <- fake_chat(list(recheck_reply(better)))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(chat$log$prompts, "would also pass if", fixed = TRUE)
  expect_match(chat$log$prompts, "$ mean: numeric", fixed = TRUE)
  expect_no_match(chat$log$prompts, "NA_real_|mean: num NA")
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
})

test_that("a check that looks at the numbers is not suspected", {
  sees <- function(code, check) {
    toy <- local_toy_package(code, list("test-average-1.R" = c(
      'test_that("numbers", {', check, "})"
    )))
    results <- run_checks(toy$path, full = FALSE)$results
    expect_equal(results$failed, 0)
    !results$blind
  }
  # Whole numbers, fractions, a plot with values, and text only.
  expect_true(sees(right, "expect_equal(average(c(1, 2, 6)), base::mean(c(1, 2, 6)))"))
  expect_true(sees(right, "expect_equal(do.call(average, list(c(1, 2))), 1.5)"))
  expect_true(sees(
    "average <- function(x) invisible(list(n = length(x), at = data.frame(y = mean(x))))",
    "expect_equal(average(c(1, 2))$at$y, 1.5)"
  ))
  expect_true(sees("average <- function(x) 'low'", "expect_equal(average(1), 'low')"))
  # An argument that is used by name keeps working.
  expect_true(sees(
    "average <- function(x) stats::setNames(mean(x), deparse(substitute(x)))",
    c("scores <- c(1, 2)", "expect_equal(average(scores), c(scores = 1.5))")
  ))
})

test_that("a number that happens to be whole is still a number", {
  # A p value of exactly 0 looks like a count, but in another call it is a fraction.
  code <- "average <- function(x) list(z = mean(x) + 0.25, n = length(x), p = if (mean(x) > 2) 0 else 0.6)"
  high <- "expect_lt(average(c(5, 6))$p, 0.05)"
  low <- "expect_gt(average(c(1, 2))$p, 0.05)"
  blind <- function(...) {
    toy <- local_toy_package(code, list("test-average-1.R" = c('test_that("p", {', ..., "})")))
    results <- run_checks(toy$path, full = FALSE)$results
    expect_equal(results$failed, 0)
    results$blind
  }
  expect_false(blind(low, high))
  expect_false(blind(high, low))
  expect_true(blind("expect_equal(average(c(5, 6))$n, 2)", low))
})

test_that("a count that was calculated is a result, the size of the data is not", {
  code <- c(
    "average <- function(x) {",
    "  list(n = sum(!is.na(x)), row = seq_along(x), above = sum(x > 5, na.rm = TRUE),",
    "       mean = mean(x, na.rm = TRUE) + 0.3)", "}"
  )
  blind <- function(...) {
    toy <- local_toy_package(code, list("test-average-1.R" = c('test_that("n", {', ..., "})")))
    results <- run_checks(toy$path, full = FALSE)$results
    expect_equal(results$failed, 0)
    results$blind
  }
  expect_false(blind("expect_equal(average(c(1, 2, 9, 9, 9))$above, 3)"))
  expect_true(blind(
    "result <- average(c(1, 2, 9, 9, NA))", "expect_equal(result$n, 4)",
    "expect_equal(result$row, 1:5)"
  ))
  # Looking at the data leaves random numbers as they were.
  expect_true(blind(
    "set.seed(1)", "expect_equal(average(stats::rnorm(5))$n, 5)", "after <- stats::runif(1)",
    "set.seed(1)", "stats::rnorm(5)", "expect_equal(after, stats::runif(1))"
  ))
})

test_that("the author of the code sees what the functions it calls returned", {
  toy <- local_toy_package(
    c("average <- function(x) {", "  warning('No mean found.')",
      "  jsonlite::fromJSON('{\"value\": 3}')$Value", "}"),
    compare
  )
  text <- problems_as_text(run_checks(toy$path, full = FALSE))
  expect_match(text, "No mean found.", fixed = TRUE)
  expect_match(text, "jsonlite::fromJSON() returned:", fixed = TRUE)
  expect_match(text, "$ value: int 3", fixed = TRUE)
})

test_that("a function that stops is not reported as returning nothing", {
  toy <- local_toy_package(right, list("test-average-1.R" = c(
    'test_that("same", {', "  base::mean(1)",
    "  expect_equal(average(1), jsonlite::fromJSON('{'))", "})"
  )))
  seen <- run_checks(toy$path, full = FALSE)$results$seen
  expect_match(seen, "jsonlite::fromJSON() stopped with an error", fixed = TRUE)
  expect_no_match(seen, "NULL")
})

test_that("a check may use known answers if the other function cannot confirm them", {
  toy <- local_toy_package(right)
  code <- function(...) paste(c('test_that("a", {', ..., "})"), collapse = "\n")
  answer <- list(
    checks = list(list(
      number = 1, cannot = "It returns no average.",
      code = code("  # (1 + 2 + 6) / 3 = 3", "  expect_equal(average(c(1, 2, 6)), 3)")
    )),
    missing = list(list(fun = "average", code = code("  expect_equal(average(c(1, NA)), 1)")))
  )
  expect_message(
    plan <- write_checks(toy$plan, fake_chat(list(answer)), toy$path),
    "It returns no average"
  )
  expect_equal(plan$checks[[1]]$kind, "recover")
  expect_null(plan$checks[[1]]$against)
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(label_evidence(plan, results), c(average = "recovered"))
})

test_that("a check that stays blind does not count", {
  size_only <- c('test_that("size", {', "  base::mean(1)", "  expect_length(average(c(1, 2, 6)), 1)", "})")
  toy <- local_toy_package(right, c(compare, list("test-average-2.R" = size_only)))
  toy$plan$checks[[2]] <- toy$plan$checks[[1]]
  nothing <- list(list(files = list()))
  build <- function() suppressMessages(
    finish_build(toy$plan, fake_chat(nothing), fake_chat(list()), toy$path, refuse_risky)
  )
  done <- build()
  expect_equal(done$evidence, c(average = "matched"))
  expect_equal(done$remarks, list(average = "not all of it could be checked"))

  unlink(file.path(toy$path, "tests", "testthat", "test-average-1.R"))
  toy$plan$checks[[1]] <- NULL
  file.rename(
    file.path(toy$path, "tests", "testthat", "test-average-2.R"),
    file.path(toy$path, "tests", "testthat", "test-average-1.R")
  )
  expect_equal(build()$evidence, c(average = "unverified"))
})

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

test_that("a check whose own error shows only after a repair is mended then", {
  local_mocked_bindings(run_package_check = function(path) {
    list(errors = character(), warnings = character())
  })
  check <- function(line) c(
    'test_that("mean", {', "  got <- average(c(1, 2, 6))", line,
    "  expect_equal(got, base::mean(c(1, 2, 6)))", "})"
  )
  build <- function(code, ...) {
    toy <- local_toy_package("average <- function(x) stop('inner trouble')",
                             list("test-average-1.R" = check("  list(1)[, 1]")))
    chat <- fake_chat(list(list(files = list()), ...))
    header <- c("#' Average", "#' @param x Scores.", "#' @return One number.", "#' @export")
    coder <- fake_chat(lapply(code, function(x) code_reply(c(header, x), "average")))
    done <- suppressMessages(finish_build(toy$plan, chat, coder, toy$path, refuse_risky))
    list(done = done, chat = chat, coder = coder)
  }
  mended <- recheck_reply(check(character()), "It is a list.")
  got <- build(right, mended)
  expect_match(got$chat$log$prompts[2], "incorrect number of dimensions")
  expect_equal(got$done$evidence, c(average = "matched"))
  expect_equal(got$done$results$revised$mistake, "It is a list.")
  expect_length(got$coder$log$prompts, 1)

  # Once it works, it may show that the code needs another repair.
  got <- build(c("average <- function(x) 4.5", right), mended)
  expect_equal(got$done$evidence, c(average = "matched"))
  expect_equal(got$done$results$repairs, 2)
})

test_that("an error inside the package is not shown to the author of the checks", {
  toy <- local_toy_package("average <- function(x) stop('inner trouble')", compare)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(list(files = list())))
  recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_no_match(chat$log$prompts, "inner trouble")
  expect_match(problems_as_text(results), "inner trouble")
})

test_that("a small function written in a check belongs to the check, not to the package", {
  loop <- function(inside) list("test-average-1.R" = c(
    'test_that("mean", {',
    sprintf("  got <- vapply(1:2, function(i) %s, 0)", inside),
    "  expect_equal(got, rep(base::mean(1), 2))", "})"
  ))
  toy <- local_toy_package(right, loop("stop('no column item_id')"))
  expect_match(run_checks(toy$path, full = FALSE)$results$crash, "no column item_id")

  # The package's own trouble stays hidden, however the check calls it.
  broken <- "average <- function(x) stop('inner trouble')"
  for (calls in list(loop("average(i)"), list("test-average-1.R" = c(
    'test_that("mean", {',
    "  expect_equal(vapply(1:2, average, 0), rep(base::mean(1), 2))", "})"
  )))) {
    toy <- local_toy_package(broken, calls)
    results <- run_checks(toy$path, full = FALSE)$results
    expect_equal(results$failed, 1)
    expect_equal(results$crash, "")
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

test_that("a corrected check is shown before and after, and marks the label", {
  toy <- local_toy_package(right, mistaken)
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(recheck_reply(sub("77", "3", mistaken[[1]]))))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(results$revised$before, "77")
  expect_match(results$revised$after, "3")
  expect_equal(evidence_remarks(toy$plan, label_evidence(toy$plan, results), results$revised, results), list(average = "a check was corrected"))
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

test_that("a repair may consist of a helper on its own", {
  code <- c(
    "average <- function(x) {", "  middle(x)", "}", "",
    "#' @noRd", "# The middle.", "middle <- function(x) {", "  max(x)", "}", "",
    "#' @noRd", "other <- function(x) x"
  )
  toy <- local_toy_package(code, compare)
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(results$results$failed, 1)
  mended <- c("#' @noRd", "middle <- function(x) {", "  sum(x) / length(x)", "}")
  chat <- fake_chat(list(code_reply(mended, "middle")))
  results <- repair_package(toy$path, toy$plan, results, chat, full = FALSE)
  expect_equal(results$repairs, 1)
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
  now <- read_code(toy$path)
  expect_named(now, "average")
  expect_no_match(now$average, "max(x)", fixed = TRUE)
  expect_match(now$average, "average <- function(x) {\n  middle(x)\n}", fixed = TRUE)
  expect_match(now$average, "other <- function(x) x", fixed = TRUE)
})

# ---- Checks that depend on chance --------------------------------------------

# The mean of 100 random numbers is off by more than 0.05 in six samples of ten.
by_chance <- function(seed, size = 100, off = 0.05) c(
  'test_that("the mean is recovered", {', sprintf("  set.seed(%d)", seed),
  sprintf("  scores <- rnorm(%d)", size), "  base::mean(scores)",
  sprintf("  expect_lt(abs(average(scores)), %s)", off), "})"
)
unlucky <- by_chance(1)

test_that("a check that chance decides counts neither for nor against the code", {
  toy <- local_toy_package(right, list("test-average-1.R" = unlucky))
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(results$results$failed, 1)
  expect_true(results$results$chance)
  labels <- label_evidence(toy$plan, results)
  expect_equal(labels, c(average = "unverified"))
  expect_equal(problems_as_text(results), "")
  expect_equal(evidence_remarks(toy$plan, labels, no_revisions(), results),
               list(average = "a check does not count, because chance decides it"))
})

test_that("wrong code that fails with any random data is still wrong", {
  toy <- local_toy_package("average <- function(x) sum(x) / length(x) + 1",
                           list("test-average-1.R" = by_chance(1, 10000)))
  results <- run_checks(toy$path, full = FALSE)
  expect_false(results$results$chance)
  expect_equal(label_evidence(toy$plan, results), c(average = "failed"))
  expect_match(problems_as_text(results), "the mean is recovered")
})

test_that("code that stops with some data is at fault itself", {
  toy <- local_toy_package("average <- function(x) if (sum(x) / length(x) < 0.05) 0 else stop('No.')",
                           list("test-average-1.R" = by_chance(1)))
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(results$results$failed, 1)
  expect_false(results$results$chance)
})

test_that("only a check with random data is repeated", {
  counted <- withr::local_tempfile()
  runs <- function(line) {
    unlink(counted)
    toy <- local_toy_package(right)
    file <- withr::local_tempfile(pattern = "test-", fileext = ".R")
    writeLines(c('test_that("x", {', line, sprintf("  cat('run\\n', file = '%s', append = TRUE)", plain_path(counted)),
                 "  expect_equal(1, 2)", "})"), file)
    lib <- withr::local_tempdir()
    document_package(toy$path)
    install_package(toy$path, lib)
    expect_false(is_chancy(file, "toypkg", FALSE, lib))
    length(readLines(counted))
  }
  expect_equal(runs("  average(1)"), 1)
  expect_equal(runs("  average(rnorm(1))"), 20)
})

test_that("a check that chance decides may ask with clearer data", {
  toy <- local_toy_package(right, list("test-average-1.R" = unlucky))
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(recheck_reply(by_chance(1, 10000), "Too few scores.")))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(chat$log$prompts, "with other random data")
  expect_equal(label_evidence(toy$plan, results), c(average = "matched"))
  expect_false(results$results$chance)
})

test_that("a lucky seed or a wider limit does not mend a check that chance decides", {
  for (change in list(by_chance(2), by_chance(1, off = 0.5))) {
    toy <- local_toy_package(right, list("test-average-1.R" = unlucky))
    results <- run_checks(toy$path, full = FALSE)
    results <- recheck(toy$path, toy$plan, results, fake_chat(list(recheck_reply(change))), full = FALSE)
    expect_true(results$results$chance)
    expect_equal(label_evidence(toy$plan, results), c(average = "unverified"))
  }
})

test_that("nothing is repaired because of a check that chance decides", {
  local_home()
  toy <- local_toy_package(right, list("test-average-1.R" = unlucky))
  before <- read_code(toy$path)
  done <- suppressMessages(finish_build(
    toy$plan, fake_chat(list(list(files = list()))), fake_chat(list()), toy$path, refuse_risky
  ))
  expect_equal(done$evidence, c(average = "unverified"))
  expect_match(done$remarks$average, "chance decides it")
  expect_equal(read_code(toy$path), before)
})

# ---- Checks that would miss small mistakes -----------------------------------

near_three <- function(expectation) {
  c('test_that("near three", {', "  base::mean(1)", paste0("  ", expectation), "})")
}

weak_for <- function(..., code = right) {
  checks <- lapply(list(...), near_three)
  names(checks) <- sprintf("test-average-%d.R", seq_along(checks))
  toy <- local_toy_package(code, checks, parent.frame())
  toy$plan$checks <- rep(toy$plan$checks, length(checks))
  results <- run_checks(toy$path, full = FALSE)
  labels <- label_evidence(toy$plan, results)
  expect_equal(labels, c(average = "matched"))
  misses_small(toy$path, labels, results)
}

test_that("checks that would miss small mistakes are found out", {
  expect_equal(weak_for("expect_lt(abs(average(c(1, 2, 6)) - 3), 1)"), c(average = ""))
  expect_length(weak_for("expect_equal(average(c(1, 2, 6)), 3)"), 0)
  # One strict check is enough. A limit on one side misses mistakes on the other.
  expect_length(
    weak_for("expect_lt(abs(average(c(1, 2, 6)) - 3), 1)", "expect_equal(average(c(1, 2, 6)), 3)"), 0
  )
  below <- "expect_lt(average(c(1, 2, 6)), 3.1)"
  above <- "expect_gt(average(c(1, 2, 6)), 2.9); expect_lt(average(c(1, 2, 6)), 5)"
  expect_equal(weak_for(below), c(average = ""))
  expect_length(weak_for(below, above), 0)
})

test_that("the results that no check looks at closely are named", {
  code <- c(
    "average <- function(x, level = 0.95) {",
    "  list(table = data.frame(row = seq_along(x), value = x, mean = mean(x), se = sd(x) / 3),",
    "       level = level, n = length(x), none = 0, model = stats::lm(x ~ 1),",
    "       answers = matrix(c(x[2:3], NA, x[1]), 2),",
    "       curves = list(list(high = max(x) + 0.5), list(high = max(x) + 0.7)))", "}"
  )
  own <- "result <- average(c(1, 2, 6.5)); expect_equal(result$table$mean[1], 9.5 / 3)"
  # Not named: what was put in, also in another shape, the size of the data, zeros, and
  # a fitted model.
  expect_equal(weak_for(own, code = code), c(average = "table$se and curves$high"))
  expect_equal(
    weak_for(own, "expect_equal(average(c(1, 2, 6.5))$table$se[1], stats::sd(c(1, 2, 6.5)) / 3)", code = code),
    c(average = "curves$high")
  )
  many <- "average <- function(x) list(a = mean(x), b = x[1] / 3, c = x[1] / 7, d = x[1] / 9, e = x[1] / 11, f = x[1] / 13)"
  expect_equal(weak_for("expect_equal(average(c(1, 2))$a, 1.5)", code = many), c(average = "b, c, d and 2 more"))
})

test_that("nothing is said about checks without numbers to change", {
  expect_length(weak_for("expect_equal(average(1), 'low')", code = "average <- function(x) 'low'"), 0)
  expect_length(weak_for("expect_lt(average(c(-1, 1)), 1); expect_gt(average(c(-1, 1)), -0.5)"), 0)
})

test_that("a missing-data test can notice a small mistake as well", {
  toy <- local_toy_package(right, list(
    "test-average-1.R" = near_three("expect_lt(abs(average(c(1, 2, 6)) - 3), 1)"),
    "test-average-missing.R" = near_three("expect_equal(average(c(1, NA, 5)), 3)")
  ))
  results <- run_checks(toy$path, full = FALSE)
  labels <- label_evidence(toy$plan, results)
  expect_length(misses_small(toy$path, labels, results), 0)
  # A check that does not count cannot make up for another.
  results$results$chance[results$results$which == "missing"] <- TRUE
  expect_equal(misses_small(toy$path, labels, results), c(average = ""))
  # Only a label that confirms something needs this remark, and only as far as time allows.
  expect_length(misses_small(toy$path, c(average = "failed"), results), 0)
  said <- capture_messages(weak <- misses_small(toy$path, labels, results, seconds = 0))
  expect_length(weak, 0)
  expect_match(said, "no time to try this for every result of average()", fixed = TRUE, all = FALSE)
  said <- capture_messages(misses_small(toy$path, labels, results))
  expect_no_match(said, "no time")
})

test_that("the label says when its checks would miss small mistakes", {
  local_home()
  build <- function(code, check) {
    toy <- local_toy_package(code, list("test-average-1.R" = near_three(check)))
    done <- suppressMessages(
      finish_build(toy$plan, fake_chat(list()), fake_chat(list()), toy$path, refuse_risky)
    )
    expect_equal(done$evidence, c(average = "matched"))
    expect_equal(read_marker(toy$path)$remarks$average, done$remarks$average)
    said <- paste(capture_messages(report(toy$plan, done, Sys.time(), toy$path)), collapse = " ")
    list(remark = done$remarks$average, said = gsub("\\s+", " ", said))
  }
  one <- build(right, "expect_lt(abs(average(c(1, 2, 6)) - 3), 1)")
  expect_equal(one$remark, "its checks would miss small mistakes")
  expect_match(one$said, "(its checks would miss small mistakes)", fixed = TRUE)
  # A name may hold a brace.
  two <- build("average <- function(x) list(mean = mean(x), `a{b` = x[1] / 3)", "expect_equal(average(c(1, 2))$mean, 1.5)")
  expect_equal(two$remark, "its checks would miss small mistakes in a{b")
  expect_match(two$said, "small mistakes in a{b)", fixed = TRUE)
})

# ---- What confirms each result -----------------------------------------------

own_work <- "confirmed only by the AI's own calculation or simulation"

test_that("each main result says what confirms it", {
  plan <- two_results()
  tests <- data.frame(
    fun = "describe", which = c("1", "2", "missing"), passed = 1, failed = 0, skipped = 0,
    crash = "", blind = FALSE, chance = FALSE
  )
  confirms <- function(change = identity, plan = two_results()) {
    what_confirms(plan, "describe", list(ran = TRUE, results = change(tests)))
  }
  expect_equal(confirms(), c(mean = "agrees with base::mean()", spread = own_work))
  expect_equal(confirms(plan = two_results(against = "stats::sd"))[["spread"]], "agrees with stats::sd()")
  expect_equal(confirms(function(x) replace_fields(x, list(failed = c(0, 1, 0))))[["spread"]],
               "a check of it did not pass")
  expect_equal(confirms(function(x) x[-2, ])[["spread"]], "nothing confirms it")
  expect_equal(confirms(function(x) replace_fields(x, list(chance = c(FALSE, TRUE, FALSE))))[["spread"]],
               "nothing confirms it")
  # Known answers are named beside the label. They may or may not be about this result.
  known <- function(x) rbind(x[-2, ], replace_fields(x[2, ], list(which = "known-toy_mean-1")))
  expect_equal(confirms(known)[["spread"]], "no other check confirms it")
  # Two comparisons, and a check that is about both results.
  plan$checks[[2]] <- list(fun = "describe", kind = "match", against = "stats::sd", results = list("Mean ", "spread"))
  expect_equal(confirms(plan = plan), c(
    mean = "agrees with base::mean() and stats::sd()", spread = "agrees with stats::sd()"
  ))
  # A plan from an earlier version names no results.
  plan$functions[[1]]$results <- NULL
  expect_length(confirms(plan = plan), 0)
  expect_length(what_confirms(two_results(), "describe", list(ran = FALSE, results = tests)), 0)
})

test_that("the author of the checks says which results the other function does not give", {
  toy <- local_toy_package("average <- function(x) x")
  plan <- two_results()
  plan$checks <- list(replace_fields(plan$checks[[1]], list(results = list("mean", "spread"))))
  plan <- structure(plan, class = "packsmith_plan")
  reply <- describe_checks()
  reply$checks <- list(replace_fields(reply$checks[[1]], list(own = list("Spread", "something else"))))
  chat <- fake_chat(list(reply))
  expect_message(plan <- write_checks(plan, chat, toy$path),
                 "base::mean()` does not give the spread of `describe()", fixed = TRUE)
  expect_match(chat$log$prompts, "1. describe() - match against base::mean(), to confirm: mean; spread.", fixed = TRUE)
  tests <- data.frame(
    fun = "describe", which = c("1", "missing"), passed = 1, failed = 0, skipped = 0,
    crash = "", blind = FALSE, chance = FALSE
  )
  expect_equal(what_confirms(plan, "describe", list(ran = TRUE, results = tests)),
               c(mean = "agrees with base::mean()", spread = own_work))
})

# ---- Another function if the first does not give a result ---------------------

# The plan compares both results of describe() with base::mean(), and the author of the
# checks finds that it does not give the spread.
lost_spread <- function(...) {
  plan <- two_results()
  plan$checks <- list(replace_fields(plan$checks[[1]], list(results = list("mean", "spread"))))
  first <- describe_checks()
  first$checks <- list(replace_fields(first$checks[[1]], list(own = list("spread"))))
  list(plan = structure(plan, class = "packsmith_plan"), replies = list(first, ...))
}

spread_check <- function(against = "stats::sd", result = "spread") list(checks = list(list(
  fun = "describe", results = list(result), against = against,
  description = "The spread is compared with the standard deviation.",
  code = test_code(sprintf("expect_equal(describe(c(1, 2, 7))$spread, %s(c(1, 2, 7)))", against))
)))

local_spread_kb <- function(..., env = parent.frame()) {
  con <- local_kb(env)
  functions <- rbind(
    function_row("base::mean", "Mean and spread of scores", "", "|mean|"),
    function_row("stats::sd", "Spread of scores", "", "|sd|"),
    function_row("utils::head", "First rows of a table", "", "|head|"), ...
  )
  packages <- do.call(rbind, lapply(unique(functions$package), package_row))
  packages$depends <- rep(list(character()), nrow(packages))
  kb_fill(con, packages, functions)
  con
}

describe_package <- function(env = parent.frame()) {
  local_toy_package(sub("(?s).*function\\(x\\)", "describe <- function(x)", describe_code()$functions[[1]]$code, perl = TRUE), env = env)
}

test_that("another existing function is tried if the planned one does not give a result", {
  toy <- describe_package()
  lost <- lost_spread(spread_check())
  chat <- fake_chat(lost$replies)
  said <- testthat::capture_messages(
    plan <- write_checks(lost$plan, chat, toy$path, con = local_spread_kb())
  )
  expect_match(paste(said, collapse = ""), "`stats::sd()` gives the spread of `describe()`", fixed = TRUE)
  again <- chat$log$prompts[2]
  expect_match(again, "the spread of describe()", fixed = TRUE)
  expect_match(again, "stats::sd", fixed = TRUE)
  expect_no_match(again, "- base::mean", fixed = TRUE)
  expect_no_match(again, "the mean of describe()", fixed = TRUE)
  # The same author, who has not seen the code.
  expect_equal(unique(chat$log$conversation), chat$log$conversation[1])

  expect_length(plan$checks, 2)
  expect_equal(plan$checks[[2]]$against, "stats::sd")
  expect_true(file.exists(file.path(toy$path, "tests", "testthat", "test-describe-2.R")))
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(what_confirms(plan, "describe", results),
               c(mean = "agrees with base::mean()", spread = "agrees with stats::sd()"))
  expect_equal(label_evidence(plan, results), c(describe = "matched"))
})

test_that("known answers stay if no other function gives the result", {
  toy <- describe_package()
  write <- function(..., con = local_spread_kb()) {
    lost <- lost_spread(...)
    chat <- fake_chat(lost$replies)
    plan <- suppressMessages(write_checks(lost$plan, chat, toy$path, con = con))
    list(plan = plan, asked = length(chat$log$prompts))
  }
  got <- write(list(checks = list()))
  expect_length(got$plan$checks, 1)
  expect_equal(got$asked, 2)
  # Nothing else to compare with, so there is no question.
  con <- local_kb()
  kb_fill(con, replace_fields(package_row("utils"), list(depends = list(character()))),
          function_row("utils::head", "First rows of a table", "", "|head|"))
  expect_equal(write(con = con)$asked, 1)
  # Only a listed function and a result that needs it. Three unusable answers cost nothing.
  for (wrong in list(spread_check("base::mean"), spread_check("stats::mad"), spread_check(result = "mean"))) {
    got <- write(wrong, wrong, wrong)
    expect_length(got$plan$checks, 1)
    expect_equal(got$asked, 4)
  }
  expect_equal(list.files(file.path(toy$path, "tests", "testthat")),
               c("test-describe-1.R", "test-describe-missing.R"))
})

test_that("a function of a package that is not there is used only with permission", {
  toy <- describe_package()
  row <- function_row("notInstalledAnywhere::spread", "Spread of scores, the spread", "", "|spread|")
  lost <- lost_spread(spread_check("notInstalledAnywhere::spread"))
  chat <- fake_chat(c(lost$replies, list(list(checks = list()))))
  suppressMessages(write_checks(lost$plan, chat, toy$path, con = local_spread_kb(row)))
  expect_no_match(chat$log$prompts[2], "notInstalledAnywhere", fixed = TRUE)

  installed <- character()
  local_mocked_bindings(
    install_from_cran = function(packages) installed <<- packages,
    comes_with = function(packages, ...) 2L
  )
  write <- function(answer) {
    asked <- local_answers(answer)
    plan <- suppressMessages(write_checks(
      lost$plan, fake_chat(lost$replies), toy$path, con = local_spread_kb(row), ask = TRUE
    ))
    expect_match(asked$questions, "notInstalledAnywhere and about 2 others", fixed = TRUE)
    plan
  }
  expect_length(write("no")$checks, 1)
  expect_equal(installed, character())
  # It could not be installed after all.
  expect_length(write("yes")$checks, 1)
  expect_equal(installed, "notInstalledAnywhere")
})

test_that("a package that only the new check needs is named in the description", {
  toy <- describe_package()
  row <- function_row("jsonlite::toJSON", "The spread of scores as text", "", "|toJSON|")
  lost <- lost_spread(spread_check("jsonlite::toJSON"))
  plan <- suppressMessages(
    write_checks(lost$plan, fake_chat(lost$replies), toy$path, con = local_spread_kb(row))
  )
  expect_match(read.dcf(file.path(toy$path, "DESCRIPTION"), "Suggests"), "jsonlite")
  expect_match(help_as_text(plan, planned_comparisons(plan)), "The spread of scores as text")
})

test_that("an added comparison counts only if it compared something", {
  build <- function(code, con = local_spread_kb()) {
    toy <- describe_package()
    again <- spread_check()
    again$checks[[1]]$code <- test_code(code)
    lost <- lost_spread(again)
    nothing <- rep(list(list(files = list())), 3)
    utils::capture.output(done <- suppressMessages({
      plan <- write_checks(lost$plan, fake_chat(lost$replies), toy$path, con = con)
      # Nobody mends the check, and the code is not repaired either.
      finish_build(plan, fake_chat(nothing), fake_chat(rep(list(describe_code()), 3)), toy$path, refuse_risky)
    }))
    list(evidence = done$evidence[["describe"]], spread = done$confirmed$describe$spread,
         remark = unlist(done$remarks), plan = saved_plan(toy$path),
         there = file.exists(file.path(toy$path, "tests", "testthat", "test-describe-2.R")))
  }
  local_mocked_bindings(run_package_check = function(path) list(errors = character(), warnings = character()))
  same <- "expect_equal(describe(c(1, 2, 7))$spread, %s)"
  good <- build(sprintf(same, "stats::sd(c(1, 2, 7))"))
  expect_equal(good$evidence, "matched")
  expect_equal(good$spread, "agrees with stats::sd()")

  # It stops with an error of its own, or chance decides it: known answers stay, as if
  # it had never been added.
  without <- build("", con = NULL)
  for (code in c(
    sprintf(same, "stats::sd(c(1, 2, 7), 1, 2, 3)"),
    "set.seed(3); x <- rnorm(100); y <- rnorm(100)
     expect_lt(abs(describe(x)$spread - stats::sd(y)), 0.1)"
  )) {
    gone <- build(code)
    expect_equal(gone[c("evidence", "spread", "remark")], without[c("evidence", "spread", "remark")])
    expect_equal(gone$evidence, "matched")
    expect_equal(gone$spread, own_work)
    expect_false(gone$there)
    expect_no_match(paste(utils::capture.output(print(gone$plan)), collapse = " "), "nothing can confirm")
  }
  # A different number counts against the package, like any other check.
  wrong <- build(sprintf(same, "stats::sd(c(1, 2, 8))"))
  expect_equal(wrong$evidence, "failed")
  expect_true(wrong$there)
})

test_that("an added comparison stays if the package itself stopped in it", {
  toy <- local_toy_package("average <- function(x) if (any(x > 5)) stop('No.') else sum(x) / length(x)", list(
    "test-average-1.R" = c(
      "test_that('own error', expect_equal(average(1:3), base::mean(1:3, nonsense = stop('Wrong.'), trim = 'a')))",
      "test_that('large scores', expect_equal(average(1:9), base::mean(1:9)))"
    )
  ))
  toy$plan$checks[[1]]$added <- TRUE
  results <- run_checks(toy$path, full = FALSE)
  expect_true(nzchar(results$results$crash))
  expect_false(results$results$disagreed)
  expect_identical(drop_idle(toy$plan, results, toy$path), list(plan = toy$plan, results = results))
})
