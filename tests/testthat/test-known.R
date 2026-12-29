# A case small enough for the toy package, in place of the real ones.
toy_case <- function(..., asks = list(mean = list(what = "mean of the scores", answer = 3, within = 0.001))) {
  c(list(
    id = "toy_mean-1", method = "toy_mean", title = "The mean", name = "Three scores",
    given = list(x = "scores"), data = "x <- c(1, 2, 6)", working = "1 + 2 + 6 = 9, and 9 / 3 = 3.",
    asks = asks
  ), list(...))
}

local_toy_cases <- function(..., env = parent.frame()) {
  local_mocked_bindings(known_methods = function() list(toy_mean = list(
    method = "toy_mean", title = "The mean", definition = "The sum divided by the number.",
    keep_in_mind = "Say what happens to missing scores.", cases = list(...)
  )), .env = env)
}

average <- function(body = "sum(x, na.rm = TRUE) / sum(!is.na(x))") sprintf("average <- function(x) %s", body)

# The toy package with one known answer and, if given, its planned check.
known_package <- function(code, lines, case = toy_case(), returns = names(case$asks), checks = list(),
                          env = parent.frame()) {
  checks[["test-known-toy_mean-1.R"]] <- known_test(case, lines, returns)
  toy <- local_toy_package(code, checks, env)
  if (length(checks) == 1) toy$plan$checks <- list(list(fun = "average", kind = "none", description = "x"))
  toy
}

known_label <- function(...) {
  toy <- known_package(..., env = parent.frame())
  label_evidence(toy$plan, run_checks(toy$path, full = FALSE))[["average"]]
}

agrees <- list("test-average-1.R" = c(
  'test_that("average agrees with mean", {', "  expect_equal(average(c(4, 4)), base::mean(c(4, 4)))", "})"
))

test_that("every case that comes with packsmith can be used", {
  methods <- known_methods()
  expect_length(methods, 10)
  expect_true(all(names(methods) %in% read_methods()$name))
  for (method in methods) {
    expect_true(nzchar(method$title) && nzchar(method$definition))
    for (case in method$cases) {
      made <- given_data(case)
      expect_named(made, names(case$given))
      for (quantity in case$asks) {
        expect_type(quantity$answer, "double")
        expect_true(nzchar(quantity$what) && quantity$within > 0)
      }
      code <- known_test(case, paste0("list(", names(case$asks)[1], " = 1)"), names(case$asks)[1])
      expect_no_error(parse(text = code))
      expect_equal(nrow(scan_text(strsplit(code, "\n")[[1]])), 0)
    }
  }
})

test_that("the definitions give no answer away", {
  for (method in known_methods()) {
    text <- paste(c(method$definition, unlist(method$keep_in_mind)), collapse = " ")
    written <- regmatches(text, gregexpr("[0-9]+\\.[0-9]{2,}", text))[[1]]
    for (case in method$cases) for (quantity in case$asks) for (number in written) {
      digits <- nchar(sub("^.*\\.", "", number))
      expect_false(as.numeric(number) %in% abs(round(quantity$answer, digits)),
                   label = paste(method$title, "mentions", number))
    }
  }
})

test_that("right numbers for a known answer are evidence, wrong ones outweigh a check", {
  expect_equal(known_label(average(), "list(mean = average(x))"), "recovered")
  expect_equal(known_label(average(), "list(mean = average(x))", checks = agrees), "matched")
  # The median of two equal scores agrees with their mean, so only the case finds this out.
  median <- average("stats::median(x, na.rm = TRUE)")
  toy <- known_package(median, "list(mean = average(x))", checks = agrees)
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(label_evidence(toy$plan, results)[["average"]], "failed")
  expect_match(problems_as_text(results), "mean of the scores should be 3 .*but is 2")
})

test_that("a missing value can be the right answer, and only there", {
  case <- toy_case(asks = list(mean = list(what = "means", answer = c(3, NA), within = 0.001)))
  expect_equal(known_label(average(), "list(mean = c(average(x), average(NA_real_)))", case), "recovered")
  expect_equal(known_label(average(), "list(mean = c(average(x), average(x)))", case), "failed")
  expect_equal(known_label(average(), "list(mean = c(average(NA_real_), NA))", case), "failed")
})

test_that("a case can ask for a warning too", {
  case <- toy_case(warns = "categor")
  loud <- average("{ warning('A category was merged.'); mean(x) }")
  expect_equal(known_label(loud, "list(mean = average(x))", case), "recovered")
  toy <- known_package(average(), "list(mean = average(x))", case)
  expect_match(problems_as_text(run_checks(toy$path, full = FALSE)), "warning")
})

test_that("code that works out the answer itself is no evidence", {
  toy <- known_package(average(), "average(x)\nlist(mean = sum(x) / 3)")
  results <- run_checks(toy$path, full = FALSE)
  expect_true(all(results$results$blind))
  expect_equal(label_evidence(toy$plan, results)[["average"]], "unverified")
})

test_that("a case counts for every function whose numbers it depends on, and for no other", {
  toy <- known_package(average(), "size(x)\nlist(mean = total(x) / 3 * average(1))")
  extra <- function(name, body) paste(c(
    paste("#'", name), "#' @param x Scores.", "#' @return A number.", "#' @export",
    sprintf("%s <- function(x) %s", name, body)
  ), collapse = "\n")
  write_code(toy$path, list(total = extra("total", "sum(x)"), size = extra("size", "length(x) + 0.5")))
  results <- run_checks(toy$path, full = FALSE)$results
  expect_setequal(results$fun, c("average", "total"))
  expect_true(all(results$which == "known-toy_mean-1" & results$failed == 0 & !results$blind))
})

known_reply <- function(code = "list(mean = average(x))", returns = "mean", ...) {
  list(cases = list(list(number = 1L, returns = as.list(returns), code = code, ...)))
}

test_that("the author of the code for a case sees neither the answer nor the package", {
  local_toy_cases(toy_case())
  toy <- local_toy_package(average())
  toy$plan$methods <- "toy_mean"
  chat <- fake_chat(list(known_reply()))
  quietly(write_known(toy$plan, chat, toy$path))
  seen <- chat$log$prompts
  expect_match(seen, "mean of the scores")
  expect_match(seen, "The sum divided by the number.")
  expect_no_match(seen, "9 / 3|answer = |na.rm")
  code <- readLines(file.path(toy$path, "tests", "testthat", "test-known-toy_mean-1.R"))
  expect_true(any(grepl("list(mean = average(x))", code, fixed = TRUE)))
  expect_equal(label_evidence(toy$plan, run_checks(toy$path, full = FALSE))[["average"]], "recovered")
})

test_that("a case that does not fit is left out, with the reason", {
  local_toy_cases(toy_case())
  toy <- local_toy_package(average())
  toy$plan$methods <- "toy_mean"
  chat <- fake_chat(list(known_reply("", character(), cannot = "It returns no mean.")))
  said <- testthat::capture_messages(write_known(toy$plan, chat, toy$path))
  expect_match(paste(said, collapse = ""), "It returns no mean.")
  expect_length(list.files(file.path(toy$path, "tests", "testthat"), "known"), 0)
})

test_that("a function may give only some of the numbers of a case", {
  case <- toy_case(asks = list(
    mean = list(what = "mean", answer = 3, within = 0.001),
    sum = list(what = "sum", answer = 9, within = 0.001)
  ))
  expect_equal(known_label(average(), "list(mean = average(x))", case, "mean"), "recovered")
  toy <- known_package(average(), "list(mean = average(x))", case)
  results <- run_checks(toy$path, full = FALSE)$results
  expect_match(results$crash, "sum")
})

test_that("unusable code for a case is sent back", {
  toy <- local_toy_package(average())
  problems <- function(code, returns = "mean") {
    paste(known_problems("case 1", code, returns, toy_case(), toy$plan), collapse = " ")
  }
  expect_equal(problems("list(mean = average(x))"), "")
  expect_equal(problems("list(mean = sapply(list(x), average))"), "")
  expect_match(problems("list(mean = "), "not valid R")
  expect_match(problems("list(mean = sum(x) / 3)"), "never calls")
  expect_match(problems("list(mean = average(psych::alpha(x)))"), "psych")
  expect_match(problems("list(mean = tryCatch(average(x), error = function(e) 3))"), "tryCatch")
  expect_match(problems("average <- mean; list(mean = average(x))"), "itself")
  expect_match(problems("unlink('a'); list(mean = average(x))"), "unlink")
  expect_match(problems("list(mean = average(x))", "sum"), "sum")
  expect_match(problems("list(mean = average(x))", character()), "returns")
})

test_that("mistaken code for a case is mended without showing the answer", {
  local_toy_cases(toy_case())
  toy <- known_package(average("list(value = sum(x) / length(x))"), "list(mean = average(x)$mean)")
  toy$plan$methods <- "toy_mean"
  results <- run_checks(toy$path, full = FALSE)
  expect_match(results$results$crash, "mean")
  chat <- fake_chat(list(list(files = list(list(
    file = "test-known-toy_mean-1.R", mistake = "It read an element that is not there.",
    code = "list(mean = average(x)$value)"
  )))))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(chat$log$prompts, "average() returned this", fixed = TRUE)
  expect_no_match(chat$log$prompts, "9 / 3|should be 3|answer <-|0.001")
  expect_equal(results$results$failed, 0)
  expect_equal(results$revised$mistake, "It read an element that is not there.")
  expect_equal(label_evidence(toy$plan, results)[["average"]], "recovered")
})

test_that("a rework of the code for a case must stay usable", {
  local_toy_cases(toy_case())
  toy <- known_package(average("2"), "list(mean = average(x))")
  results <- run_checks(toy$path, full = FALSE)
  chat <- fake_chat(list(list(files = list(list(
    file = "test-known-toy_mean-1.R", mistake = "None.", code = "list(mean = 3)"
  )))))
  results <- recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_equal(nrow(results$revised), 0)
  expect_equal(label_evidence(toy$plan, results)[["average"]], "failed")
})

test_that("methods are found by the AI and by the words of the request", {
  expect_equal(find_methods("Fit a graded response model", NULL), "graded_response_model")
  expect_equal(find_methods("How reliable is my scale?", list("cronbach_alpha", "no_such")), "cronbach_alpha")
  expect_length(find_methods("Fit a latent class model", list()), 0)
  withr::local_options(packsmith.cases = FALSE)
  expect_length(find_methods("Fit a graded response model", list("cronbach_alpha")), 0)
})

test_that("everyone who plans, writes or checks is given the definition", {
  local_home()
  local_toy_cases(toy_case())
  look <- look_reply("mean")
  look$methods <- list("toy_mean")
  chat <- fake_chat(list(look, average_plan(), average_code(), average_checks(), known_reply()))
  said <- testthat::capture_messages(utils::capture.output(make_package("Average scores", chat, ask = FALSE)))
  given <- grepl("The sum divided by the number.", chat$log$prompts, fixed = TRUE)
  expect_equal(given, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  # Only the authors of the plan and the code have to explain them to the user.
  explain <- grepl("argument without a default value", chat$log$prompts, fixed = TRUE)
  expect_equal(explain, c(FALSE, TRUE, TRUE, FALSE, FALSE))
  expect_match(chat$log$prompts[1], "toy_mean")
  expect_match(paste(said, collapse = ""), "right on a test case with a known answer")
  expect_match(my_packages()$evidence, "average: matched (right on a test case with a known answer for mean)", fixed = TRUE)
  expect_equal(unlist(saved_plan(find_made("toypkg"))$methods), "toy_mean")
})

test_that("known answers stay with a package that is changed, and are written anew for what changes", {
  local_home()
  local_toy_cases(toy_case())
  look <- look_reply("mean")
  look$methods <- list("toy_mean")
  file <- "test-known-toy_mean-1.R"
  chat <- fake_chat(list(look, average_plan(), average_code(), average_checks(), known_reply()))
  quietly(make_package("Average scores", chat, ask = FALSE))
  code <- function() readLines(file.path(find_made("toypkg"), "tests", "testthat", file))

  # A new function leaves the case as it is.
  before <- code()
  quietly(change_package("toypkg", "Add the spread", fake_chat(adding_spread()), ask = FALSE))
  expect_equal(code(), before)
  expect_match(my_packages()$evidence[1], "right on a test case")

  # The function changes, so the code for the case is written again.
  again <- average_plan()
  chat <- fake_chat(list(
    look_reply("mean"), change_reply(again$functions, again$checks), average_code("sum(x, na.rm = TRUE) / length(x[!is.na(x)])"),
    average_checks()[c("checks", "missing")], known_reply("m <- average(x)\nlist(mean = m)")
  ))
  chat$log$replies[[4]]$checks[[1]]$number <- 2L
  quietly(change_package("toypkg", "Divide by the length", chat, ask = FALSE))
  expect_true(any(grepl("m <- average(x)", code(), fixed = TRUE)))
})

test_that("a case that takes too long is not a wrong answer", {
  local_toy_cases(toy_case())
  withr::local_options(packsmith.timeout = 8)
  toy <- known_package(average("{ if (length(x) == 3) Sys.sleep(30); mean(x) }"), "list(mean = average(x))", checks = agrees)
  results <- run_checks(toy$path, full = FALSE)
  slow <- results$results[is_known(results$results$which), ]
  expect_equal(slow$failed, 0)
  expect_match(slow$crash, "did not finish within 4 seconds")
  expect_equal(problems_as_text(results), "")
  expect_match(known_remarks(results)[["average"]], "a test case with a known answer took too long")
  # Its author may ask for less work.
  chat <- fake_chat(list(list(files = list())))
  recheck(toy$path, toy$plan, results, chat, full = FALSE)
  expect_match(chat$log$prompts, "did not finish within 4 seconds")
})

test_that("the author of the code for a case is told what the package objected to", {
  local_toy_cases(toy_case())
  picky <- average("{ if (length(x) == 3) stop('three is not allowed'); mean(x) }")
  toy <- known_package(picky, "list(mean = average(x))")
  chat <- fake_chat(list(list(files = list())))
  recheck(toy$path, toy$plan, run_checks(toy$path, full = FALSE), chat, full = FALSE)
  expect_match(chat$log$prompts, "three is not allowed")
})

test_that("a quantity that the package never returned can be left out, but not a wrong one", {
  case <- toy_case(asks = list(
    mean = list(what = "mean", answer = 3, within = 0.001),
    sum = list(what = "sum", answer = 9, within = 0.001)
  ))
  local_toy_cases(case)
  less <- list(list(files = list(list(
    file = "test-known-toy_mean-1.R", mistake = "The plan promises no sum.", code = "list(mean = average(x))"
  ))))
  corrected <- function(lines) {
    toy <- known_package(average(), lines, case)
    recheck(toy$path, toy$plan, run_checks(toy$path, full = FALSE), fake_chat(less), full = FALSE)
  }
  results <- corrected("list(mean = average(x), sum = average(x)$sum)")
  expect_equal(results$results$failed, 0)
  expect_equal(results$revised$mistake, "The plan promises no sum.")
  results <- corrected("list(mean = average(x), sum = average(x))")
  expect_equal(results$results$failed, 1)
  expect_equal(nrow(results$revised), 0)
  expect_equal(known_remarks(results)[["average"]], "failed a test case with a known answer")
})

test_that("a right answer counts when a planned check could not be run", {
  toy <- known_package(average(), "list(mean = average(x))", checks = list("test-average-1.R" = c(
    'test_that("average agrees with mean", {', '  skip("not here")', "})"
  )))
  results <- run_checks(toy$path, full = FALSE)
  expect_equal(label_evidence(toy$plan, results)[["average"]], "recovered")
})

test_that("a case that nobody can write code for is left out, and the build goes on", {
  local_toy_cases(toy_case())
  toy <- local_toy_package(average())
  toy$plan$methods <- "toy_mean"
  chat <- fake_chat(rep(list(known_reply("list(mean = sum(x) / 3)")), 3))
  said <- testthat::capture_messages(write_known(toy$plan, chat, toy$path))
  expect_match(paste(said, collapse = ""), "No usable code could be written")
  expect_match(chat$log$prompts[2], "never calls a function of the package")
  expect_length(list.files(file.path(toy$path, "tests", "testthat"), "known"), 0)
})

test_that("the package's own functions may be called with its name in front", {
  local_toy_cases(toy_case())
  toy <- local_toy_package(average())
  toy$plan$methods <- "toy_mean"
  chat <- fake_chat(list(known_reply("list(mean = toypkg::average(x))")))
  quietly(write_known(toy$plan, chat, toy$path))
  expect_length(chat$log$prompts, 1)
  results <- run_checks(toy$path, full = FALSE)$results
  expect_equal(results$fun, "average")
  expect_equal(results$passed, 1)
  expect_false(results$blind)
})

test_that("a repair that breaks a known answer is undone", {
  wanted <- list("test-average-1.R" = c(
    'test_that("mistaken", {', "  base::mean(1)", "  expect_equal(average(c(4, 4)), 77)", "})"
  ))
  toy <- known_package(average(), "list(mean = average(x))", checks = wanted)
  before <- read_code(toy$path)
  results <- run_checks(toy$path, full = FALSE)
  bent <- function(i) code_reply(c("#' Average", "#' @param x Scores.", "#' @return One number.",
    "#' @export", average(paste("76 +", i))), "average")

  # The bent code satisfies the check, so there are as many problems as before.
  chat <- fake_chat(list(bent(1), list(functions = list())))
  expect_message(
    repaired <- repair_package(toy$path, toy$plan, results, chat, full = FALSE), "undone"
  )
  expect_equal(read_code(toy$path), before)
  expect_match(chat$log$prompts[2], "undone.*mean of the scores should be 3.*but is 77")
  expect_equal(label_evidence(toy$plan, repaired)[["average"]], "failed")
  expect_equal(known_remarks(repaired)[["average"]], "right on a test case with a known answer")

  chat <- fake_chat(list(bent(1), bent(2), bent(3)))
  repaired <- suppressMessages(repair_package(toy$path, toy$plan, results, chat, full = FALSE))
  expect_length(chat$log$prompts, 3)
  expect_equal(repaired$repairs, 3)
  expect_equal(read_code(toy$path), before)
})

test_that("a repair may still change a known answer that was wrong", {
  toy <- known_package(average("2"), "list(mean = average(x))")
  results <- run_checks(toy$path, full = FALSE)
  reply <- function(body) code_reply(c("#' Average", "#' @param x Scores.", "#' @return One number.",
    "#' @export", average(body)), "average")
  chat <- fake_chat(list(reply("5"), reply("sum(x) / length(x)")))
  repaired <- repair_package(toy$path, toy$plan, results, chat, full = FALSE)
  expect_equal(label_evidence(toy$plan, repaired)[["average"]], "recovered")
  expect_equal(repaired$repairs, 2)
})

test_that("a right known answer makes up for a check that would miss small mistakes", {
  coarse <- list("test-average-1.R" = c(
    'test_that("near four", {', "  base::mean(1)", "  expect_lt(abs(average(c(4, 4)) - 4), 1)", "})"
  ))
  toy <- known_package(average(), "list(mean = average(x))", checks = coarse)
  results <- run_checks(toy$path, full = FALSE)
  expect_length(misses_small(toy$path, label_evidence(toy$plan, results), results), 0)
})

test_that("the remark says what the known answers are about", {
  asks <- function(names) lapply(stats::setNames(nm = names), function(n) list(what = n, answer = 3, within = 0.001))
  remark <- function(names, lines, returns = names) {
    case <- toy_case(asks = asks(names))
    local_toy_cases(case)
    toy <- known_package(average(), lines, case, returns)
    known_remarks(run_checks(toy$path, full = FALSE), toy$path)[["average"]]
  }
  expect_equal(remark("mean", "list(mean = average(x))"), "right on a test case with a known answer for mean")
  # Only what the package was asked for counts.
  expect_equal(remark(c("mean_score", "sum"), "list(mean_score = average(x))", "mean_score"),
               "right on a test case with a known answer for mean score")
})
