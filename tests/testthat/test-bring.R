# A knowledge base where 45 functions match "two parameter logistic model" better
# than the one that the request names.
local_crowded_kb <- function(env = parent.frame()) {
  con <- local_kb(env)
  packages <- rbind(
    package_row("crowd"), package_row("mirt"), package_row("ltm"),
    package_row("zoo", title = "Regular Series", psychometric = 0L)
  )
  packages$depends <- rep(list(character()), 4)
  crowd <- do.call(rbind, lapply(1:45, function(i) {
    function_row(paste0("crowd::fit", i), "Two parameter logistic model",
                 "Fits a two parameter logistic model.", paste0("|fit", i, "|"))
  }))
  kb_fill(con, packages, rbind(
    crowd,
    function_row("mirt::mirt", "Full information item factor analysis", "", "|mirt|"),
    function_row("mirt::fscores", "Compute factor score estimates", "", "|fscores|"),
    function_row("ltm::ltm", "Latent trait model", "", "|ltm|")
  ))
  con
}

plan_with <- function(look, ..., request = "A two parameter logistic model with mirt",
                      con = local_crowded_kb(parent.frame())) {
  chat <- fake_chat(list(look, ...))
  plan <- plan_package(request, chat = chat, con = con)
  list(plan = plan, log = chat$log)
}

using <- function(..., against = NULL, left_out = NULL) {
  reply <- plan_reply(left_out = left_out)
  reply$functions[[1]]$uses <- list(...)
  if (!is.null(against)) {
    reply$checks[[1]]$kind <- "match"
    reply$checks[[1]]$against <- against
  }
  reply
}

phrase <- "two parameter logistic model"
pick_reply <- function(...) list(packages = list(...))

test_that("a package named in the request is offered even if the search ranks it low", {
  got <- plan_with(look_reply(phrase, named = list("mirt")), using("mirt::mirt"))
  expect_match(got$log$prompts[2], "mirt::mirt", fixed = TRUE)
  expect_match(got$log$prompts[2], "fscores", fixed = TRUE)
  expect_match(got$log$prompts[2], "crowd::fit1", fixed = TRUE)
})

test_that("the name of a package may be written in any case", {
  got <- plan_with(look_reply(phrase, named = list("MIRT")), using("mirt::mirt"))
  expect_match(got$log$prompts[2], "mirt::mirt", fixed = TRUE)
})

test_that("a plan that ignores a named package is sent back", {
  got <- plan_with(
    look_reply(phrase, named = list("mirt")), using("crowd::fit1"), using("mirt::mirt")
  )
  expect_match(got$log$prompts[3], "mirt", fixed = TRUE)
  expect_match(got$log$prompts[3], "asked for", fixed = TRUE)
  expect_equal(got$plan$functions[[1]]$uses, list("mirt::mirt"))
})

test_that("comparing with a named package counts as considering it", {
  got <- plan_with(
    look_reply(phrase, named = list("mirt", "ltm")),
    using("mirt::mirt", against = "ltm::ltm")
  )
  expect_length(got$log$prompts, 2)
})

test_that("a named package may be left out for a reason, which is shown", {
  reason <- "It has no function for this."
  got <- plan_with(
    look_reply(phrase, named = list("mirt")),
    using("crowd::fit1", left_out = list(
      list(package = "mirt", reason = reason),
      list(package = "zoo", reason = "Nobody asked.")
    ))
  )
  expect_length(got$log$prompts, 2)
  text <- paste(capture.output(print(got$plan)), collapse = "\n")
  expect_match(text, paste0("Left out:\n  mirt: ", reason), fixed = TRUE)
  expect_no_match(text, "Nobody asked")
})

test_that("a reason must be given, not left blank", {
  got <- plan_with(
    look_reply(phrase, named = list("mirt")),
    using("crowd::fit1", left_out = list(list(package = "mirt", reason = " "))),
    using("mirt::mirt")
  )
  expect_length(got$log$prompts, 3)
})

test_that("a suggested package from outside the psychometric set is read from CRAN once", {
  con <- local_crowded_kb()
  cran <- local_fake_cran()
  look <- look_reply(phrase, suggested = list("zoo"))
  got <- suppressMessages(plan_with(look, using("zoo::fit_rasch"), con = con))
  expect_match(got$log$prompts[2], "zoo::fit_rasch", fixed = TRUE)
  expect_match(got$plan$help[["zoo::fit_rasch"]], "Usage", fixed = TRUE)
  expect_equal(cran$names, "zoo")
  suppressMessages(plan_with(look, using("zoo::fit_rasch"), con = con))
  expect_equal(cran$names, "zoo")
})

test_that("a suggestion does not have to be used, and an unknown one is ignored", {
  got <- plan_with(
    look_reply(phrase, suggested = list("ltm", "notOnCRAN")), using("crowd::fit1")
  )
  expect_match(got$log$prompts[2], "ltm::ltm", fixed = TRUE)
  expect_no_match(got$log$prompts[2], "notOnCRAN")
  expect_length(got$log$prompts, 2)
})

test_that("a named package that does not exist is reported, and planning goes on", {
  expect_message(
    got <- plan_with(look_reply(phrase, named = list("notOnCRAN")), using("crowd::fit1")),
    "notOnCRAN"
  )
  expect_length(got$plan$functions, 1)
})

test_that("a named package that cannot be downloaded does not stop the plan", {
  local_fake_cran(failing = "zoo")
  expect_message(
    got <- plan_with(look_reply(phrase, named = list("zoo")), using("crowd::fit1")),
    "zoo"
  )
  expect_length(got$plan$functions, 1)
})

test_that("a named package that is installed but not on CRAN can be used", {
  got <- plan_with(
    look_reply(phrase, named = list("jsonlite")), using("jsonlite::toJSON")
  )
  expect_match(got$log$prompts[2], "toJSON", fixed = TRUE)
})

test_that("the AI sees which words of the request are names of packages", {
  got <- plan_with(look_reply(phrase, named = list("mirt")), pick_reply(),
                   using("mirt::mirt"), request = "Fit mirt to zoo visitors, by crowds")
  expect_match(got$log$prompts[1], "mirt", fixed = TRUE)
  expect_match(got$log$prompts[1], "zoo (Regular Series)", fixed = TRUE)
  expect_no_match(got$log$prompts[1], "crowd (", fixed = TRUE)
})

test_that("packages read on request stay out of the general search", {
  con <- local_crowded_kb()
  local_fake_cran()
  before <- kb_search("fit rasch model", con = con)$id
  expect_equal(suppressMessages(kb_learn("zoo", con)), "zoo")
  expect_equal(kb_search("fit rasch model", con = con)$id, before)
  expect_true("zoo::fit_rasch" %in% kb_search("fit rasch model", package = "zoo", con = con)$id)
})

test_that("a search can be limited to one package", {
  found <- kb_search("model", package = "ltm", con = local_crowded_kb())
  expect_equal(found$id, "ltm::ltm")
})

test_that("a function given instead of a package still names the package", {
  got <- plan_with(look_reply(phrase, named = list("mirt::mirt")), using("mirt::mirt"))
  expect_match(got$log$prompts[2], "fscores", fixed = TRUE)
})

test_that("a request without any package name can be planned", {
  expect_equal(names_in_request("12 + 5", local_crowded_kb()), "(none)")
})

# ---- Suggestions from the titles of all CRAN packages --------------------------

local_cran_kb <- function(env = parent.frame()) {
  con <- local_crowded_kb(env)
  packages <- rbind(
    package_row("svymade", title = "Analysis of Complex Survey Samples",
                description = "Means and totals with sampling weights.", psychometric = 0L),
    package_row("newsurvey", title = "Complex Survey Samples", psychometric = 0L),
    package_row("surveyIRT", title = "Item Response Theory for Complex Survey Samples"),
    package_row("friend", psychometric = 0L), package_row("fan", psychometric = 0L)
  )
  packages$depends <- list(character(), character(), character(), "svymade", "svymade")
  kb_fill(con, packages, function_row("surveyIRT::fit", "Fit", "", "|fit|"))
  con
}

test_that("packages are found by their title, and the established ones come first", {
  con <- local_cran_kb()
  found <- kb_packages(c("complex survey samples", "sampling weights"), con)
  expect_equal(found$name, c("svymade", "newsurvey"))
  expect_equal(found$users, c(2, 0))
  expect_equal(nrow(kb_packages("nothing like this", con)), 0)
  expect_equal(nrow(kb_packages("12 + 5", con)), 0)
})

test_that("the AI chooses among matching packages, and its choice is read from CRAN", {
  cran <- local_fake_cran()
  got <- suppressMessages(plan_with(
    look_reply("complex survey samples", suggested = list("zoo")), pick_reply("svymade"),
    using("svymade::fit_rasch"), request = "Weighted item means", con = local_cran_kb()
  ))
  expect_match(got$log$prompts[2], "svymade (used by 2 packages): Analysis of Complex Survey Samples",
               fixed = TRUE)
  expect_match(got$log$prompts[2], "newsurvey", fixed = TRUE)
  expect_match(got$log$prompts[3], "svymade::fit_rasch", fixed = TRUE)
  # The choice replaces what was suggested before the AI saw the matches.
  expect_equal(cran$names, "svymade")
})

test_that("choosing none is fine", {
  cran <- local_fake_cran()
  got <- plan_with(
    look_reply("complex survey samples", suggested = list("zoo")), pick_reply(),
    using("mirt::mirt"), request = "Weighted item means", con = local_cran_kb()
  )
  expect_length(got$plan$functions, 1)
  expect_length(cran$names, 0)
})
