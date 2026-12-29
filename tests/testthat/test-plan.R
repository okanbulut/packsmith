ask <- function(..., request = "Flag careless respondents", con) {
  chat <- fake_chat(list(look_reply("long string", "careless responding"), ...))
  plan <- plan_package(request, chat = chat, con = con)
  list(plan = plan, log = chat$log)
}

with_function <- function(...) {
  reply <- plan_reply()
  reply$functions[[1]] <- replace_fields(reply$functions[[1]], list(...))
  reply
}

test_that("a sound plan is accepted, and the AI saw what the knowledge base found", {
  got <- ask(plan_reply(), con = local_toy_kb())
  expect_s3_class(got$plan, "packsmith_plan")
  expect_equal(got$plan$name, "flagcare")
  expect_equal(got$plan$description, "Flag careless respondents")
  expect_length(got$log$prompts, 2)
  expect_match(got$log$prompts[2], "careless::longstring", fixed = TRUE)
})

test_that("the plan may only demand what a right method reaches", {
  got <- ask(plan_reply(), con = local_toy_kb())
  expect_match(got$log$prompts[2], "in nearly every sample")
})

test_that("a reused function that does not exist is sent back, then refused", {
  con <- local_toy_kb()
  bad <- with_function(uses = list("careless::made_up"))
  got <- ask(bad, plan_reply(), con = con)
  expect_match(got$log$prompts[3], "careless::made_up", fixed = TRUE)
  expect_equal(got$plan$functions[[1]]$uses, list("careless::longstring"))
  expect_error(ask(bad, bad, bad, con = con), "careless::made_up")
})

test_that("the last try, a new conversation, still says what was asked for", {
  con <- local_toy_kb()
  request <- "Flag respondents by their longest run of equal answers"
  empty <- plan_reply(functions = list(), checks = list())
  chat <- fake_chat(list(look_reply("long string"), empty, empty, plan_reply()))
  plan_package(request, chat = chat, con = con)
  expect_length(chat$log$prompts, 4)
  expect_match(chat$log$prompts[4], request, fixed = TRUE)
})

test_that("a comparison with a function that does not exist is refused", {
  bad <- plan_reply(checks = list(list(
    fun = "flag_careless", kind = "match", against = "difR::nope", description = "x"
  )))
  expect_error(ask(bad, bad, bad, con = local_toy_kb()), "difR::nope")
})

test_that("checking a function against something the plan reuses is circular", {
  bad <- plan_reply(checks = list(list(
    fun = "flag_careless", kind = "match", against = "careless::longstring",
    description = "x"
  )))
  expect_error(ask(bad, bad, bad, con = local_toy_kb()), "circular")
})

test_that("every function must say how it treats missing data, and be checked", {
  con <- local_toy_kb()
  silent <- with_function(missing = " ")
  expect_error(ask(silent, silent, silent, con = con), "missing data")
  unchecked <- plan_reply()
  unchecked$checks <- list()
  expect_error(ask(unchecked, unchecked, unchecked, con = con), "no check")
})

test_that("names that are taken or not allowed are refused", {
  con <- local_toy_kb()
  for (name in c("zoo", "ZOO", "stats", "bad_name", "../x")) {
    bad <- plan_reply(name = name)
    expect_error(ask(bad, bad, bad, con = con), "name", info = name)
  }
})

test_that("the name of a package made earlier is refused", {
  local_packsmith_dir()
  made <- file.path(draft_dir(), "flagcare")
  dir.create(made, recursive = TRUE)
  write_marker(made, name = "flagcare", status = "draft")
  expect_error(
    ask(plan_reply(), plan_reply(), plan_reply(), con = local_toy_kb()), "already taken"
  )
})

test_that("installed functions outside the psychometric set may be reused", {
  con <- local_toy_kb()
  fine <- with_function(uses = list("stats::mahalanobis"))
  expect_no_error(ask(fine, con = con))
  bad <- with_function(uses = list("stats::not_there"))
  expect_error(ask(bad, bad, bad, con = con), "stats::not_there")
})

test_that("a vague request gets a question and nothing else", {
  chat <- fake_chat(list(look_reply(question = "Which kind of data do you have?")))
  plan <- plan_package("Analyse my data", chat = chat, con = local_toy_kb())
  expect_equal(plan$question, "Which kind of data do you have?")
  expect_length(plan$functions, 0)
  expect_length(chat$log$prompts, 1)
  expect_output(print(plan), "Which kind of data do you have?", fixed = TRUE)
})

test_that("an empty request is refused before any AI call", {
  chat <- fake_chat(list())
  expect_error(plan_package("  ", chat = chat, con = local_toy_kb()), "Describe")
})

test_that("printing shows what is reused, written, and checked", {
  got <- ask(plan_reply(), con = local_toy_kb())
  text <- paste(capture.output(print(got$plan)), collapse = "\n")
  for (part in c("Reusing:\n  careless::longstring", "Writing:\n  flag_careless()",
                 "Missing data:", "Missing answers end a run.", "Checked by:",
                 "Simulated straightliners are flagged.")) {
    expect_match(text, part, fixed = TRUE)
  }
})

test_that("an existing answer is shown before anything else", {
  got <- ask(plan_reply(existing = "careless::longstring"), con = local_toy_kb())
  lines <- capture.output(print(got$plan))
  expect_match(lines[1], "careless::longstring", fixed = TRUE)
})

test_that("without any AI set up, the message names what to set", {
  withr::local_envvar(OPENAI_API_KEY = NA, ANTHROPIC_API_KEY = NA, GOOGLE_API_KEY = NA)
  withr::local_options(packsmith.chat = NULL)
  expect_error(get_chat(NULL), "OPENAI_API_KEY")
  expect_error(get_chat("anthropic"), "ANTHROPIC_API_KEY")
})

test_that("something that is not a chat is refused", {
  expect_error(get_chat(42), "chat")
})

test_that("a plan carries the help text and licence of the functions it names", {
  got <- ask(
    plan_reply(checks = list(list(
      fun = "flag_careless", kind = "match", against = "psych::alpha",
      description = "x"
    ))),
    con = local_toy_kb()
  )
  expect_match(got$plan$help[["careless::longstring"]], "longest string")
  expect_named(got$plan$help, c("careless::longstring", "psych::alpha"))
  expect_equal(got$plan$packages$license[got$plan$packages$name == "careless"], "GPL-2")
})

test_that("the AI is told how many packages rely on each one", {
  con <- local_kb()
  packages <- rbind(package_row("known"), package_row("obscure"), package_row("friend"))
  packages$depends <- list(character(), character(), "known")
  kb_fill(con, packages, rbind(
    function_row("known::kappa", "Kappa for raters", "", "|kappa|"),
    function_row("obscure::kappa", "Kappa for raters", "", "|kappa|")
  ))
  text <- describe_candidates("kappa raters", con)
  expect_match(text, "known::kappa [MIT, used by 1 package]", fixed = TRUE)
  expect_match(text, "obscure::kappa [MIT, used by no other package]", fixed = TRUE)
})

test_that("the AI is told which packages are already installed", {
  con <- local_kb()
  packages <- rbind(package_row("xml2"), package_row("notInstalledAnywhere"))
  packages$depends <- list(character(), character())
  kb_fill(con, packages, rbind(
    function_row("xml2::read_xml", "Kappa for raters", "", "|read_xml|"),
    function_row("notInstalledAnywhere::kappa", "Kappa for raters", "", "|kappa|")
  ))
  text <- strsplit(describe_candidates("kappa raters", con), "\n- ")[[1]]
  expect_match(grep("xml2::", text, value = TRUE), "installed")
  expect_no_match(grep("notInstalledAnywhere::", text, value = TRUE), ", installed")
})

test_that("the AI is told what a package brings along, and how many call a function", {
  con <- local_graph()
  DBI::dbExecute(con, "UPDATE packages SET needs_r = NULL")
  text <- describe_functions(c("aaa::one", "bbb::two", "ccc::three"), con)
  expect_match(text, "aaa::one [MIT, used by no other package, brings 4 others, needs the program JAGS]", fixed = TRUE)
  expect_match(text, "used by 2 packages, this function by 2, brings 3 others", fixed = TRUE)
  expect_match(text, "ccc::three [MIT, used by 1 package]", fixed = TRUE)
})

test_that("a comparison with a function that rests on the reused one is circular", {
  con <- local_graph()
  DBI::dbExecute(con, "UPDATE packages SET needs_r = NULL")
  problems <- function(uses, against) {
    plan <- plan_reply(
      functions = list(list(name = "flag", purpose = "x", arguments = list(), returns = "x",
                            missing = "none", uses = list(uses))),
      checks = list(list(fun = "flag", kind = "match", against = against, description = "x"))
    )
    plan_problems(plan, con)
  }
  expect_match(problems("bbb::two", "aaa::one"), "aaa::one itself calls bbb::two", fixed = TRUE)
  # Independent functions for the same method are named, but none of the reused package.
  kb_add_functions(con, function_row("bbb::four", "Tetrachoric correlation", "", "|four|"))
  expect_match(problems("bbb::two", "aaa::one"), "such as ccc::three, or", fixed = TRUE)
  expect_match(problems("aaa::one", "bbb::two"), "aaa::one itself calls bbb::two", fixed = TRUE)
  expect_equal(problems("bbb::two", "ccc::three"), character())
  # Reaching it through another function counts as well.
  kb_add(con, "edges", kb_link("bbb::two", "calls", "ccc::three"))
  expect_match(problems("ccc::three", "aaa::one"), "aaa::one itself calls ccc::three", fixed = TRUE)
  # A tool that both use for different methods, such as one that reads a fitted model.
  DBI::dbExecute(con, "DELETE FROM edges WHERE type = 'implements' AND from_id = 'bbb::two'")
  expect_equal(problems("bbb::two", "aaa::one"), character())
})

test_that("a plan says what has to be installed for it", {
  con <- local_graph()
  DBI::dbExecute(con, "UPDATE packages SET needs_r = NULL")
  shown <- function(uses) {
    plan <- structure(plan_reply(functions = list(list(
      name = "flag", purpose = "x", arguments = list(), returns = "x", missing = "none", uses = uses
    ))), class = "packsmith_plan")
    paste(capture.output(print(add_reference(plan, con))), collapse = "\n")
  }
  expect_match(shown(list("aaa::one")), "To install:\n  aaa and 4 packages that it needs", fixed = TRUE)
  expect_match(shown(list("aaa::one")), "JAGS, a separate program that R cannot install", fixed = TRUE)
  text <- shown(list("ccc::three"))
  expect_match(text, "To install:\n  ccc\nWriting:", fixed = TRUE)
  expect_no_match(shown(list("stats::sd")), "To install")
})

# ---- Main results ------------------------------------------------------------

# Two functions for alpha. Only the second also gives an interval.
local_alphas <- function(env = parent.frame()) {
  con <- local_kb(env)
  packages <- rbind(package_row("onealpha"), package_row("twoalpha"))
  packages$depends <- list(character(), character())
  kb_fill(con, packages, rbind(
    function_row("onealpha::alpha", "Cronbach's alpha", "Internal consistency.", "|alpha|"),
    function_row("twoalpha::alpha_boot", "Cronbach's alpha",
                 "With a bootstrap confidence interval.", "|alpha_boot|")
  ))
  con
}

alpha_plan <- function(why = NULL, compare = FALSE, ...) {
  check <- function(kind, against, result) {
    list(fun = "raw_alpha", kind = kind, against = against, results = list(result), description = "x")
  }
  plan_reply(
    name = "alphaci", title = "Coefficient Alpha with a Confidence Interval",
    functions = list(one_function("raw_alpha", results = list(
      list(name = "alpha"), list(name = "confidence interval", not_compared = why)
    ))),
    checks = c(
      list(check("match", "onealpha::alpha", "alpha"), check("recover", NULL, "confidence interval")),
      if (compare) list(check("match", "twoalpha::alpha_boot", "Confidence Interval"))
    ), ...
  )
}

shown_plan <- function(plan) gsub("\\s+", " ", paste(capture.output(print(plan)), collapse = " "))

test_that("every main result is compared with an existing function, if there is one", {
  got <- ask(alpha_plan(), alpha_plan(compare = TRUE), request = "Alpha", con = local_alphas())
  expect_match(got$log$prompts[3], "the confidence interval of raw_alpha()", fixed = TRUE)
  expect_match(got$log$prompts[3], "twoalpha::alpha_boot", fixed = TRUE)
  expect_match(got$log$prompts[3], "With a bootstrap confidence interval.", fixed = TRUE)
  expect_no_match(got$log$prompts[3], "the alpha of raw_alpha()", fixed = TRUE)
  expect_length(got$plan$checks, 3)
  shown <- shown_plan(got$plan)
  expect_match(shown, "raw_alpha(), alpha: compared with onealpha::alpha().", fixed = TRUE)
  expect_no_match(shown, "Not compared")
})

test_that("a result that is not compared needs a reason that names a function", {
  why <- "twoalpha::alpha_boot() resamples items, not persons."
  got <- ask(alpha_plan("There is none."), alpha_plan(why), request = "Alpha", con = local_alphas())
  expect_match(got$log$prompts[3], "twoalpha::alpha_boot", fixed = TRUE)
  expect_length(got$log$prompts, 3)
  expect_match(shown_plan(got$plan), paste(
    "Not compared with an existing function: raw_alpha(), confidence interval:", why
  ), fixed = TRUE)
  # A made-up function is no reason.
  got <- ask(alpha_plan("made::up() differs."), alpha_plan(why), request = "Alpha", con = local_alphas())
  expect_length(got$log$prompts, 3)
  # Without any function that could do it, every reason will do.
  empty <- local_kb()
  kb_fill(empty, cbind(package_row("onealpha"), depends = I(list(character()))),
          function_row("onealpha::alpha", "Cronbach's alpha", "", "|alpha|"))
  expect_length(ask(alpha_plan("There is none."), request = "Alpha", con = empty)$log$prompts, 2)
})

test_that("a missing comparison never stops the build, but the person sees it", {
  got <- ask(alpha_plan(), alpha_plan(), alpha_plan(), request = "Alpha", con = local_alphas())
  expect_equal(got$plan$name, "alphaci")
  expect_match(shown_plan(got$plan), "raw_alpha(), confidence interval: the plan gives no reason", fixed = TRUE)
  # Another problem still does.
  bad <- alpha_plan(existing = "no::such")
  expect_error(ask(bad, bad, bad, request = "Alpha", con = local_alphas()), "no::such")
  # The last plan without other problems is used.
  got <- ask(alpha_plan(), bad, bad, request = "Alpha", con = local_alphas())
  expect_equal(got$plan$name, "alphaci")
})

test_that("a reason is dropped if the result is compared after all", {
  got <- ask(alpha_plan("onealpha::alpha() has none.", compare = TRUE), request = "Alpha", con = local_alphas())
  expect_length(got$log$prompts, 2)
  expect_null(got$plan$functions[[1]]$results[[2]]$not_compared)
})

test_that("a plan names the main results, and a check for each", {
  con <- local_alphas()
  sent_back <- function(change) {
    bad <- change(alpha_plan(compare = TRUE))
    ask(bad, alpha_plan(compare = TRUE), request = "Alpha", con = con)$log$prompts[3]
  }
  expect_match(sent_back(function(plan) {
    plan$functions[[1]]$results <- list()
    plan
  }), "raw_alpha() does not say what its main results are", fixed = TRUE)
  expect_match(sent_back(function(plan) {
    plan$checks <- plan$checks[2:3]
    plan$functions[[1]]$results[[1]]$not_compared <- "onealpha::alpha() differs."
    plan
  }), "No check confirms the alpha of raw_alpha()", fixed = TRUE)
  expect_match(sent_back(function(plan) {
    plan$checks[[1]]$results <- list("alpha", "p-value")
    plan
  }), "'p-value', which is not among the results of raw_alpha()", fixed = TRUE)
})

test_that("results that a weaker model writes in another form do not stop a plan", {
  loose <- alpha_plan(compare = TRUE)
  loose$functions[[1]]$results <- list("alpha", list(name = NULL), list(name = "confidence interval", not_compared = "none"))
  loose$checks[[1]]$results <- "alpha"
  got <- ask(loose, request = "Alpha", con = local_alphas())
  expect_length(got$log$prompts, 2)
  expect_equal(result_names(got$plan$functions[[1]]), c("alpha", "confidence interval"))
  none <- alpha_plan()
  none$functions[[1]]$results <- list(list(name = NULL))
  got <- ask(none, none, none, request = "Alpha", con = local_alphas())
  expect_no_match(shown_plan(got$plan), "Not compared")
})
