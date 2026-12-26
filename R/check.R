# ---- Running generated code --------------------------------------------------

time_limit <- function() getOption("packsmith.timeout", 120)

# The user's keys and passwords are removed before generated code runs.
child_env <- function() {
  secret <- grep(
    "(_API_KEY|_TOKEN|_SECRET|_PASSWORD|_PAT|_ACCESS_KEY)$",
    names(Sys.getenv()), value = TRUE
  )
  c(callr::rcmd_safe_env(), stats::setNames(rep(NA_character_, length(secret)), secret))
}

# Run a function in a separate R process with a time limit. This contains
# accidents. It is not a security sandbox.
run_child <- function(fun, args = list(), libpath = .libPaths(), timeout = time_limit()) {
  callr::r(
    fun, args = args, libpath = libpath, env = child_env(),
    timeout = timeout, spinner = FALSE
  )
}

too_slow <- function(what) {
  sprintf("%s did not finish within %s seconds.", what, time_limit())
}

# The message of an error from a child process, without callr's wrapping.
child_message <- function(e, what) {
  if (inherits(e, "callr_timeout_error")) return(too_slow(what))
  cause <- e
  while (!is.null(cause$parent)) cause <- cause$parent
  paste0(what, " failed: ", conditionMessage(cause))
}

refuse_risky <- function(findings) FALSE

# Every route to running generated code passes through here.
clear_to_run <- function(path, approve) {
  files <- list.files(
    file.path(path, c("R", "tests")), "\\.[Rr]$", recursive = TRUE, full.names = TRUE
  )
  findings <- scan_code(files)
  if (nrow(findings) == 0 || isTRUE(approve(findings))) return(invisible(TRUE))
  abort_with(
    "The code was not run, because it does things that need your approval.",
    sprintf("%s, line %s: %s() %s.", findings$file, findings$line,
            findings$call, findings$reason),
    i = paste("The files are in", path)
  )
}

# ---- Checking a package ------------------------------------------------------

# Warnings about the computer rather than the package.
about_the_computer <- "Setting LC_|setlocale|cannot be honored|qpdf|pdflatex|inconsolata|unable to verify current time"

document_package <- function(path) {
  run_child(function(path) {
    suppressMessages(utils::capture.output(roxygen2::roxygenise(path)))
    NULL
  }, list(path = path))
}

install_package <- function(path, lib) {
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  out <- callr::rcmd(
    "INSTALL", c("--no-test-load", paste0("--library=", lib), path),
    libpath = c(lib, .libPaths()), env = child_env(), timeout = time_limit(),
    fail_on_status = FALSE, spinner = FALSE
  )
  if (out$status != 0) {
    stop(paste(utils::tail(strsplit(out$stderr, "\n")[[1]], 15), collapse = "\n"),
         call. = FALSE)
  }
}

# "test-flag_careless-2.R" is check 2 of the plan, for flag_careless().
# "test-flag_careless-missing.R" is its missing-data test.
check_file <- function(fun, which) sprintf("test-%s-%s.R", fun, which)

no_results <- function() {
  data.frame(
    fun = character(), which = character(), passed = integer(), failed = integer(),
    skipped = integer(), message = character(), crash = character()
  )
}

no_revisions <- function() data.frame(file = character(), mistake = character())

run_check_files <- function(path, name, lib) {
  dir <- file.path(path, "tests", "testthat")
  files <- list.files(dir, "^test-.*\\.R$")
  if (length(files) == 0) return(no_results())
  tests <- run_child(function(dir, name) {
    out <- testthat::test_dir(
      dir, package = name, load_package = "installed", reporter = "silent",
      stop_on_failure = FALSE
    )
    lapply(out, function(test) list(
      file = test$file,
      name = test$test,
      type = vapply(test$results, function(r) class(r)[1], ""),
      message = vapply(test$results, conditionMessage, ""),
      # An error that did not come from inside the package is the check's own.
      own = vapply(test$results, function(r) {
        inherits(r, "expectation_error") && !name %in% r$trace$namespace
      }, NA)
    ))
  }, list(dir = dir, name = name), libpath = c(lib, .libPaths()))

  rows <- lapply(files, function(file) {
    mine <- Filter(function(test) basename(test$file) == file, tests)
    type <- unlist(lapply(mine, `[[`, "type"))
    bad <- c("expectation_failure", "expectation_error")
    messages <- unlist(lapply(mine, function(test) {
      failed <- test$type %in% bad
      if (any(failed)) paste0(test$name, ": ", test$message[failed])
    }))
    crash <- unlist(lapply(mine, function(test) test$message[test$own]))
    part <- regmatches(file, regexec("^test-(.*)-(missing|[0-9]+)\\.R$", file))[[1]]
    data.frame(
      fun = part[2], which = part[3],
      passed = sum(type == "expectation_success"), failed = sum(type %in% bad),
      skipped = sum(type == "expectation_skip"),
      message = paste(messages, collapse = "\n"), crash = paste(crash, collapse = "\n")
    )
  })
  do.call(rbind, rows)
}

run_package_check <- function(path) {
  out <- rcmdcheck::rcmdcheck(
    path, args = c("--no-manual", "--no-tests"), build_args = "--no-manual",
    quiet = TRUE, error_on = "never", timeout = time_limit(),
    env = c(child_env(), "_R_CHECK_FORCE_SUGGESTS_" = "false")
  )
  real <- function(x) x[!grepl(about_the_computer, x)]
  list(
    errors = c(real(out$errors), if (isTRUE(out$timeout)) too_slow("R's package check")),
    warnings = real(out$warnings)
  )
}

# Document, install and check a package. `approve` is asked first about any
# risky code. `full = FALSE` leaves out R's own package check.
run_checks <- function(path, approve = refuse_risky, full = TRUE) {
  clear_to_run(path, approve)
  out <- list(errors = character(), warnings = character(),
              results = no_results(), ran = FALSE, revised = no_revisions())
  attempt <- function(code, what) {
    tryCatch(code, error = function(e) {
      out$errors <<- c(out$errors, child_message(e, what))
      NULL
    })
  }

  lib <- tempfile("checklib")
  on.exit(unlink(lib, recursive = TRUE))
  name <- read.dcf(file.path(path, "DESCRIPTION"), "Package")[[1]]
  attempt(document_package(path), "Loading the package")
  if (length(out$errors)) return(out)
  attempt(install_package(path, lib), "Installing the package")
  if (length(out$errors)) return(out)

  results <- attempt(run_check_files(path, name, lib), "Checking the numbers")
  if (!is.null(results)) {
    out$results <- results
    out$ran <- TRUE
  }
  if (full) {
    check <- attempt(run_package_check(path), "R's package check")
    out$errors <- c(out$errors, check$errors)
    out$warnings <- check$warnings
  }
  out
}

# One label per planned function. Only a check that ran, passed and was not
# skipped counts as evidence, and any failure outweighs everything else.
label_evidence <- function(plan, results) {
  tests <- results$results
  label <- function(fun) {
    mine <- tests[tests$fun %in% fun, ]
    if (!results$ran || any(mine$failed > 0)) return("failed")
    good <- mine$which[mine$passed > 0 & mine$skipped == 0]
    kinds <- vapply(plan$checks, function(check) check$kind, "")
    proven <- kinds[suppressWarnings(as.integer(setdiff(good, "missing")))]
    if ("match" %in% proven) "matched"
    else if ("recover" %in% proven) "recovered"
    else "unverified"
  }
  names <- vapply(plan$functions, function(f) f$name, "")
  vapply(stats::setNames(names, names), label, "")
}

# ---- Writing the checks ------------------------------------------------------

checks_type <- function() {
  code <- ellmer::type_string("testthat code, without code fences.")
  ellmer::type_object(
    checks = ellmer::type_array(ellmer::type_object(
      number = ellmer::type_integer("Number of the check in the list."), code = code
    )),
    missing = ellmer::type_array(ellmer::type_object(
      fun = ellmer::type_string("Name of the function."), code = code
    ))
  )
}

check_problems <- function(file, code, fun, against, needs_na, plan) {
  parsed <- tryCatch(parse(text = code), error = identity)
  if (inherits(parsed, "error")) {
    return(sprintf("%s is not valid R: %s", file, conditionMessage(parsed)))
  }
  problems <- character()
  add <- function(...) problems <<- c(problems, sprintf(...))
  words <- all.names(parsed)
  used <- used_functions(code)
  if (!"test_that" %in% words || !any(grepl("^expect_", words))) {
    add("%s has no test_that() block with an expectation.", file)
  }
  if (!fun %in% words) add("%s never calls %s().", file, fun)
  if (any(grepl("^skip", words))) add("%s skips a test.", file)
  if (!is.null(against) && !against %in% paste0(used$package, "::", used$name)) {
    add("%s does not compare with %s().", file, against)
  }
  if (needs_na && !grepl("\\bNA(_[a-z]+_)?\\b", paste(deparse(parsed), collapse = " "))) {
    add("%s does not use any NA.", file)
  }
  # A reused package may prepare the data, but its answer proves nothing.
  reused <- planned_uses(plan)
  for (package in setdiff(used$package, c(
    base_packages(), "testthat", plan$name,
    split_ids(c(reused, planned_comparisons(plan)))$package
  ))) {
    add("%s uses the package %s, which is not part of the plan.", file, package)
  }
  circular <- intersect(paste0(used$package, "::", used$name), reused)
  for (id in circular[!split_ids(circular)$package %in% base_packages()]) {
    add("%s proves nothing with %s(), because the package itself uses %s().", file, id, id)
  }
  problems
}

# Write the check files in a new conversation that sees the plan, never the code.
write_checks <- function(plan, chat, path) {
  chat <- fresh_chat(chat)
  wanted <- which(vapply(plan$checks, function(check) check$kind != "none", NA))
  functions <- vapply(plan$functions, function(f) f$name, "")
  numbered <- vapply(wanted, function(i) {
    check <- plan$checks[[i]]
    paste0(
      i, ". ", check$fun, "() - ", check$kind,
      if (!is.null(check$against)) paste0(" against ", check$against, "()"),
      ": ", check$description
    )
  }, "")
  ask <- prompt(
    "checks.md", plan = plan_as_text(plan),
    checks = if (length(wanted)) paste(numbered, collapse = "\n") else "(none)",
    help = help_as_text(plan, planned_comparisons(plan))
  )

  code_for <- function(entries, field, value) {
    hit <- Filter(function(x) {
      sub("\\(.*", "", as.character(x[[field]])) == as.character(value)
    }, entries)
    if (length(hit)) strip_fences(hit[[1]]$code)
  }
  wanted_files <- c(
    lapply(wanted, function(i) list(
      file = check_file(plan$checks[[i]]$fun, i), fun = plan$checks[[i]]$fun,
      against = plan$checks[[i]]$against, missing = FALSE, number = i
    )),
    lapply(functions, function(fun) list(
      file = check_file(fun, "missing"), fun = fun, missing = TRUE
    ))
  )
  files <- ask_until_usable(
    chat, ask, checks_type(),
    read = function(reply) {
      code <- lapply(wanted_files, function(want) {
        if (want$missing) code_for(reply$missing, "fun", want$fun)
        else code_for(reply$checks, "number", want$number)
      })
      names(code) <- vapply(wanted_files, function(want) want$file, "")
      code
    },
    problems_in = function(code) {
      unlist(lapply(wanted_files, function(want) {
        if (is.null(code[[want$file]])) return(sprintf("%s is missing.", want$file))
        check_problems(
          want$file, code[[want$file]], want$fun, want$against, want$missing, plan
        )
      }))
    },
    failure = "The AI could not write usable checks for the numbers."
  )

  dir <- file.path(path, "tests", "testthat")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (file in names(files)) {
    writeLines(files[[file]], file.path(dir, file), useBytes = TRUE)
  }
  writeLines(
    c("library(testthat)", sprintf("library(%s)", plan$name), "",
      sprintf("test_check(\"%s\")", plan$name)),
    file.path(path, "tests", "testthat.R")
  )
  invisible(path)
}

# ---- Repairing ---------------------------------------------------------------

recheck_type <- function() {
  text <- ellmer::type_string
  ellmer::type_object(files = ellmer::type_array(ellmer::type_object(
    file = text("Name of the test file."),
    mistake = text("The mistake that was in the test, in one plain sentence."),
    code = text("The complete corrected test code, without code fences.")
  )))
}

count_expectations <- function(code) {
  sum(grepl("^expect_", all.names(parse(text = code))))
}

# A failing check may itself be wrong. Have it reworked once, in a conversation
# that sees neither the code nor what it returned, so that a check can be
# corrected but not bent to fit. Every correction is recorded in `revised`.
recheck <- function(path, plan, results, chat, approve = refuse_risky, full = TRUE) {
  again <- which(results$results$failed > 0)
  for (round in 1:3) {
    if (length(again) == 0) break
    before <- results$revised
    results <- recheck_once(path, plan, results, again, chat, approve, full)
    if (nrow(results$revised) == nrow(before)) break
    # A check that disagreed gets one chance. One that crashed before comparing
    # anything has shown nothing yet, so it may be mended further.
    again <- which(nzchar(results$results$crash))
  }
  results
}

recheck_once <- function(path, plan, results, rows, chat, approve, full) {
  failed <- results$results[rows, ]
  dir <- file.path(path, "tests", "testthat")
  files <- check_file(failed$fun, failed$which)
  code <- vapply(files, function(file) {
    paste(readLines(file.path(dir, file), encoding = "UTF-8"), collapse = "\n")
  }, "")
  crashed <- nzchar(failed$crash)
  reply <- ask_ai(
    fresh_chat(chat),
    prompt(
      "recheck.md", plan = plan_as_text(plan),
      tests = paste0(
        "### ", files, "\n\n", code,
        ifelse(crashed, paste0(
          "\n\nThis test stopped with an error in its own code: ", failed$crash
        ), ""),
        collapse = "\n\n"
      ),
      help = help_as_text(plan, planned_comparisons(plan))
    ),
    recheck_type()
  )

  revised <- no_revisions()
  for (new in reply$files) {
    i <- match(new$file, files)
    if (is.na(i)) next
    corrected <- strip_fences(new$code)
    against <- if (failed$which[i] != "missing") {
      plan$checks[[as.integer(failed$which[i])]]$against
    }
    problems <- check_problems(
      new$file, corrected, failed$fun[i], against, failed$which[i] == "missing", plan
    )
    # Correcting a check must not make it test less.
    if (length(problems) || count_expectations(corrected) < count_expectations(code[i])) next
    writeLines(corrected, file.path(dir, new$file), useBytes = TRUE)
    revised <- rbind(revised, data.frame(file = new$file, mistake = new$mistake))
  }
  if (nrow(revised) == 0) return(results)
  revised <- rbind(results$revised, revised)
  results <- run_checks(path, approve, full)
  results$revised <- revised
  results
}

problems_as_text <- function(results) {
  failed <- results$results[results$results$failed > 0, ]
  clip <- function(x) substr(x, 1, 3000)
  paste(c(
    if (length(results$errors)) paste0("Error: ", clip(results$errors)),
    if (nrow(failed)) paste0("Failed check for ", failed$fun, "():\n", clip(failed$message)),
    if (length(results$warnings)) paste0("Warning: ", clip(results$warnings))
  ), collapse = "\n\n")
}

# Ask for better code until the checks pass, at most `max` times. Only the code
# changes: its author never touches the checks.
repair_package <- function(path, plan, results, chat, max = 3,
                           approve = refuse_risky, full = TRUE) {
  results$repairs <- 0
  revised <- results$revised
  while (results$repairs < max && nzchar(problems_as_text(results))) {
    current <- read_code(path)
    ask <- prompt("repair.md", problems = problems_as_text(results))
    files <- tryCatch(ask_for_code(chat, ask, plan, current, tries = 2), error = identity)
    repairs <- results$repairs + 1
    if (inherits(files, "error")) {
      results$errors <- c(results$errors, conditionMessage(files))
      results$repairs <- repairs
      break
    }
    if (identical(files[names(current)], current)) break
    write_code(path, files)
    write_description(path, plan, imports_of(files))
    results <- run_checks(path, approve, full)
    results$repairs <- repairs
    results$revised <- revised
  }
  results
}
