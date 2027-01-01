# ---- Running generated code --------------------------------------------------

time_limit <- function() getOption("packsmith.timeout", 120)

secret_names <- "(KEY|TOKEN|SECRET|PASSWORD|PASSWD|_PWD|CREDENTIALS?|_PAT)"

# Settings that name another startup file are left out as well. That file would
# replace the one callr needs to report errors, and could set keys itself.
startup_files <- "R_(PROFILE|ENVIRON)(_USER)?"

safe_settings <- function(lines) {
  unsafe <- paste0("([A-Za-z0-9_.]*", secret_names, "|", startup_files, ")")
  lines[!grepl(paste0("^\\s*(export\\s+)?", unsafe, "\\s*="), lines, ignore.case = TRUE)]
}

# A copy of one of the person's settings files, without what is unsafe.
filtered_copy <- function(candidates) {
  found <- candidates[!is.na(candidates) & file.exists(candidates)]
  copy <- tempfile("settings")
  writeLines(if (length(found)) safe_settings(readLines(found[1], warn = FALSE)) else
    character(), copy)
  copy
}

# The user's keys and passwords are removed before generated code runs. R would
# read them again from .Renviron, so it is given filtered copies of those files.
child_env <- function() {
  secret <- grep(paste0(secret_names, "$"), names(Sys.getenv()),
                 value = TRUE, ignore.case = TRUE)
  site <- Sys.getenv("R_ENVIRON", file.path(R.home("etc"), "Renviron.site"))
  user <- Sys.getenv("R_ENVIRON_USER", NA)
  c(
    callr::rcmd_safe_env(),
    stats::setNames(rep(NA_character_, length(secret)), secret),
    R_ENVIRON = filtered_copy(site),
    R_ENVIRON_USER = filtered_copy(if (is.na(user)) c(".Renviron", "~/.Renviron") else user)
  )
}

# Run a function in a separate R process with a time limit. This contains
# accidents. It is not a security sandbox. The person's .Rprofile is left out,
# because it can set keys as well.
run_child <- function(fun, args = list(), libpath = .libPaths(), timeout = time_limit()) {
  callr::r(
    fun, args = args, libpath = libpath, env = child_env(),
    timeout = timeout, spinner = FALSE, user_profile = FALSE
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
    sprintf("%s, line %s: %s %s.", findings$file, findings$line,
            findings$code, findings$reason),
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
    user_profile = FALSE,
    fail_on_status = FALSE, spinner = FALSE
  )
  if (out$status != 0) {
    stop(paste(utils::tail(strsplit(out$stderr, "\n")[[1]], 15), collapse = "\n"),
         call. = FALSE)
  }
}

# "test-flag_careless-2.R" is check 2 of the plan, for flag_careless().
# "test-flag_careless-missing.R" is its missing-data test.
# "test-known-rasch_model-1.R" is a case with a known answer, for any functions.
check_file <- function(fun, which) {
  ifelse(is_known(which), sprintf("test-%s.R", which), sprintf("test-%s-%s.R", fun, which))
}

check_parts <- function(files) {
  part <- regmatches(files, regexec("^test-(.*)-(missing|[0-9]+)\\.R$", files))
  out <- data.frame(fun = vapply(part, `[`, "", 2), which = vapply(part, `[`, "", 3))
  known <- startsWith(files, "test-known-")
  out$which[known] <- sub("^test-(.*)\\.R$", "\\1", files[known])
  out$fun[known] <- NA
  out
}

no_results <- function() {
  data.frame(
    fun = character(), which = character(), passed = integer(), failed = integer(),
    skipped = integer(), message = character(), crash = character(),
    disagreed = logical(), stopped = logical(), blind = logical(), chance = logical(),
    seen = character(), reused = character()
  )
}

no_revisions <- function() {
  data.frame(file = character(), mistake = character(), before = character(),
             after = character())
}

# What was returned when a check ran, for whoever has to mend something. The author
# of the check sees what the existing functions in the check returned, and only the
# form of what the package returned. The author of the code sees what the existing
# functions in the code returned.
watch_check <- function(file, path, name, fun, lib) {
  existing <- function(code) {
    used <- used_functions(paste(code, collapse = "\n"))
    used[!used$package %in% c(base_packages(), "testthat", name), ]
  }
  in_check <- existing(readLines(file, encoding = "UTF-8"))
  in_code <- existing(unlist(read_code(path)))
  own <- data.frame(package = rep(name, length(fun)), name = fun, internal = rep(FALSE, length(fun)))
  noted <- tryCatch(run_child(function(file, name, watched, overview) {
    noted <- character()
    form <- function(x, indent = "") {
      size <- if (length(dim(x))) paste(dim(x), collapse = " x ") else length(x)
      text <- paste0(class(x)[1], " (", size, ")")
      if (is.list(x) && length(x) && length(x) <= 40) {
        parts <- if (is.null(names(x))) seq_along(x) else names(x)
        inner <- vapply(unclass(x), form, "", indent = paste0(indent, "  "))
        text <- paste(c(text, paste0(indent, "$ ", parts, ": ", inner)), collapse = "\n")
      }
      text
    }
    stopped <- "(stopped)"
    for (i in seq_len(nrow(watched))) local({
      package <- watched$package[i]
      called <- watched$name[i]
      id <- paste0(package, "::", called)
      note <- function(value) {
        if (id %in% names(noted)) return()
        noted[[id]] <<- if (identical(value, stopped)) {
          paste0(id, "() stopped with an error.")
        } else if (package == name) {
          paste0(called, "() returned this, without its values:\n", form(value))
        } else {
          paste0(id, "() returned:\n", overview(value, 2500))
        }
      }
      space <- asNamespace(package)
      if (is.function(space[[called]])) {
        suppressMessages(trace(
          called, where = space, print = FALSE,
          exit = as.call(list(note, as.call(list(quote(returnValue), stopped))))
        ))
      }
    })
    testthat::test_file(
      file, package = name, load_package = "installed", reporter = "silent",
      stop_on_failure = FALSE
    )
    noted
  }, list(file = file, name = name, watched = unique(rbind(own, in_check, in_code)),
          overview = overview),
  libpath = c(lib, .libPaths()), timeout = time_limit() / 2), error = function(e) character())
  pick <- function(used) {
    paste(noted[names(noted) %in% paste0(used$package, "::", used$name)], collapse = "\n\n")
  }
  list(seen = pick(rbind(own, in_check)), reused = pick(in_code))
}

# Whether a check that passed would also pass with other numbers. It then confirms
# nothing, whatever it compares. Whole numbers that only repeat what was put in are
# left alone if there is anything else to change, because the right number of rows says
# nothing about a calculation. A place that holds a result in any call is not such a
# number, even if it is 0 in another.
is_blind <- function(file, name, fun, lib) {
  tryCatch(
    run_child(try_other_numbers, list(files = file, name = name, fun = fun), c(lib, .libPaths())),
    error = function(e) FALSE
  )
}

# The results of a function that could be 10% too high, or 10% too low, without any of
# these checks noticing. Named by their places, such as "table$se", or "" if the result
# is one number. `finished` says whether there was time for all of them.
unguarded <- function(files, name, fun, lib, seconds) {
  tryCatch(
    run_child(
      try_other_numbers, list(files = files, name = name, fun = fun, small = TRUE, seconds = seconds),
      c(lib, .libPaths())
    ),
    error = function(e) list(places = character(), finished = FALSE)
  )
}

# Runs in a child process: the checks, while a function returns other numbers. All of its
# results are very different at once, or with `small`, one after the other is slightly
# different. What only repeats an argument and parts of a fitted model are then left alone.
try_other_numbers <- function(files, name, fun, small = FALSE, seconds = Inf) {
  started <- Sys.time()
  space <- asNamespace(name)
  original <- space[[fun]]
  changed <- FALSE
  results <- character()
  only <- NULL
  times <- 1
  is_number <- function(x) (is.numeric(x) || (is.logical(x) && all(is.na(x)))) && length(x)
  within <- function(x, at, visit) {
    part <- paste0("$", if (is.null(names(x))) seq_along(x) else names(x))
    if (small) part[grepl("^\\$[0-9]*$", part)] <- ""
    x <- unclass(x)
    lapply(seq_along(x), function(i) visit(x[[i]], paste0(at, part[i])))
  }
  # The numbers that were put in, and how many there are of them.
  put_in <- function(x) {
    own <- if (is.list(x)) unlist(lapply(unclass(x), put_in), recursive = FALSE)
    if (!is.list(x) && !is.atomic(x)) return(NULL)
    size <- if (length(x) > 1) c(length(x), dim(x))
    if (length(dim(x)) == 2) {
      whole <- sum(stats::complete.cases(x))
      size <- c(size, whole, nrow(x) - whole)
    }
    if (is.atomic(x) && length(x) > 1) size <- c(size, sum(is.na(x)), sum(!is.na(x)))
    c(own, if (is.numeric(x)) list(as.vector(x)), as.list(size))
  }
  repeats <- function(x, given) {
    x <- as.vector(x)
    one <- unlist(given[lengths(given) == 1])
    all(x %in% one) || (length(x) > 1 && all(x == seq_along(x))) ||
      any(vapply(given, function(g) length(g) == length(x) && isTRUE(all(g == x)), NA))
  }
  is_model <- function(x, at) small && nzchar(at) && is.object(x) && !is.data.frame(x)
  note <- function(x, given, at = "") {
    if (is_model(x, at)) return()
    if (is.list(x)) {
      within(x, at, function(x, at) note(x, given, at))
    } else if (small) {
      # One number without a name is the result, even if it equals an argument.
      same <- nzchar(at) && (isTRUE(repeats(x, given)) ||
                               length(x) > 1 && all(x[!is.na(x)] %in% unlist(given)))
      if (is_number(x) && !same) results <<- union(results, at)
    } else if (is_number(x) && (anyNA(x) || any(x != round(x)) || !repeats(x, given))) {
      results <<- union(results, at)
    }
  }
  change <- function(x, all, at = "") {
    if (is_model(x, at)) return(x)
    if (is.list(x)) {
      kept <- attributes(x)
      x <- within(x, at, function(x, at) change(x, all, at))
      attributes(x) <- kept
    } else if (small) {
      if (is_number(x) && at %in% only) {
        changed <<- changed || any(x * times != x, na.rm = TRUE)
        x[] <- x * times
      }
    } else if (is_number(x) && (all || at %in% results)) {
      changed <<- TRUE
      x[] <- ifelse(is.na(x), 1, 2 * x + 1)
    }
    x
  }
  altered <- function(...) {
    call <- sys.call()
    call[[1]] <- list
    caller <- parent.frame()
    given <- withr::with_preserve_seed(tryCatch(
      suppressMessages(suppressWarnings(eval(call, caller))), error = function(e) list()
    ))
    call[[1]] <- original
    value <- eval(call, caller)
    note(value, put_in(c(given, Filter(is.numeric, as.list(formals(original))))))
    if (small) return(change(value, all = FALSE))
    changed <<- FALSE
    other <- change(value, all = FALSE)
    if (changed) other else change(value, all = TRUE)
  }
  unlockBinding(fun, space)
  assign(fun, altered, envir = space)
  notices <- function(file) {
    out <- testthat::test_file(
      file, package = name, load_package = "installed", reporter = "silent",
      stop_on_failure = FALSE
    )
    type <- unlist(lapply(out, function(test) lapply(test$results, function(r) class(r)[1])))
    any(type %in% c("expectation_failure", "expectation_error"))
  }
  if (small) {
    # The first run changes nothing. It shows which results there are.
    late <- function() difftime(Sys.time(), started, units = "secs") > seconds
    done <- function(finished) list(places = missed, finished = finished)
    missed <- character()
    for (file in files) {
      if (late()) return(done(FALSE))
      notices(file)
    }
    for (place in results) {
      for (by in c(1.1, 0.9)) {
        only <- place
        times <- by
        changed <- noticed <- FALSE
        for (file in files) {
          if (late()) return(done(FALSE))
          noticed <- notices(file)
          if (noticed) break
        }
        if (changed && !noticed) {
          missed <- c(missed, place)
          break
        }
      }
    }
    return(done(TRUE))
  }
  repeat {
    known <- results
    noticed <- notices(files)
    # Later calls may have shown that an earlier one held no count.
    if (noticed || length(results) == length(known)) break
  }
  changed && !noticed
}

# For each confirmed function, the results in which its checks would miss a small mistake.
# This changes no label, but the reader should know.
misses_small <- function(path, labels, results, seconds = time_limit() / 2) {
  confirmed <- names(labels)[labels %in% c("matched", "recovered")]
  tests <- results$results
  tests <- tests[tests$passed > 0 & tests$failed == 0 & tests$skipped == 0 &
                   !tests$blind & !tests$chance, ]
  # The strictest come first, because one that notices is enough.
  tests <- tests[order(!is_known(tests$which), tests$which == "missing"), ]
  if (length(confirmed) == 0) return(character())
  cli::cli_inform(c(">" = "Testing how strict the checks are"))
  started <- Sys.time()
  lib <- tempfile("checklib")
  on.exit(unlink(lib, recursive = TRUE))
  name <- read.dcf(file.path(path, "DESCRIPTION"), "Package")[[1]]
  installed <- tryCatch({ install_package(path, lib); TRUE }, error = function(e) FALSE)
  if (!installed) return(character())
  weak <- slow <- character()
  for (i in seq_along(confirmed)) {
    fun <- confirmed[i]
    files <- unique(check_file(fun, tests$which[tests$fun %in% fun]))
    left <- seconds - as.numeric(difftime(Sys.time(), started, units = "secs"))
    # What one function leaves over is there for the next ones.
    found <- unguarded(
      file.path(path, "tests", "testthat", files), name, fun, lib, left / (length(confirmed) - i + 1)
    )
    if (length(found$places)) weak[fun] <- name_places(found$places)
    if (!found$finished) slow <- c(slow, paste0(fun, "()"))
  }
  if (length(slow)) {
    slow <- paste(slow, collapse = ", ")
    cli::cli_inform(c("!" = "There was no time to try this for every result of {slow}."))
  }
  weak
}

name_places <- function(places) {
  places <- sub("^\\$", "", places)
  if (length(places) > 4) places <- c(places[1:3], paste(length(places) - 3, "more"))
  in_words(places)
}

in_words <- function(x) {
  last <- length(x)
  if (last < 2) x else paste(paste(x[-last], collapse = ", "), "and", x[last])
}

# Whether chance decides a check: with other random data it ends differently, although
# the code is the same. One that failed is suspect as soon as it passes once. One that
# passed may fail once in twenty samples. A check without random data runs only once more.
is_chancy <- function(file, name, passed, lib, samples = 20, seconds = time_limit() / 4) {
  tryCatch(run_child(function(file, name, passed, samples, seconds) {
    started <- Sys.time()
    suppressMessages(trace("set.seed", print = FALSE, tracer = quote(
      if (is.numeric(seed)) seed <- (seed + getOption("packsmith.shift")) %% .Machine$integer.max
    )))
    different <- 0
    for (sample in seq_len(samples)) {
      options(packsmith.shift = 1000 * sample)
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
      out <- testthat::test_file(
        file, package = name, load_package = "installed", reporter = "silent",
        stop_on_failure = FALSE
      )
      if (!exists(".Random.seed", globalenv(), inherits = FALSE)) break
      type <- unlist(lapply(out, function(test) lapply(test$results, function(r) class(r)[1])))
      passes <- all(type %in% c("expectation_success", "expectation_warning"))
      different <- different + (passes != passed)
      if (different > passed) return(TRUE)
      if (difftime(Sys.time(), started, units = "secs") > seconds) break
    }
    FALSE
  }, list(file = file, name = name, passed = passed, samples = samples, seconds = seconds),
  libpath = c(lib, .libPaths()), timeout = time_limit()), error = function(e) FALSE)
}

# `doubted` names the check files that were reworked. They must not pass by luck.
run_check_files <- function(path, name, lib, doubted = character()) {
  dir <- file.path(path, "tests", "testthat")
  files <- list.files(dir, "^test-.*\\.R$")
  if (length(files) == 0) return(no_results())
  done <- tempfile("checked")
  dir.create(done)
  on.exit(unlink(done, recursive = TRUE))
  # A case with a known answer counts for all planned functions that it calls.
  planned <- names(read_code(path))
  functions_in <- function(file) {
    about <- check_parts(file)
    if (is_known(about$which)) known_functions(known_code(file.path(dir, file)), planned) else about$fun
  }
  # Each file's result is saved at once, so that it survives if a later one hangs.
  run_files <- function(files, limit) {
    run_child(function(dir, files, name, done) {
      for (file in files) {
        # Errors are traced to where a function was written. This name keeps the
        # small functions in a check from being taken for the package's own.
        env <- new.env(parent = asNamespace(name))
        env$.packageName <- "check"
        out <- testthat::test_file(
          file.path(dir, file), package = name, load_package = "installed",
          reporter = "silent", stop_on_failure = FALSE, env = env
        )
        result <- lapply(out, function(test) {
          type <- vapply(test$results, function(r) class(r)[1], "")
          message <- vapply(test$results, conditionMessage, "")
          # An error that did not come from inside the package is the check's own.
          # So is a comparison with nothing.
          own <- vapply(test$results, function(r) {
            inherits(r, "expectation_error") && !name %in% r$trace$namespace
          }, NA)
          empty <- type == "expectation_failure" &
            grepl("(^|\n) *`expected`(: *(\n|$)| is NULL)", message)
          message[empty] <- paste0(
            message[empty], "\nThe expected value is empty, so the check reads something",
            " from its reference that is not there."
          )
          list(name = test$test, type = type, message = message, own = own | empty)
        })
        saveRDS(result, file.path(done, file))
      }
    }, list(dir = dir, files = files, name = name, done = done),
    libpath = c(lib, .libPaths()), timeout = limit)
  }
  tryCatch(run_files(files, time_limit()), callr_timeout_error = function(e) {
    # Together they took too long. Run the rest one by one, to see which is slow.
    limit <- time_limit() / 2
    for (file in setdiff(files, list.files(done))) {
      # Being slow is no wrong answer, so a case with a known answer is skipped then.
      known <- is_known(check_parts(file)$which)
      tryCatch(run_files(file, limit), callr_timeout_error = function(e) {
        saveRDS(list(list(
          name = "this check", own = TRUE,
          type = if (known) "expectation_skip" else "expectation_error",
          message = sprintf(
            "It did not finish within %s seconds. Use %sfewer repetitions.", limit,
            if (known) "" else "less data or "
          )
        )), file.path(done, file))
      })
    }
  })
  tests <- lapply(stats::setNames(files, files), function(file) readRDS(file.path(done, file)))

  rows <- lapply(files, function(file) {
    mine <- tests[[file]]
    type <- unlist(lapply(mine, `[[`, "type"))
    bad <- c("expectation_failure", "expectation_error")
    messages <- unlist(lapply(mine, function(test) {
      failed <- test$type %in% bad
      warned <- test$type == "expectation_warning"
      if (any(failed)) {
        c(paste0(test$name, ": ", test$message[failed]),
          if (any(warned)) paste0("Warning: ", unique(test$message[warned])))
      }
    }))
    crash <- unlist(lapply(mine, function(test) test$message[test$own]))
    disagreed <- any(unlist(lapply(mine, function(test) {
      test$type == "expectation_failure" & !test$own
    })))
    # The package itself stopped, while the check ran.
    stopped <- any(unlist(lapply(mine, function(test) {
      test$type == "expectation_error" & !test$own
    })))
    which <- check_parts(file)$which
    fun <- functions_in(file)
    passed <- sum(type == "expectation_success")
    failed <- sum(type %in% bad)
    skipped <- sum(type == "expectation_skip")
    here <- file.path(dir, file)
    blind <- FALSE
    if (passed > 0 && failed == 0 && skipped == 0 && which != "missing") {
      unseen <- vapply(fun, function(f) is_blind(here, name, f, lib), NA)
      blind <- all(unseen)
      if (!blind) fun <- fun[!unseen]
    }
    if (blind) {
      crash <- sprintf(
        "It would also pass if the numbers that %s returns were wrong. Test those numbers themselves.",
        paste0(fun, "()", collapse = " or ")
      )
    }
    # Wrong numbers can be chance. Code that stops, or a case with a known answer, is not.
    compared <- !blind && !is_known(which) && !any(nzchar(crash)) && skipped == 0 &&
      !"expectation_error" %in% type
    chance <- compared && (failed > 0 || (passed > 0 && file %in% doubted)) &&
      is_chancy(here, name, failed == 0, lib)
    watched <- if (failed || blind) watch_check(here, path, name, fun, lib)
    data.frame(
      fun = fun, which = which, passed = passed, failed = failed, skipped = skipped,
      message = paste(messages, collapse = "\n"), crash = paste(crash, collapse = "\n"),
      disagreed = disagreed, stopped = stopped, blind = blind, chance = chance,
      seen = watched$seen %||% "", reused = watched$reused %||% ""
    )
  })
  do.call(rbind, rows)
}

run_package_check <- function(path) {
  old <- options(callr.user_profile = FALSE)
  on.exit(options(old))
  out <- rcmdcheck::rcmdcheck(
    path, args = c("--no-manual", "--no-tests"), build_args = "--no-manual",
    quiet = TRUE, error_on = "never", timeout = time_limit(),
    env = c(child_env(), "_R_CHECK_FORCE_SUGGESTS_" = "false", LANGUAGE = "en")
  )
  real <- function(x) x[!grepl(about_the_computer, x)]
  list(
    errors = c(
      real(out$errors), missing_functions(out$notes),
      if (isTRUE(out$timeout)) too_slow("R's package check")
    ),
    warnings = real(out$warnings)
  )
}

# R only notes calls to functions that do not exist, but they are errors.
missing_functions <- function(notes) {
  pattern <- "no visible global function definition for .([A-Za-z0-9._]+)"
  text <- paste(notes, collapse = "\n")
  found <- regmatches(text, gregexpr(pattern, text))[[1]]
  names <- setdiff(sub(pattern, "\\1", found), unlist(lapply(base_packages(), exports)))
  if (length(names)) sprintf("The code calls %s(), which does not exist.", names)
}

# Document, install and check a package. `approve` is asked first about any
# risky code. `full = FALSE` leaves out R's own package check. For `doubted`, see
# run_check_files().
run_checks <- function(path, approve = refuse_risky, full = TRUE, doubted = character()) {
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

  results <- attempt(run_check_files(path, name, lib, doubted), "Checking the numbers")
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

# The checks that speak against the code. One that chance decides does not.
is_problem <- function(tests) tests$failed > 0 & !tests$chance

# The checks that ran, passed and would have noticed wrong numbers.
counted <- function(tests) {
  tests$which[tests$passed > 0 & tests$skipped == 0 & !tests$blind & !tests$chance]
}

# One label per planned function. Only a check that ran, passed and was not
# skipped counts as evidence, and any failure outweighs everything else. A check
# that chance decides counts neither way. Every check that was planned must have passed.
label_evidence <- function(plan, results) {
  tests <- results$results
  fun_of <- vapply(plan$checks, function(check) check$fun, "")
  kinds <- vapply(plan$checks, function(check) check$kind, "")
  label <- function(fun) {
    mine <- tests[tests$fun %in% fun, ]
    if (!results$ran || any(is_problem(mine))) return("failed")
    good <- counted(mine)
    planned <- which(fun_of == fun & kinds != "none")
    if (length(planned) == 0 || !all(as.character(planned) %in% good)) {
      if (any(is_known(good))) "recovered" else "unverified"
    }
    else if ("match" %in% kinds[planned]) "matched"
    else "recovered"
  }
  names <- vapply(plan$functions, function(f) f$name, "")
  vapply(stats::setNames(names, names), label, "")
}

# What stands behind each main result of a function, in words. Empty if the plan names no
# results, or if the checks never ran.
what_confirms <- function(plan, fun, results) {
  f <- plan$functions[[match(fun, names_of(plan$functions))]]
  if (!results$ran || length(f$results) == 0) return(character())
  mine <- results$results[results$results$fun %in% fun, ]
  wrong <- mine$which[is_problem(mine)]
  good <- setdiff(counted(mine), wrong)
  known <- any(is_known(good))
  vapply(stats::setNames(nm = result_names(f)), function(result) {
    about <- checks_about(plan, fun, result)
    if (any(as.character(about) %in% wrong)) return("a check of it did not pass")
    passed <- Filter(function(check) check$kind != "none", plan$checks[about[as.character(about) %in% good]])
    existing <- unique(unlist(lapply(passed, function(check) if (compares(check, result)) check$against)))
    if (length(existing)) paste("agrees with", in_words(paste0(existing, "()")))
    else if (length(passed)) "confirmed only by the AI's own calculation or simulation"
    else if (known) "no other check confirms it"
    else "nothing confirms it"
  }, "")
}

is_agreement <- function(confirmed) startsWith(as.character(confirmed), "agrees with")

# The parts of a function that the plan says nothing can confirm.
unconfirmed <- function(plan, fun) {
  open <- Filter(function(check) {
    check$fun == fun && check$kind == "none" && !isTRUE(check$added)
  }, plan$checks)
  vapply(open, function(check) check$description, "")
}

# What a reader should know besides the label.
evidence_remarks <- function(plan, labels, corrected, results, weak = character(), path = NULL) {
  known <- known_remarks(results, path)
  mended <- check_parts(corrected$file)
  mended <- c(mended$fun, results$results$fun[results$results$which %in% mended$which[is_known(mended$which)]])
  remarks <- lapply(stats::setNames(names(labels), names(labels)), function(fun) {
    good <- labels[[fun]] %in% c("matched", "recovered")
    paste(c(
      if (fun %in% names(known)) known[[fun]],
      if (good && fun %in% mended) "a check was corrected",
      if (any(results$results$chance[results$results$fun %in% fun])) {
        "a check does not count, because chance decides it"
      },
      if (fun %in% names(weak)) {
        paste0("its checks would miss small mistakes", if (nzchar(weak[fun])) paste(" in", weak[fun]))
      },
      if (good && length(unconfirmed(plan, fun))) "not all of it could be checked"
    ), collapse = "; ")
  })
  Filter(nzchar, remarks)
}

# ---- Writing the checks ------------------------------------------------------

checks_type <- function() {
  code <- ellmer::type_string("testthat code, without code fences.")
  ellmer::type_object(
    checks = ellmer::type_array(ellmer::type_object(
      number = ellmer::type_integer("Number of the check in the list."),
      cannot = ellmer::type_string(
        "Only if the function in `against` does not return what has to be confirmed: why, in one short sentence.",
        required = FALSE
      ),
      own = ellmer::type_array(ellmer::type_string(
        "A result this check has to confirm, but that the function in `against` does not return, so the code confirms it in another way."
      ), required = FALSE),
      code = code
    )),
    missing = ellmer::type_array(ellmer::type_object(
      fun = ellmer::type_string("Name of the function."), code = code
    ))
  )
}

# Walk through parsed code and collect what `pick` returns for each call.
walk <- function(e, pick) {
  if (is.expression(e) || is.pairlist(e)) e <- as.list(e)
  own <- if (is.call(e)) list(pick(e))
  if (!is.call(e) && !is.list(e)) return(list())
  inner <- lapply(as.list(e), function(x) if (missing(x)) list() else walk(x, pick))
  Filter(Negate(is.null), c(own, unlist(inner, recursive = FALSE)))
}

function_name <- function(call) sub("^.*::", "", paste(deparse(call[[1]]), collapse = ""))

expectations <- function(parsed) {
  walk(parsed, function(call) if (grepl("^expect_", function_name(call))) call)
}

# A missing value written as such, not the letters NA in a title.
has_na <- function(parsed) {
  is_na <- function(x) is.atomic(x) && length(x) == 1 && is.na(x) && !is.nan(x)
  length(walk(parsed, function(call) {
    if (any(vapply(as.list(call), function(x) !missing(x) && is_na(x), NA))) TRUE
  })) > 0
}

# These can hide a failure or replace the function being tested.
hiding <- c(
  "try", "tryCatch", "try_fetch", "local_mocked_bindings", "with_mocked_bindings",
  "with_mock", "local_mock", "assignInNamespace", "assignInMyNamespace", "unlockBinding"
)

# Ways to look at what was drawn. Such checks break easily, and say little more than
# the values that a plotting function returns.
drawing <- c("trace", "untrace", "recordPlot", "replayPlot")

check_problems <- function(file, code, fun, against, needs_na, plan) {
  parsed <- tryCatch(parse(text = code), error = identity)
  if (inherits(parsed, "error")) {
    return(sprintf("%s is not valid R: %s", file, conditionMessage(parsed)))
  }
  problems <- character()
  add <- function(...) problems <<- c(problems, sprintf(...))
  words <- all.names(parsed)
  used <- used_functions(code)
  is_test <- vapply(as.list(parsed), function(e) {
    is.call(e) && function_name(e) == "test_that"
  }, NA)
  if (length(expectations(parsed[is_test])) == 0) {
    add("%s has no test_that() block with an expectation.", file)
  }
  if (length(expectations(parsed[!is_test]))) {
    add("%s has an expectation outside test_that(), where a failure would be lost.", file)
  }
  for (name in intersect(hiding, words)) {
    add("%s uses %s(), which can hide a failure.", file, name)
  }
  for (name in intersect(drawing, words)) {
    add("%s looks into the drawing with %s(). Test the values that the function returns instead.", file, name)
  }
  empty <- Filter(function(call) {
    length(all.names(call)) == length(all.names(call[[1]])) ||
      (length(call) > 2 && identical(call[[2]], call[[3]]))
  }, expectations(parsed))
  if (length(empty)) {
    add("%s has an expectation that is always true: %s.", file, deparse(empty[[1]])[1])
  }
  planned <- vapply(plan$functions, function(f) f$name, "")
  replaced <- unlist(walk(parsed, function(call) {
    if (!function_name(call) %in% c("<-", "=", "<<-") || length(call) < 3) return(NULL)
    value <- call[[3]]
    new_function <- is.symbol(value) ||
      (is.call(value) && function_name(value) %in% c("function", "::"))
    name <- paste(deparse(call[[2]]), collapse = "")
    if (new_function && name %in% planned) name
  }))
  for (name in replaced) {
    add("%s defines %s() itself instead of testing the package's function.", file, name)
  }
  risky <- scan_text(strsplit(code, "\n", fixed = TRUE)[[1]])
  for (i in seq_len(nrow(risky))) {
    add("%s must not contain %s: it %s.", file, risky$code[i], risky$reason[i])
  }
  if (!fun %in% words) add("%s never calls %s().", file, fun)
  if (any(grepl("^skip", words))) add("%s skips a test.", file)
  if ("fail" %in% words) {
    add("%s calls fail(), so it always fails. Test only what the plan makes possible.", file)
  }
  if (!is.null(against) && !against %in% paste0(used$package, "::", used$name)) {
    add("%s does not compare with %s().", file, against)
  }
  if (needs_na && !has_na(parsed)) add("%s does not use any NA.", file)
  # A reused package may prepare the data, but its answer proves nothing.
  reused <- planned_uses(plan)
  for (package in setdiff(used$package, c(
    base_packages(), "testthat", plan$name,
    split_ids(c(reused, planned_comparisons(plan)))$package
  ))) {
    add("%s uses the package %s, which is not part of the plan.", file, package)
  }
  for (i in which(is_installed(used$package) & !used$internal)) {
    if (!used$name[i] %in% reachable(used$package[i])) {
      add("%s uses %s::%s, which does not exist.", file, used$package[i], used$name[i])
    }
  }
  circular <- intersect(paste0(used$package, "::", used$name), reused)
  for (id in circular[!split_ids(circular)$package %in% base_packages()]) {
    add("%s proves nothing with %s(), because the package itself uses %s().", file, id, id)
  }
  problems
}

# Write the check files in a new conversation that sees the plan, never the code.
# After a change, `only` the checks of some functions are written.
# Returns the plan, in which a check that could not be written counts as `none`. With the
# knowledge base in `con`, another function is tried for a result that the planned one does
# not give. `ask` says whether somebody can allow the installation of its package.
write_checks <- function(plan, chat, path, only = names_of(plan$functions), con = NULL,
                         ask = FALSE) {
  planned <- plan
  chat <- fresh_chat(chat, "checks")
  wanted <- which(vapply(plan$checks, function(check) {
    check$kind != "none" && check$fun %in% only
  }, NA))
  functions <- intersect(names_of(plan$functions), only)
  numbered <- vapply(wanted, function(i) {
    check <- plan$checks[[i]]
    paste0(
      i, ". ", check$fun, "() - ", check$kind,
      if (!is.null(check$against)) paste0(" against ", check$against, "()"),
      if (length(check$results)) paste0(", to confirm: ", paste(unlist(check$results), collapse = "; "), ". ") else ": ",
      check$description
    )
  }, "")
  request <- with_definitions(prompt(
    "checks.md", plan = plan_as_text(plan),
    checks = if (length(wanted)) paste(numbered, collapse = "\n") else "(none)",
    functions = paste0(functions, "()", collapse = ", "),
    help = help_as_text(plan, planned_comparisons(part_of_plan(plan, only)))
  ), plan$methods)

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
  usable <- list()
  cannot <- list()
  own <- list()
  reason_for <- function(want) if (!want$missing) cannot[[as.character(want$number)]]
  files <- ask_until_usable(
    chat, request, checks_type(),
    read = function(reply) {
      cannot <<- list()
      own <<- list()
      for (entry in reply$checks) {
        own[[as.character(entry$number)]] <<- unlist(entry$own)
        if (nzchar(entry$cannot %||% "")) cannot[[as.character(entry$number)]] <<- entry$cannot
      }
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
        against <- if (is.null(reason_for(want))) want$against
        problems <- check_problems(
          want$file, code[[want$file]], want$fun, against, want$missing, plan
        )
        if (length(problems) == 0) usable[[want$file]] <<- code[[want$file]]
        problems
      }))
    },
    # One impossible check should not cost the person the whole package.
    partly = function() usable
  )
  for (want in wanted_files) {
    if (want$file %in% names(files)) {
      used <- used_functions(files[[want$file]])
      if (is.null(want$against)) next
      about <- unlist(plan$checks[[want$number]]$results)
      alone <- about[tolower(trimws(about)) %in% tolower(trimws(own[[as.character(want$number)]]))]
      if (want$against %in% paste0(used$package, "::", used$name) &&
          (length(alone) == 0 || length(alone) < length(about))) {
        if (length(alone)) {
          plan$checks[[want$number]]$own <- as.list(alone)
          cli::cli_inform(c("i" = "{.fn {want$against}} does not give the {alone} of {.fn {want$fun}}, so known answers are used for {?it/them}."))
        }
        next
      }
      reason <- reason_for(want)
      cli::cli_inform(c("i" = "{.fn {want$against}} cannot confirm {.fn {want$fun}}, so known answers are used. {reason}"))
      plan$checks[[want$number]]$kind <- "recover"
      plan$checks[[want$number]]$against <- NULL
      next
    }
    cli::cli_inform(c("!" = "A check for {.fn {want$fun}} could not be written."))
    if (want$missing) {
      plan$checks <- c(plan$checks, list(list(
        fun = want$fun, kind = "none", description = "What it does with missing data."
      )))
    } else {
      plan$checks[[want$number]]$kind <- "none"
    }
  }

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
  if (!is.null(con)) plan <- compare_again(planned, plan, chat, path, only, con, ask)
  invisible(plan)
}

# ---- Another function to compare with ----------------------------------------

# Results that the plan compares with an existing function, but the checks do not.
lost_comparisons <- function(planned, plan, only) {
  lost <- lapply(Filter(function(f) f$name %in% only, plan$functions), function(f) {
    gone <- Filter(function(result) {
      is_compared(planned, f$name, result) && !is_compared(plan, f$name, result)
    }, result_names(f))
    lapply(gone, function(result) list(fun = f$name, result = result))
  })
  unlist(lost, recursive = FALSE)
}

# Functions that may give such a result. One that is not installed is offered only if
# somebody can allow it, and if it would not bring in many others or a separate program.
next_functions <- function(planned, lost, con, ask, most = 4) {
  f <- planned$functions[[match(lost$fun, names_of(planned$functions))]]
  ids <- comes_close(planned, f, lost$result, con, most = 15)
  package <- split_ids(ids)$package
  cost <- kb_cost(unique(package), con)[match(package, unique(package)), ]
  light <- cost$brings <= 10 & !nzchar(cost$programs)
  utils::head(ids[is_installed(package) | (ask & light)], most)
}

compare_again_type <- function() {
  ellmer::type_object(checks = ellmer::type_array(ellmer::type_object(
    fun = ellmer::type_string("Name of the package's function."),
    results = ellmer::type_array(ellmer::type_string("A result that this check confirms.")),
    against = ellmer::type_string("The existing function to compare with, as package::function."),
    description = ellmer::type_string("What is compared, and with which data."),
    code = ellmer::type_string("testthat code, without code fences.")
  )))
}

# A planned function may turn out not to give a result. Before that result rests on known
# answers alone, the author of the checks looks at other functions. This only ever adds
# checks: those that were written stay.
compare_again <- function(planned, plan, chat, path, only, con, ask) {
  lost <- lost_comparisons(planned, plan, only)
  offered <- lapply(lost, next_functions, planned = planned, con = con, ask = ask)
  lost <- lost[lengths(offered) > 0]
  if (length(lost) == 0) return(plan)
  cli::cli_inform(c(">" = "Looking for another function to compare with"))
  ids <- unique(unlist(offered))
  seen <- add_returns(list(help = read_help(ids, con)), ids[is_installed(split_ids(ids)$package)])
  is_lost <- function(fun, result) {
    any(vapply(lost, function(x) x$fun == fun && mentions(x$result, result), NA))
  }
  free_for <- function(fun) {
    unlist(offered[lengths(offered) > 0][vapply(lost, function(x) x$fun == fun, NA)])
  }
  with_new <- function(new) {
    new <- lapply(new, function(check) c(
      check[c("fun", "against", "description")],
      list(kind = "match", results = as.list(unlist(check$results)), added = TRUE)
    ))
    replace_checks(plan, c(plan$checks, new))
  }
  file_of <- function(new, i) check_file(new[[i]]$fun, length(plan$checks) + i)

  new <- ask_until_usable(
    chat,
    prompt(
      "compare-again.md",
      results = paste0("- the ", vapply(lost, function(x) x$result, ""), " of ",
                       vapply(lost, function(x) x$fun, ""), "()", collapse = "\n"),
      functions = describe_functions(ids, con), help = help_as_text(seen)
    ),
    compare_again_type(),
    read = function(reply) lapply(reply$checks, function(check) {
      check$code <- strip_fences(check$code)
      check
    }),
    problems_in = function(new) unlist(lapply(seq_along(new), function(i) {
      check <- new[[i]]
      wrong <- Filter(function(result) !is_lost(check$fun, result), unlist(check$results))
      if (length(wrong) || length(check$results) == 0) {
        return(sprintf("Confirm only the results listed above, by the same names, not '%s' of %s().",
                       toString(wrong), check$fun))
      }
      if (!check$against %in% free_for(check$fun)) {
        return(sprintf("Compare %s() only with the functions listed above, not with %s.", check$fun, check$against))
      }
      check_problems(file_of(new, i), check$code, check$fun, check$against, FALSE, with_new(new))
    })),
    failure = "", partly = function() list()
  )
  new <- allowed_checks(new, ask)
  if (length(new) == 0) return(plan)

  for (i in seq_along(new)) {
    writeLines(new[[i]]$code, file.path(path, "tests", "testthat", file_of(new, i)), useBytes = TRUE)
    results <- unlist(new[[i]]$results)
    cli::cli_inform(c(v = "{.fn {new[[i]]$against}} gives the {results} of {.fn {new[[i]]$fun}}, so the two are compared."))
  }
  plan <- with_new(new)
  added <- planned_comparisons(list(checks = new))
  plan$help[added] <- seen$help[added]
  write_description(path, plan, imports_of(read_code(path)))
  plan
}

# An added check counts like any other if it compared something. If it stopped with an
# error of its own, if chance decides it or if it would miss wrong numbers, it says nothing
# for or against the code, and the function is judged as if it had never been added.
drop_idle <- function(plan, results, path) {
  tests <- results$results
  added <- which(vapply(plan$checks, function(check) isTRUE(check$added), NA))
  idle <- tests$which %in% added &
    (tests$chance | tests$blind | (nzchar(tests$crash) & !tests$disagreed & !tests$stopped))
  if (!any(idle)) return(list(plan = plan, results = results))
  for (i in as.integer(tests$which[idle])) {
    cli::cli_inform(c(i = "The comparison with {.fn {plan$checks[[i]]$against}} did not work, so known answers stay."))
    plan$checks[[i]]$kind <- "none"
    plan$checks[[i]]$against <- NULL
  }
  files <- check_file(tests$fun[idle], tests$which[idle])
  unlink(file.path(path, "tests", "testthat", files))
  write_description(path, plan, imports_of(read_code(path)))
  results$results <- tests[!idle, ]
  results$revised <- results$revised[!results$revised$file %in% files, ]
  list(plan = plan, results = results)
}

replace_checks <- function(plan, checks) {
  plan$checks <- checks
  plan
}

# New checks that can run: those whose package is there, or may be installed.
allowed_checks <- function(new, ask) {
  package <- function(check) split_ids(check$against)$package
  missing <- unique(unlist(lapply(new, package)))
  missing <- missing[!is_installed(missing)]
  if (length(missing) && ask) {
    about <- Filter(function(check) package(check) %in% missing, new)
    results <- unique(unlist(lapply(about, function(check) check$results)))
    may <- may_install(missing, paste0(
      "To compare the ", in_words(results), " with an existing function, packsmith needs "
    ))
    if (may) install_from_cran(missing)
  }
  Filter(function(check) is_installed(package(check)) && is_offered(check$against), new)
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

# Whether a reworked check asks for less than the original did. A wrong expected
# value may be corrected, but every kind of expectation must stay, and tolerances
# and bounds may not widen.
is_looser <- function(new, old) {
  new <- parse(text = new)
  old <- parse(text = old)
  kinds <- function(code) vapply(expectations(code), function_name, "")
  lost <- vapply(unique(kinds(old)), function(k) sum(kinds(new) == k) < sum(kinds(old) == k), NA)
  if (any(lost)) return(TRUE)

  text <- function(x) vapply(x, function(e) paste(deparse(e), collapse = " "), "")
  # expect_true() can hold any claim, so it must stay as it was.
  claims <- function(code) text(Filter(function(call) {
    function_name(call) %in% c("expect_true", "expect_false")
  }, expectations(code)))
  if (!all(claims(old) %in% claims(new))) return(TRUE)

  # Limits as numbers where they are written as numbers, else as text that must
  # not change, together with the lines that define the names in it.
  widened <- function(limits, sign, default = NULL) {
    number <- function(e) {
      if (length(all.vars(e))) NA_real_ else tryCatch(as.numeric(eval(e, baseenv())), error = function(err) NA_real_)
    }
    was <- limits(old)
    now <- limits(new)
    was_number <- vapply(was, number, 0)
    now_number <- vapply(now, number, 0)
    known <- c(was_number[!is.na(was_number)], default)
    written <- now_number[!is.na(now_number)]
    if (length(known) && any(sign * written > max(sign * known))) return(TRUE)
    named <- now[is.na(now_number)]
    if (!all(text(named) %in% text(was))) return(TRUE)
    defined <- function(code) sort(text(walk(code, function(call) {
      if (function_name(call) %in% c("<-", "=") &&
          any(all.vars(call[[2]]) %in% unlist(lapply(named, all.vars)))) call
    })))
    !identical(defined(new), defined(old))
  }
  tolerances <- function(code) walk(code, function(call) call$tolerance)
  bounds <- function(functions) function(code) {
    Filter(Negate(is.null), lapply(Filter(function(call) {
      function_name(call) %in% functions && length(call) > 2
    }, expectations(code)), function(call) call[[3]]))
  }
  widened(tolerances, 1, testthat::testthat_tolerance()) ||
    (length(bounds(c("expect_lt", "expect_lte"))(old)) &&
       widened(bounds(c("expect_lt", "expect_lte")), 1)) ||
    (length(bounds(c("expect_gt", "expect_gte"))(old)) &&
       widened(bounds(c("expect_gt", "expect_gte")), -1))
}

# A failing check may itself be wrong. Have it reworked once, in a conversation
# that sees neither the code nor what it returned, so that a check can be
# corrected but not bent to fit. Every correction is recorded in `revised`, and the
# checks that may not be corrected again in `spent`.
recheck <- function(path, plan, results, chat, approve = refuse_risky, full = TRUE,
                    again = which(results$results$failed > 0 | nzchar(results$results$crash))) {
  for (round in 1:3) {
    if (length(again) == 0) break
    before <- nrow(results$revised)
    tests <- results$results[again, ]
    asked <- check_file(tests$fun, tests$which)[tests$disagreed]
    spent <- results$spent
    results <- recheck_once(path, plan, results, again, chat, approve, full)
    new <- utils::tail(results$revised$file, nrow(results$revised) - before)
    results$spent <- c(spent, intersect(asked, new))
    if (length(new) == 0) break
    again <- which(nzchar(results$results$crash) & !is_spent(results))
  }
  results
}

# A check that disagreed gets one chance. One that crashed before comparing anything
# has shown nothing yet, so it may be mended further.
is_spent <- function(results) {
  check_file(results$results$fun, results$results$which) %in% results$spent
}

recheck_once <- function(path, plan, results, rows, chat, approve, full) {
  failed <- results$results[rows, ]
  dir <- file.path(path, "tests", "testthat")
  known <- is_known(failed$which)
  revised <- rbind(
    if (any(!known)) rework_checks(dir, plan, failed[!known, ], chat),
    if (any(known)) rework_known(dir, plan, failed[known, ], chat)
  )
  if (nrow(revised) == 0) return(results)
  revised <- rbind(results$revised, revised)
  results <- run_checks(path, approve, full, doubted = revised$file)
  results$revised <- revised
  results
}

# The lines written for a case with a known answer. Their author learns no numbers.
rework_known <- function(dir, plan, failed, chat) {
  failed <- failed[!duplicated(failed$which), ]
  cases <- lapply(failed$which, known_case)
  files <- check_file(failed$fun, failed$which)
  code <- vapply(file.path(dir, files), known_code, "")
  reply <- ask_ai(
    fresh_chat(chat, "checks"),
    prompt("recheck-known.md", plan = plan_as_text(plan), cases = paste0(
      "### ", files, "\n\n", vapply(cases, describe_case, ""), "\n\nThe code:\n\n", code,
      ifelse(nzchar(failed$crash), paste0("\n\nThis code has an error of its own: ", failed$crash), ""),
      # Without a comparison, the message says nothing about the answer.
      ifelse(!failed$disagreed & !nzchar(failed$crash), paste0("\n\nThe package stopped: ", failed$message), ""),
      ifelse(nzchar(failed$seen), paste0("\n\nWhen it ran, ", failed$seen), ""),
      collapse = "\n\n"
    )),
    recheck_type()
  )
  revised <- no_revisions()
  for (new in reply$files) {
    i <- match(new$file, files)
    if (is.na(i)) next
    corrected <- known_lines(new$code, plan)
    # It must still give the same quantities, unless one of them was not there.
    file <- file.path(dir, files[i])
    returns <- known_returns(file)
    given <- last_names(corrected)
    if (!failed$disagreed[i] && nzchar(failed$crash[i]) && any(returns %in% given)) {
      returns <- intersect(returns, given)
    }
    if (length(given) && !all(returns %in% given)) next
    if (length(known_problems(files[i], corrected, returns, cases[[i]], plan))) next
    writeLines(known_test(cases[[i]], corrected, returns), file, useBytes = TRUE)
    revised <- rbind(revised, data.frame(
      file = files[i], mistake = new$mistake, before = code[[i]], after = corrected
    ))
  }
  revised
}

rework_checks <- function(dir, plan, failed, chat) {
  files <- check_file(failed$fun, failed$which)
  code <- vapply(files, function(file) {
    paste(readLines(file.path(dir, file), encoding = "UTF-8"), collapse = "\n")
  }, "")
  crashed <- nzchar(failed$crash)
  reply <- ask_ai(
    fresh_chat(chat, "checks"),
    prompt(
      "recheck.md", plan = plan_as_text(plan),
      tests = paste0(
        "### ", files, "\n\n", code,
        ifelse(crashed, paste0(
          "\n\nThis test has an error in its own code: ", failed$crash
        ), ""),
        ifelse(failed$chance, paste0(
          "\n\nWhen this test was repeated with other random data, it sometimes passed and",
          " sometimes failed, although the package was the same. So chance decides it."
        ), ""),
        ifelse(nzchar(failed$seen), paste0(
          "\n\nWhen this test ran, ", failed$seen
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
    if (length(problems) || is_looser(corrected, code[[i]])) next
    writeLines(corrected, file.path(dir, new$file), useBytes = TRUE)
    revised <- rbind(revised, data.frame(
      file = new$file, mistake = new$mistake, before = code[[i]], after = corrected
    ))
  }
  revised
}

# Compares two outcomes: not running is worst, then errors, failures, warnings.
is_worse <- function(a, b) {
  trouble <- function(x) {
    c(!x$ran, length(x$errors), sum(is_problem(x$results)), length(x$warnings))
  }
  change <- trouble(a) - trouble(b)
  any(change != 0) && change[change != 0][1] > 0
}

problems_as_text <- function(results) {
  failed <- results$results[is_problem(results$results), ]
  # A case with a known answer may stand for several functions.
  failed <- lapply(split(failed, factor(check_file(failed$fun, failed$which), unique(check_file(failed$fun, failed$which)))), function(x) {
    x$fun[1] <- paste0(x$fun, collapse = "(), ")
    x[1, ]
  })
  failed <- if (length(failed)) do.call(rbind, failed) else results$results[0, ]
  clip <- function(x) substr(x, 1, 3000)
  paste(c(
    if (length(results$errors)) paste0("Error: ", clip(results$errors)),
    if (nrow(failed)) paste0("Failed check for ", failed$fun, "():\n", clip(failed$message)),
    if (any(nzchar(failed$reused))) paste0(
      "When the checks ran, the existing functions that your code calls gave this:\n\n",
      clip(paste(unique(failed$reused[nzchar(failed$reused)]), collapse = "\n\n"))
    ),
    if (length(results$warnings)) paste0("Warning: ", clip(results$warnings))
  ), collapse = "\n\n")
}

# Ask for better code until the checks pass, at most `max` times. Its author never
# touches the checks. But a repair may bring to light that a check has an error of its
# own, or depends on chance, which no code can satisfy. That is a matter for `checker`,
# as in recheck(). A repair that breaks a known answer which was right is undone.
repair_package <- function(path, plan, results, chat, max = 3,
                           approve = refuse_risky, full = TRUE, checker = NULL) {
  results$repairs <- 0
  revised <- results$revised
  spent <- results$spent
  best <- list(files = read_code(path), results = results)
  back_to_best <- function() {
    write_code(path, best$files)
    write_description(path, plan, imports_of(best$files))
    clear_to_run(path, approve)
    document_package(path)
    best$results
  }
  known <- function(results, good) {
    tests <- results$results[is_known(results$results$which), ]
    unique(tests$which[if (good) tests$passed > 0 & tests$failed == 0 else tests$failed > 0])
  }
  right <- known(results, TRUE)
  undone <- NULL
  while (results$repairs < max && nzchar(problems_as_text(results))) {
    current <- read_code(path)
    ask <- prompt("repair.md", problems = paste(c(problems_as_text(results), undone), collapse = "\n\n"))
    files <- tryCatch(ask_for_code(chat, ask, plan, current, tries = 2, all_uses = TRUE), error = identity)
    repairs <- results$repairs + 1
    if (inherits(files, "error")) {
      cli::cli_inform(c("!" = "The AI could not repair this."))
      results$repairs <- repairs
      break
    }
    if (identical(files[names(current)], current)) break
    write_code(path, files)
    write_description(path, plan, imports_of(files))
    results <- run_checks(path, approve, full, doubted = revised$file)
    results$revised <- revised
    results$spent <- spent
    undone <- NULL
    lost <- intersect(known(results, FALSE), right)
    if (length(lost)) {
      cli::cli_inform(c("!" = "This repair broke a known answer that was right, so it is undone."))
      broken <- results$results[results$results$which %in% lost, ]
      undone <- paste0(
        "Your last change was undone, because it broke this, which was right before:\n",
        paste(unique(broken$message), collapse = "\n"),
        "\nThe code is now as it was before that change."
      )
      results <- back_to_best()
      results$repairs <- repairs
      next
    }
    right <- union(right, known(results, TRUE))
    broken <- which(results$results$failed > 0 & !is_spent(results) &
                      (nzchar(results$results$crash) | results$results$chance))
    if (!is.null(checker) && length(broken)) {
      results <- recheck(path, plan, results, checker, approve, full, again = broken)
    }
    results$repairs <- repairs
    mended <- nrow(results$revised) > nrow(revised)
    revised <- results$revised
    spent <- results$spent
    if (mended || !is_worse(results, best$results)) best <- list(files = files, results = results)
  }
  if (is_worse(results, best$results)) {
    repairs <- results$repairs
    results <- back_to_best()
    results$repairs <- repairs
  }
  results
}
