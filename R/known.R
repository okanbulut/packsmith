# Test cases with known answers for common methods, from data-raw/cases. An AI writes
# only the lines that get the numbers from a package. It never sees the answer, and
# packsmith does the comparing.

# All methods that have cases, by id. Each case gets an id, such as "rasch_model-2".
known_methods <- function() {
  file <- system.file("extdata", "cases.json", package = "packsmith", mustWork = TRUE)
  methods <- jsonlite::read_json(file)
  names(methods) <- vapply(methods, function(m) m$method, "")
  lapply(methods, function(m) {
    m$cases <- lapply(seq_along(m$cases), function(i) {
      case <- m$cases[[i]]
      case$asks <- lapply(case$asks, function(ask) {
        ask$answer <- vapply(ask$answer, function(x) if (is.null(x)) NA_real_ else as.numeric(x), 0)
        ask
      })
      case$data <- unlist(case$data)
      c(case, list(id = paste0(m$method, "-", i), method = m$method, title = m$title))
    })
    m
  })
}

# The methods that a request needs: those the AI picked, and those it mentions.
find_methods <- function(request, picked) {
  if (!getOption("packsmith.cases", TRUE)) return(character())
  ids <- names(known_methods())
  methods <- read_methods()
  methods <- methods[methods$name %in% ids, ]
  mentioned <- vapply(strsplit(methods$synonyms, "|", fixed = TRUE), function(synonyms) {
    any(vapply(synonyms, function(s) grepl(synonym_pattern(s), request, perl = TRUE), NA))
  }, NA)
  intersect(ids, c(unlist(picked), methods$name[mentioned]))
}

list_known_methods <- function() {
  if (!getOption("packsmith.cases", TRUE)) return("(none)")
  methods <- known_methods()
  paste0("- `", names(methods), "`: ", vapply(methods, function(m) m$title, ""), collapse = "\n")
}

# What a prompt says about the methods of a plan. Nothing if there are none.
# `follow` is for those who write the plan and the code.
with_definitions <- function(ask, methods, follow = FALSE) {
  methods <- known_methods()[intersect(unlist(methods), names(known_methods()))]
  if (length(methods) == 0) return(ask)
  paste0(ask, "\n\n", prompt("definitions.md", definitions = paste(vapply(methods, function(m) {
    paste0("### ", m$title, "\n\n", m$definition, "\n\n",
           paste("-", unlist(m$keep_in_mind), collapse = "\n"))
  }, ""), collapse = "\n\n")), if (follow) paste0("\n\n", prompt("follow.md")))
}

# The objects that a case gives, made from its own code.
given_data <- function(case) {
  env <- new.env(parent = globalenv())
  withr::with_preserve_seed(eval(parse(text = case$data), env))
  mget(names(case$given), env)
}

is_known <- function(which) startsWith(as.character(which), "known-")

# ---- The test file of a case ---------------------------------------------------

begins <- "    # Written for this package:"
ends <- "    # End of what was written for this package."

# `lines` get the numbers in `returns` from the package.
known_test <- function(case, lines, returns) {
  asks <- case$asks[returns]
  text <- function(x) paste(deparse(x, width.cutoff = 500), collapse = " ")
  field <- function(name) {
    text(stats::setNames(lapply(asks, function(ask) ask[[name]]), returns))
  }
  given <- names(case$given)
  paste(c(
    strwrap(paste0(
      "A test case with a known answer, made for packsmith. ", case$title, ": ", case$name, "."
    ), prefix = "# "),
    strwrap(case$working, prefix = "# "),
    sprintf("test_that(%s, {", text(paste0("known answer: ", case$name))),
    "  given <- local({",
    paste0("    ", case$data),
    sprintf("    list(%s)", paste(given, "=", given, collapse = ", ")),
    "  })",
    "  warned <- character()",
    "  value <- withCallingHandlers(with(given, {",
    begins, paste0("    ", strsplit(lines, "\n", fixed = TRUE)[[1]]), ends,
    "  }), warning = function(w) {",
    "    warned <<- c(warned, conditionMessage(w))",
    "    invokeRestart(\"muffleWarning\")",
    "  })",
    paste0("  about <- ", field("what")),
    paste0("  answer <- ", field("answer")),
    paste0("  within <- ", field("within")),
    "  for (what in names(answer)) {",
    "    got <- as.numeric(unlist(value[[what]]))",
    "    if (length(got) != length(answer[[what]])) {",
    "      stop(sprintf(\"There should be %s for %s (%s), but there are %s.\",",
    "                   length(answer[[what]]), what, about[[what]], length(got)))",
    "    }",
    "    off <- is.na(got) != is.na(answer[[what]]) | abs(got - answer[[what]]) > within[[what]]",
    "    show <- function(x) paste(format(round(x, 4), trim = TRUE, drop0trailing = TRUE), collapse = \", \")",
    "    expect(!any(off, na.rm = TRUE), sprintf(",
    "      \"The %s should be %s (within %s), but is %s.\",",
    "      about[[what]], show(answer[[what]]), within[[what]], show(got)",
    "    ))",
    "  }",
    if (!is.null(case$warns)) c(
      sprintf("  expect(any(grepl(%s, warned, ignore.case = TRUE)),", text(case$warns)),
      "         \"The numbers are right, but there was no warning about the categories.\")"
    ),
    "})"
  ), collapse = "\n")
}

# The lines of such a file that were written for the package.
known_code <- function(file) {
  text <- readLines(file, encoding = "UTF-8")
  from <- match(begins, text)
  to <- match(ends, text)
  paste(sub("^    ", "", text[seq_len(to - from - 1) + from]), collapse = "\n")
}

# The quantities that such a file compares.
known_returns <- function(file) {
  line <- grep("^  answer <- ", readLines(file, encoding = "UTF-8"), value = TRUE)[1]
  names(eval(parse(text = sub("^  answer <- ", "", line)), baseenv()))
}

# The names in the list at the end of some code.
last_names <- function(code) {
  parsed <- tryCatch(parse(text = code), error = function(e) NULL)
  if (length(parsed)) names(as.list(parsed[[length(parsed)]]))
}

# The planned functions that these lines call.
known_functions <- function(code, planned) intersect(planned, names_called(parse(text = code)))

known_case <- function(which) {
  id <- sub("^known-", "", which)
  for (method in known_methods()) for (case in method$cases) if (case$id == id) return(case)
}

# ---- Having the lines written ------------------------------------------------

known_type <- function() {
  text <- ellmer::type_string
  ellmer::type_object(cases = ellmer::type_array(ellmer::type_object(
    number = ellmer::type_integer("Number of the case in the list."),
    cannot = text("Only if the case does not apply to this package: why, in one short sentence.",
                  required = FALSE),
    returns = ellmer::type_array(text("Name of a quantity that the code returns.")),
    code = text("R code, without code fences.")
  )))
}

# The lines run inside the package, so its own functions need no `toypkg::` in front.
known_lines <- function(code, plan) {
  own <- paste0("(?<![[:alnum:]._])", gsub(".", "\\.", plan$name, fixed = TRUE), ":::?")
  gsub(own, "", strip_fences(code), perl = TRUE)
}

# Everything wrong with the lines for one case, in words the AI can act on.
known_problems <- function(label, code, returns, case, plan) {
  parsed <- tryCatch(parse(text = code), error = identity)
  if (inherits(parsed, "error")) {
    return(sprintf("The code for %s is not valid R: %s", label, conditionMessage(parsed)))
  }
  problems <- character()
  add <- function(...) problems <<- c(problems, sprintf(...))
  planned <- names_of(plan$functions)
  if (length(returns) == 0) add("`returns` is empty for %s, and there is no reason in `cannot`.", label)
  for (name in setdiff(returns, names(case$asks))) {
    add("%s does not ask for '%s'. Its quantities are: %s.", label, name, toString(names(case$asks)))
  }
  if (length(known_functions(code, planned)) == 0) add("The code for %s never calls a function of the package.", label)
  words <- all.names(parsed)
  for (name in intersect(c(hiding, "eval", "parent.frame", "sys.function", "sys.call"), words)) {
    add("The code for %s uses %s(), which can hide a failure.", label, name)
  }
  assigned <- unlist(walk(parsed, function(call) {
    if (function_name(call) %in% c("<-", "=", "<<-", "assign")) as.character(call[[2]])[1]
  }))
  for (name in intersect(assigned, planned)) {
    add("The code for %s defines %s() itself instead of calling the package's function.", label, name)
  }
  for (package in setdiff(used_functions(code)$package, c(base_packages(), plan$name))) {
    add("The code for %s uses the package %s. Every number must come from the package that is tested.", label, package)
  }
  risky <- scan_text(strsplit(code, "\n", fixed = TRUE)[[1]])
  for (i in seq_len(nrow(risky))) {
    add("The code for %s must not contain %s: it %s.", label, risky$code[i], risky$reason[i])
  }
  problems
}

# A case in words, without its answer.
describe_case <- function(case) {
  data <- given_data(case)
  paste0(
    case$title, ": ", case$name,
    if (!is.null(case$only_if)) paste0("\nOnly if ", case$only_if, "."),
    "\nGiven:\n",
    paste0("- `", names(data), "`: ", unlist(case$given), "\n", vapply(data, overview, "", 500), collapse = "\n"),
    "\nQuantities:\n",
    paste0("- `", names(case$asks), "` (", vapply(case$asks, function(ask) {
      paste(length(ask$answer), if (length(ask$answer) == 1) "number" else "numbers")
    }, ""), "): ", vapply(case$asks, function(ask) ask$what, ""), collapse = "\n"),
    if (!is.null(case$warns)) "\nThe package should also give a warning here."
  )
}

# Write a test file for every case of the plan's methods that has none yet.
write_known <- function(plan, chat, path) {
  dir <- file.path(path, "tests", "testthat")
  cases <- unlist(lapply(unname(known_methods()[unlist(plan$methods)]), function(m) m$cases), recursive = FALSE)
  cases <- Filter(function(case) {
    !file.exists(file.path(dir, paste0("test-known-", case$id, ".R")))
  }, cases)
  if (length(cases) == 0) return(invisible(plan))

  usable <- list()
  reasons <- list()
  tryCatch(ask_until_usable(
    fresh_chat(chat, "checks"),
    with_definitions(prompt(
      "known.md", plan = plan_as_text(plan),
      cases = paste0(seq_along(cases), ". ", vapply(cases, describe_case, ""), collapse = "\n\n")
    ), plan$methods),
    known_type(),
    read = function(reply) reply$cases,
    problems_in = function(entries) {
      numbers <- vapply(entries, function(x) as.integer(x$number), 0L)
      unlist(lapply(seq_along(cases), function(i) {
        label <- paste("case", i)
        entry <- entries[match(i, numbers)][[1]]
        if (is.null(entry)) return(sprintf("There is nothing for %s.", label))
        if (nzchar(trimws(entry$cannot %||% ""))) {
          reasons[[as.character(i)]] <<- entry$cannot
          return(NULL)
        }
        code <- known_lines(entry$code, plan)
        returns <- as.character(unlist(entry$returns))
        problems <- known_problems(label, code, returns, cases[[i]], plan)
        if (length(problems) == 0) usable[[as.character(i)]] <<- known_test(cases[[i]], code, returns)
        problems
      }))
    },
    # The package has its other checks, so it does not stop for this.
    failure = "", partly = function() TRUE
  ))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(cases)) {
    key <- as.character(i)
    name <- paste0(cases[[i]]$title, ": ", cases[[i]]$name)
    if (!is.null(usable[[key]])) {
      writeLines(usable[[key]], file.path(dir, paste0("test-known-", cases[[i]]$id, ".R")), useBytes = TRUE)
    } else {
      reason <- reasons[[key]] %||% "No usable code could be written for it."
      cli::cli_inform(c("i" = "Not tested with this known answer ({name}). {reason}"))
    }
  }
  invisible(plan)
}

# "right on 3 test cases with known answers for alpha", for each function that has any.
# What they are about is read from the files in `path`.
known_remarks <- function(results, path = NULL) {
  mine <- results$results[is_known(results$results$which) & !results$results$blind, ]
  count <- function(n) if (n == 1) "a test case with a known answer" else paste(n, "test cases with known answers")
  vapply(split(mine, mine$fun), function(x) {
    slow <- x$failed == 0 & x$skipped > 0
    all <- sum(!slow)
    right <- sum(x$failed[!slow] == 0)
    files <- if (!is.null(path)) {
      file.path(path, "tests", "testthat", paste0("test-", x$which[!slow], ".R", recycle0 = TRUE))
    }
    about <- unique(unlist(lapply(files, known_returns)))
    paste(c(
      if (all > 0) paste0(
        if (right == all && all == 2) "right on both test cases with known answers"
        else if (right == all) paste0("right on ", if (all > 1) "all ", count(all))
        else if (all == 1) paste("failed", count(all))
        else paste("right on only", right, "of", count(all)),
        if (length(about)) paste(" for", name_places(gsub("_", " ", about)))
      ),
      if (any(slow)) paste(count(sum(slow)), "took too long")
    ), collapse = "; ")
  }, "")
}
