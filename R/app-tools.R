# The tools that packsmith gives to an AI app. They show the questions of a build, hand in
# the answers, and leave to the person what only the person may decide.

# What is going on in one app. `helper` says whether the app has packsmith's helper, which
# writes the checks and cannot open files.
new_app <- function(helper = FALSE) {
  app <- new.env(parent = emptyenv())
  app$name <- "an AI app"
  app$helper <- helper
  app$builds <- list()
  app
}

refuse <- function(...) stop(paste0(...), call. = FALSE)

# ---- Where a build is --------------------------------------------------------

where_is <- function(build) {
  end <- file.path(build$box, "end.json")
  alive <- build$process$is_alive()
  if (file.exists(end)) return(c(list(state = "ended"), jsonlite::read_json(end)))
  if (!alive) {
    log <- file.path(build$box, "output.log")
    last <- if (file.exists(log)) utils::tail(readLines(log, warn = FALSE, encoding = "UTF-8"), 10)
    return(list(state = "ended", stopped = paste(
      c("The build stopped unexpectedly.", last), collapse = "\n"
    )))
  }
  number <- questions_asked(build$box)
  if (number == 0 || is_answered(build$box, number)) return(list(state = "working"))
  c(list(state = "asking", number = number), question_in(build$box, number))
}

# Apps stop a tool that takes long, some of them after a minute.
wait_for <- function(build, limit = getOption("packsmith.app_wait", 45)) {
  started <- Sys.time()
  repeat {
    now <- where_is(build)
    waited <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    if (now$state != "working" || waited >= limit) return(now)
    Sys.sleep(0.2)
  }
}

find_build <- function(app, number) {
  if (!number %in% seq_along(app$builds)) {
    refuse("There is no build ", number, ". A build ends when the app closes. Start again ",
           "with `start_package`.")
  }
  app$builds[[number]]
}

# What packsmith has reported since the last step.
news <- function(app, number) {
  file <- file.path(app$builds[[number]]$box, "progress.log")
  lines <- if (file.exists(file)) readLines(file, warn = FALSE, encoding = "UTF-8")
  seen <- app$builds[[number]]$seen %||% 0
  app$builds[[number]]$seen <- length(lines)
  lines[seq_along(lines) > seen]
}

# ---- What the AI reads -------------------------------------------------------

# Apps cut or set aside long results, so these come in parts, divided between lines.
in_parts <- function(text, size = 24000) {
  lines <- paste0(strsplit(text, "\n", fixed = TRUE)[[1]], "\n")
  lines <- unlist(lapply(lines, function(line) {
    from <- seq(1, nchar(line), by = size)
    substring(line, from, from + size - 1)
  }))
  length <- nchar(lines)
  total <- Reduce(function(sum, n) if (sum + n > size) n else sum + n, length, accumulate = TRUE)
  parts <- vapply(split(lines, cumsum(total == length)), paste, "", collapse = "")
  parts[length(parts)] <- sub("\n$", "", parts[length(parts)])
  unname(parts)
}

one_part <- function(text, part, tool) {
  parts <- in_parts(text)
  if (length(parts) == 1 && part == 1) return(text)
  if (!part %in% seq_along(parts)) refuse("There are only ", length(parts), " parts.")
  paste0(
    "Part ", part, " of ", length(parts), ". ",
    if (part < length(parts)) {
      paste0("Before you answer, call `", tool, "` with part ", part + 1, ".")
    },
    "\n\n", parts[part]
  )
}

ask_in_app <- function(now, number, part, tool) {
  form <- jsonlite::toJSON(now$schema, auto_unbox = TRUE, pretty = TRUE)
  paste0(
    "This is for you to answer. Hand in the answer with `answer`, for build ", number,
    " and question ", now$number, ".\n\n",
    one_part(paste0(
      now$text, "\n\nThe answer is a JSON object that fits this schema:\n", form
    ), part, tool)
  )
}

ask_the_person <- function(now, number) {
  choices <- unlist(now$schema$properties$answer$enum)
  paste0(
    "Only the person can decide this. Show them the text between the lines word for word, ",
    "and wait for their reply. Never reply for them.\n\n----\n", now$text, "\n----\n\n",
    if (now$kind == "consent") {
      paste0(
        "If they say yes, call `get_consent` for build ", number, " and question ", now$number,
        ", with that text as `request`. If they say no, call `answer` with ",
        "{\"answer\": \"no\"}."
      )
    } else {
      paste0(
        "Then call `answer` for build ", number, " and question ", now$number,
        ", with {\"answer\": \"...\"}. The answer is ",
        if (length(choices)) paste0("one of: ", paste(choices, collapse = " / "))
        else "what they said, in their own words", "."
      )
    }
  )
}

# The main AI knows the code, so it is told only that a question about checks waits.
send_to_helper <- function(app, number) {
  paste0(
    "The next question is about checks for the numbers. Its author must not know the code, ",
    "so do not read it yourself. ",
    if (app$helper) {
      paste0(
        "Start the agent `packsmith:checker` with only this message: \"Build ", number,
        "\". When it is done, call `next_step`."
      )
    } else {
      paste0(
        "If you can start another agent, let a new one answer: it calls `check_question` for ",
        "build ", number, " and hands in the answer with `answer`. Tell it nothing about the ",
        "code, and tell it not to open any files. When it is done, call `next_step`. If you ",
        "cannot start one, call `check_question` yourself, and write the checks only from ",
        "what it says, not from what you know about the code."
      )
    }
  )
}

at_the_end <- function(now) {
  if (length(now$stopped)) {
    return(paste0(
      "The build stopped, and there is no finished package. Tell the person why:\n\n", now$stopped
    ))
  }
  paste0(
    "The build has ended. Show the person this report word for word:\n\n----\n", now$report,
    "\n----", if (length(now$package)) paste0(
      "\n\nThen ask whether they want to keep or drop the package, and call `keep_or_drop` ",
      "with what they say. Do not change the package yourself: its labels would no longer ",
      "be true."
    )
  )
}

# For the main AI.
describe_step <- function(app, number, part = 1) {
  now <- wait_for(find_build(app, number))
  new <- news(app, number)
  paste(c(
    if (length(new)) c("What packsmith has done since the last step:", new, ""),
    switch(now$state,
      working = "packsmith is still working. Call `next_step` again.",
      ended = at_the_end(now),
      asking = if (now$for_checker) {
        send_to_helper(app, number)
      } else if (now$kind == "ai") {
        ask_in_app(now, number, part, "next_step")
      } else {
        ask_the_person(now, number)
      }
    )
  ), collapse = "\n")
}

# For whoever writes the checks. The next question about checks usually comes within a
# second. If it comes much later, `next_step` asks for a helper again.
describe_check <- function(app, number, part = 1) {
  now <- wait_for(find_build(app, number), getOption("packsmith.helper_wait", 10))
  if (now$state == "asking" && now$for_checker) {
    return(ask_in_app(now, number, part, "check_question"))
  }
  # Without saying so, a helper reports that there was nothing to do, and the main AI
  # thinks that the checks are missing.
  if (checks_handed_in(app, number)) {
    return(paste(
      "The checks for this build are handed in, and there is no other question about them. If",
      "you were started as a helper, your work is done: say only \"The checks are handed in.\"",
      "Otherwise call `next_step`."
    ))
  }
  paste(
    "There is no question about checks yet. If you were started as a helper, say only that.",
    "Otherwise call `next_step`."
  )
}

checks_handed_in <- function(app, number) {
  box <- find_build(app, number)$box
  any(vapply(seq_len(questions_asked(box)), function(i) {
    question_in(box, i)$for_checker && is_answered(box, i)
  }, NA))
}

open_question <- function(app, build, question) {
  now <- where_is(find_build(app, build))
  if (now$state != "asking" || now$number != question) {
    refuse("Question ", question, " is not open. Call `next_step` to see where the build is.")
  }
  now
}

plain_words <- function(text) trimws(gsub("\\s+", " ", text))

# ---- The tools ---------------------------------------------------------------

argument <- function(type, description, ..., needed = TRUE) {
  structure(list(type = type, description = description, ...), needed = needed)
}
build_number <- function() argument("integer", "The number of the build.")
question_number <- function() argument("integer", "The number of the question.")
part_number <- function() {
  argument("integer", "Which part of a long question to show.", needed = FALSE)
}

app_tools <- function() list(
  find_functions = list(
    title = "Find functions",
    description = paste(
      "Search the functions of R packages for psychometrics and related statistics, such as",
      "item response theory, reliability, factor analysis, DIF, equating and scoring. Use it",
      "to find an existing function before anything new is written."
    ),
    arguments = list(
      query = argument("string", "What the function should do, in a few words."),
      n = argument("integer", "How many to show, 10 if left out.", needed = FALSE)
    ),
    annotations = list(readOnlyHint = TRUE, openWorldHint = FALSE),
    run = function(app, query, n = 10) {
      found <- kb_search(query, n = n)
      if (nrow(found) == 0) return("Nothing found. Try other words.")
      also <- attr(found, "also")
      paste(c(
        paste0(found$id, ": ", found$title, ifelse(
          nzchar(found$methods), paste0(" [", gsub("_", " ", found$methods), "]"), ""
        )),
        if (length(also)) paste("See also:", toString(gsub("_", " ", also)))
      ), collapse = "\n")
    }
  ),
  start_package = list(
    title = "Start a package",
    description = paste(
      "Start making an R package with packsmith, when the person wants a package or function",
      "for psychometrics, measurement, surveys or other statistics. packsmith plans it, asks",
      "you for the code, checks the numbers and labels the evidence behind them. Returns the",
      "first step."
    ),
    arguments = list(request = argument(
      "string", "What the person asked for, in their own words, with nothing added."
    )),
    annotations = list(readOnlyHint = FALSE, destructiveHint = FALSE),
    run = function(app, request) {
      app$builds <- c(app$builds, list(start_build(request, app$name, app$helper)))
      number <- length(app$builds)
      paste0("This is build ", number, ".\n\n", describe_step(app, number))
    }
  ),
  next_step = list(
    title = "Next step",
    description = paste(
      "What a build needs next: an answer from you, a decision by the person, or a helper for",
      "the checks. At the end it gives the report. Call it again while packsmith is working."
    ),
    arguments = list(build = build_number(), part = part_number()),
    annotations = list(readOnlyHint = TRUE, openWorldHint = FALSE),
    run = function(app, build, part = 1) describe_step(app, build, part)
  ),
  check_question = list(
    title = "Question about checks",
    description = paste(
      "The open question about checks for the numbers of a package. Only for a helper that has",
      "not seen the code of the package."
    ),
    arguments = list(build = build_number(), part = part_number()),
    annotations = list(readOnlyHint = TRUE, openWorldHint = FALSE),
    meta = list("anthropic/alwaysLoad" = TRUE),
    run = function(app, build, part = 1) describe_check(app, build, part)
  ),
  answer = list(
    title = "Answer a question",
    description = paste(
      "Hand in the answer to a question of a build. Returns the next step, or says why the",
      "answer cannot be used. What the person decides must be what they really said."
    ),
    arguments = list(
      build = build_number(), question = question_number(),
      answer = argument("object", "The answer, in the form that the question asks for.")
    ),
    annotations = list(readOnlyHint = FALSE, destructiveHint = FALSE, openWorldHint = FALSE),
    meta = list("anthropic/alwaysLoad" = TRUE),
    run = function(app, build, question, answer) {
      now <- open_question(app, build, question)
      if (now$kind == "consent" && identical(answer$answer, "yes")) {
        refuse("Only `get_consent` can record this yes.")
      }
      problems <- misfits(answer, now$schema)
      if (length(problems)) {
        refuse("That cannot be used:\n", paste("-", problems, collapse = "\n"),
               "\nHand in the complete answer again.")
      }
      hand_in(find_build(app, build)$box, question, if (now$kind == "ai") answer else answer$answer)
      if (now$for_checker) describe_check(app, build) else describe_step(app, build)
    }
  ),
  # Claude Code puts this one before the person every time, whatever they have allowed.
  get_consent = list(
    title = "Allow this on your computer",
    description = paste(
      "Record that the person allows packsmith to install packages or to run code that does",
      "more than calculate. Only after they have seen the request and said yes."
    ),
    arguments = list(
      build = build_number(), question = question_number(),
      request = argument("string", "What the person allows: the text of the request, word for word.")
    ),
    annotations = list(readOnlyHint = FALSE, destructiveHint = TRUE, openWorldHint = TRUE),
    meta = list("anthropic/requiresUserInteraction" = TRUE),
    run = function(app, build, question, request) {
      now <- open_question(app, build, question)
      if (now$kind != "consent") refuse("This question is answered with `answer`.")
      if (plain_words(request) != plain_words(now$text)) {
        refuse("The request must be this text, word for word:\n\n", now$text)
      }
      hand_in(find_build(app, build)$box, question, "yes")
      describe_step(app, build)
    }
  ),
  keep_or_drop = list(
    title = "Keep or drop a package",
    description = paste(
      "Install a finished package for good, or delete the draft. Only as the person decided",
      "after they saw the report."
    ),
    arguments = list(
      package = argument("string", "The name of the package."),
      decision = argument("string", "What the person decided.", enum = list("keep", "drop"))
    ),
    annotations = list(readOnlyHint = FALSE, destructiveHint = TRUE, openWorldHint = FALSE),
    run = function(app, package, decision) {
      if (decision == "keep") {
        keep_package(package)
      } else if (is_kept(find_made(package))) {
        refuse(package, " is a kept package. The person can delete it in R, with ",
               "`packsmith::drop_package(\"", package, "\")`.")
      } else {
        drop_package(package, ask = FALSE)
      }
      NULL
    }
  )
)

# The form of a tool's arguments, as a JSON schema.
tool_schema <- function(tool) {
  needed <- vapply(tool$arguments, attr, NA, "needed")
  list(
    type = "object",
    properties = lapply(tool$arguments, function(one) structure(one, needed = NULL)),
    required = as.list(names(tool$arguments)[needed])
  )
}

# Run a tool. What it prints must not reach the connection, so it is thrown away, and
# what it reports becomes part of the text.
use_tool <- function(app, name, arguments) {
  tryCatch({
    tool <- app_tools()[[name]]
    if (is.null(tool)) refuse("packsmith has no tool called ", name, ".")
    arguments <- arguments[names(arguments) %in% names(tool$arguments)]
    for (one in names(arguments)) {
      if (tool$arguments[[one]]$type == "object" && is.character(arguments[[one]])) {
        arguments[[one]] <- tryCatch(
          jsonlite::parse_json(arguments[[one]]),
          error = function(e) refuse("The answer is not valid JSON: ", conditionMessage(e))
        )
      }
    }
    problems <- misfits(arguments, tool_schema(tool))
    if (length(problems)) refuse(paste(problems, collapse = "\n"))
    said <- character()
    utils::capture.output(text <- withCallingHandlers(
      do.call(tool$run, c(list(app), arguments)),
      message = function(m) {
        said <<- c(said, trimws(conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    ))
    list(text = paste(c(said, text), collapse = "\n"), failed = FALSE)
  }, error = function(e) list(text = conditionMessage(e), failed = TRUE))
}
