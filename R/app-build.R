# Building a package inside an AI app, such as Claude Code or Codex. packsmith makes no
# AI calls there. The build runs in an R process of its own, writes every question to a
# folder, and waits for the answer. The tools in app-tools.R show the questions to the
# app and hand in what it answers.

# ---- The form of an answer ---------------------------------------------------

# The type that ellmer would send to an AI service, as a JSON schema.
as_schema <- function(type) {
  about <- if (length(type@description)) list(description = type@description)
  if (inherits(type, "ellmer::TypeObject")) {
    needed <- vapply(type@properties, function(one) one@required, NA)
    c(list(type = "object"), about, list(
      properties = lapply(type@properties, as_schema),
      required = as.list(names(type@properties)[needed])
    ))
  } else if (inherits(type, "ellmer::TypeArray")) {
    c(list(type = "array"), about, list(items = as_schema(type@items)))
  } else if (inherits(type, "ellmer::TypeEnum")) {
    c(list(type = "string"), about, list(enum = as.list(type@values)))
  } else {
    c(list(type = type@type), about)
  }
}

# What does not fit the schema, in words that the AI can act on.
misfits <- function(value, schema, where = "") {
  here <- if (nzchar(where)) paste0("`", where, "`") else "The answer"
  is_array <- is.list(value) && is.null(names(value))
  switch(schema$type,
    object = {
      if (!is.list(value) || (length(value) && is_array)) {
        return(paste(here, "must be a JSON object."))
      }
      unlist(lapply(names(schema$properties), function(name) {
        inside <- if (nzchar(where)) paste0(where, "$", name) else name
        if (is.null(value[[name]])) {
          if (name %in% unlist(schema$required)) paste0("`", inside, "` is missing.")
        } else {
          misfits(value[[name]], schema$properties[[name]], inside)
        }
      }))
    },
    array = {
      if (!is_array) return(paste(here, "must be a list."))
      unlist(lapply(seq_along(value), function(i) {
        misfits(value[[i]], schema$items, paste0(where, "[", i, "]"))
      }))
    },
    string = {
      if (!is.character(value) || length(value) != 1) {
        paste(here, "must be a text.")
      } else if (length(schema$enum) && !value %in% unlist(schema$enum)) {
        paste0(here, " must be one of: ", toString(unlist(schema$enum)), ".")
      }
    },
    boolean = if (!isTRUE(value) && !isFALSE(value)) paste(here, "must be true or false."),
    if (!is.numeric(value) || length(value) != 1) paste(here, "must be a number.")
  )
}

# ---- Passing questions on ----------------------------------------------------

box_file <- function(box, what, number) file.path(box, sprintf("%s-%03d.json", what, number))

# The file gets its name last, so that nobody reads half of it.
write_note <- function(value, path) {
  part <- paste0(path, ".part")
  jsonlite::write_json(value, part, auto_unbox = TRUE, null = "null", digits = NA)
  file.rename(part, path)
}

questions_asked <- function(box) length(list.files(box, "^question-.*json$"))
question_in <- function(box, number) jsonlite::read_json(box_file(box, "question", number))
is_answered <- function(box, number) file.exists(box_file(box, "answer", number))
hand_in <- function(box, number, answer) {
  write_note(list(answer = answer), box_file(box, "answer", number))
}

# Ask, and wait for the answer. Several steps of a build carry on after an error. They
# must not carry on when nobody is there, so this is not an error.
pass_on <- function(box, question) {
  number <- questions_asked(box) + 1
  write_note(question, box_file(box, "question", number))
  asked <- Sys.time()
  while (!is_answered(box, number)) {
    waited <- as.numeric(difftime(Sys.time(), asked, units = "secs"))
    if (waited >= getOption("packsmith.patience", 3600) || !dir.exists(box)) {
      why <- "Nobody answered packsmith's question for an hour, so the build stopped."
      signalCondition(structure(
        class = c("packsmith_left_alone", "condition"), list(message = why, call = NULL)
      ))
      stop(why)
    }
    Sys.sleep(0.2)
  }
  jsonlite::read_json(box_file(box, "answer", number))$answer
}

# Takes the place of an ellmer chat. Another helper may answer the next question about
# checks, so what was said before comes with it.
relay_chat <- function(box, role = "main") {
  before <- list()
  list(
    clone = function(...) relay_chat(box, role),
    set_role = function(new) role <<- new,
    set_turns = function(turns) before <<- list(),
    chat_structured = function(ask, type, ...) {
      said <- vapply(before, function(turn) paste0(
        "You were asked:\n\n", turn$ask, "\n\nYou answered:\n\n",
        jsonlite::toJSON(turn$reply, auto_unbox = TRUE, null = "null", digits = NA), "\n\n"
      ), "")
      for_checker <- role == "checks"
      reply <- pass_on(box, list(
        kind = "ai", for_checker = for_checker, schema = as_schema(type),
        text = paste0(c(if (for_checker && length(said)) c(said, "Now:\n\n"), ask), collapse = "")
      ))
      before <<- c(before, list(list(ask = ask, reply = reply)))
      reply
    }
  )
}

# Until the calling function ends, questions for the person go to the app.
local_person_in <- function(box, env = parent.frame()) {
  session$person <- function(question, choices = NULL, shown = NULL, consent = FALSE) {
    answer <- list(type = "string")
    if (length(choices)) answer$enum <- as.list(choices)
    pass_on(box, list(
      kind = if (consent) "consent" else "person", for_checker = FALSE,
      text = paste(c(shown, question), collapse = "\n"),
      schema = list(type = "object", properties = list(answer = answer), required = list("answer"))
    ))
  }
  withr::defer(session$person <- NULL, envir = env)
}

# ---- The build ---------------------------------------------------------------

# The value of some code, or the reason why it stopped.
ending <- function(code) {
  stopped <- function(e) list(stopped = conditionMessage(e))
  tryCatch(list(value = code), packsmith_left_alone = stopped, error = stopped)
}

made_in <- function(app, helper) {
  paste0("Made in ", app, ". ", if (helper) {
    "The checks were meant for a helper that cannot open the code. packsmith cannot see
     who really wrote them."
  } else {
    "The author of the checks may have seen the code."
  }) |> gsub(pattern = "\\s+", replacement = " ")
}

# Runs in the R process of the build.
run_build <- function(request, box, app, helper) {
  options(cli.num_colors = 1L)
  local_person_in(box)
  end <- ending({
    built <- withCallingHandlers(
      build_package(request, relay_chat(box), ask = TRUE),
      message = function(m) {
        said <- sub("\n*$", "\n", conditionMessage(m))
        cat(said, file = file.path(box, "progress.log"), append = TRUE)
      }
    )
    if (is.null(built)) {
      list(report = "Cancelled. Nothing was built.")
    } else {
      write_marker(built$path, made_in = app, checks_by_helper = helper)
      said <- utils::capture.output(
        report(built$plan, built$done, built$started, built$path), type = "message"
      )
      list(
        package = built$plan$name,
        report = paste(c(said, "", made_in(app, helper)), collapse = "\n")
      )
    }
  })
  write_note(end$value %||% end, file.path(box, "end.json"))
}

start_build <- function(request, app, helper) {
  box <- tempfile("build")
  dir.create(box)
  process <- callr::r_bg(
    function(...) get("run_build", asNamespace("packsmith"))(...),
    list(request, box, app, helper), libpath = .libPaths(), user_profile = FALSE,
    stdout = file.path(box, "output.log"), stderr = "2>&1"
  )
  list(process = process, box = box)
}
