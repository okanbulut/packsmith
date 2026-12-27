ai_keys <- c(
  anthropic = "ANTHROPIC_API_KEY",
  openai = "OPENAI_API_KEY",
  google_gemini = "GOOGLE_API_KEY"
)

# Turn what the user gave us into an ellmer chat.
get_chat <- function(chat = NULL) {
  chat <- chat %||% getOption("packsmith.chat")
  if (is.null(chat)) {
    ready <- names(ai_keys)[nzchar(Sys.getenv(ai_keys))]
    if (length(ready) == 0) {
      cli::cli_abort(c(
        "Building a package needs an AI model, and none is set up.",
        i = "Set one of {.envvar {ai_keys}}, or choose a model with
             {.code options(packsmith.chat = \"openai\")}.",
        i = "A free local model works too: {.code options(packsmith.chat =
             \"ollama/<model>\")}.",
        i = "{.fn kb_search} works without any of this."
      ))
    }
    chat <- ready[1]
    cli::cli_inform(c(i = "Using {.val {chat}}, because its key is set."))
  }
  if (is.character(chat) && length(chat) == 1) {
    key <- ai_keys[sub("/.*", "", chat)]
    if (!is.na(key) && !nzchar(Sys.getenv(key))) {
      cli::cli_abort(c(
        "{.val {chat}} needs a key, and {.envvar {key}} is not set.",
        i = "Set it with {.code Sys.setenv()} or in your {.file .Renviron}."
      ))
    }
    chat <- ellmer::chat(chat, echo = "none")
  }
  if (!is.function(tryCatch(chat$chat_structured, error = function(e) NULL))) {
    cli::cli_abort("{.arg chat} must be an ellmer chat, or a name such as {.val openai}.")
  }
  chat
}

# The same model with an empty conversation.
fresh_chat <- function(chat) {
  chat <- chat$clone()
  chat$set_turns(list())
  chat
}

# Fill in a prompt from inst/prompts: {{name}} becomes the value given.
prompt <- function(file, ...) {
  path <- system.file("prompts", file, package = "packsmith", mustWork = TRUE)
  text <- paste(readLines(path, encoding = "UTF-8"), collapse = "\n")
  values <- list(...)
  for (name in names(values)) {
    text <- gsub(paste0("{{", name, "}}"), values[[name]], text, fixed = TRUE)
  }
  text
}

# A model on this computer can need many minutes for one reply. ellmer gives up
# after five, unless the person chose another limit.
allow_time <- function(chat) {
  url <- tryCatch(attr(chat$get_provider(), "base_url"), error = function(e) NULL)
  local <- grepl("^https?://(localhost|127\\.0\\.0\\.1|0\\.0\\.0\\.0|\\[::1\\])([:/]|$)", url %||% "")
  limit <- getOption("ellmer_timeout_s")
  options(ellmer_timeout_s = if (is.null(limit) && local) 3600 else limit)
}

# Say what to do about the two problems that other models and services often have.
explain_refusal <- function(e) {
  said <- conditionMessage(e)
  if (grepl("context (size|length|window)|maximum context|too many tokens", said, ignore.case = TRUE)) {
    abort_with(
      "The request does not fit into the space this model has for a conversation.", said,
      i = "packsmith needs about 32,000 tokens. Ollama gives a model far less by
           default: set {.envvar OLLAMA_CONTEXT_LENGTH} to 32768 and restart Ollama."
    )
  }
  if (grepl("lexical error|parse error|response_format|json_schema", said, ignore.case = TRUE)) {
    abort_with(
      "This model did not reply in the form that packsmith needs.", said,
      i = "Choose a model and a service that support structured output (JSON schema)."
    )
  }
  stop(e)
}

# Ask for a structured reply, trying again if the service has a passing problem.
ask_ai <- function(chat, ask, type) {
  before <- allow_time(chat)
  on.exit(options(before))
  passing <- function(e) {
    inherits(e, "httr2_failure") ||
      (inherits(e, "httr2_http") && isTRUE(e$status >= 500))
  }
  for (attempt in 1:4) {
    reply <- tryCatch(
      list(value = chat$chat_structured(ask, type = type, convert = FALSE)),
      error = identity
    )
    if (!inherits(reply, "error")) return(reply$value)
    if (!passing(reply)) explain_refusal(reply)
    if (attempt < 4) {
      cli::cli_inform(c("!" = "The AI service did not respond. Trying again."))
      Sys.sleep(getOption("packsmith.wait", 2) * 2^attempt)
    }
  }
  abort_with(
    "The AI service is not responding, so the build stopped.",
    conditionMessage(reply), i = "Check your internet connection, or try again later."
  )
}

# Ask until the reply has no problems. The first correction continues the
# conversation; the last try starts it afresh, which clears up odd replies.
# `read` turns the reply into the value wanted, and `problems_in` lists what is
# wrong with it, in words the AI can act on.
ask_until_usable <- function(chat, ask, type, read, problems_in, failure,
                             hint = character(), tries = 3, partly = NULL) {
  first <- ask
  for (attempt in seq_len(tries)) {
    if (attempt == 3) {
      chat$set_turns(list())
      ask <- first
    }
    value <- read(ask_ai(chat, ask, type))
    problems <- problems_in(value)
    if (length(problems) == 0) return(value)
    ask <- paste0(
      "That cannot be used:\n", paste("-", problems, collapse = "\n"),
      "\nGive the complete reply again with these problems fixed."
    )
  }
  if (!is.null(partly) && !is.null(value <- partly())) return(value)
  abort_with(failure, problems, hint)
}
