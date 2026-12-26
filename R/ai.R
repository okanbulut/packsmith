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
