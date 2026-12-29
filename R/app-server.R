# The connection to an AI app. The app starts R and talks to it through the Model Context
# Protocol (MCP): one JSON message on each line, in both directions. Only the part of the
# protocol that tools need is here.

mcp_versions <- c("2024-11-05", "2025-03-26", "2025-06-18", "2025-11-25")

server_instructions <- function() {
  paste(readLines(
    system.file("prompts", "app.md", package = "packsmith", mustWork = TRUE), encoding = "UTF-8"
  ), collapse = "\n")
}

# The reply to one message, as a line of JSON. NULL if the message needs none.
respond <- function(app, line) {
  if (!nzchar(trimws(line))) return(NULL)
  send <- function(id, ...) {
    as.character(jsonlite::toJSON(
      list(jsonrpc = "2.0", id = id, ...), auto_unbox = TRUE, null = "null", digits = NA
    ))
  }
  message <- tryCatch(jsonlite::parse_json(line), error = function(e) NULL)
  if (is.null(message)) {
    return(send(NULL, error = list(code = -32700, message = "This is not valid JSON.")))
  }
  if (is.null(message$method) || is.null(message$id)) return(NULL)
  params <- message$params
  nothing <- structure(list(), names = character())
  switch(message$method,
    initialize = {
      app$name <- app_name(params$clientInfo)
      version <- params$protocolVersion %||% ""
      send(message$id, result = list(
        protocolVersion = if (version %in% mcp_versions) version else utils::tail(mcp_versions, 1),
        capabilities = list(tools = nothing),
        serverInfo = list(
          name = "packsmith", version = as.character(utils::packageVersion("packsmith"))
        ),
        instructions = server_instructions()
      ))
    },
    ping = send(message$id, result = nothing),
    `tools/list` = {
      tools <- app_tools()
      send(message$id, result = list(tools = unname(Map(function(name, tool) {
        c(
          list(name = name), tool[c("title", "description")],
          list(inputSchema = tool_schema(tool), annotations = tool$annotations),
          if (length(tool$meta)) list(`_meta` = tool$meta)
        )
      }, names(tools), tools))))
    },
    `tools/call` = {
      done <- use_tool(app, params$name %||% "", params$arguments)
      send(message$id, result = list(
        content = list(list(type = "text", text = done$text)), isError = done$failed
      ))
    },
    send(message$id, error = list(code = -32601, message = "packsmith does not know this method."))
  )
}

app_name <- function(client) {
  known <- c("claude-code" = "Claude Code", "codex-mcp-client" = "Codex")
  name <- client$name %||% "an AI app"
  if (name %in% names(known)) known[[name]] else client$title %||% name
}

# An app may start R without any settings for the language. Names and texts that are not
# English would then be damaged.
use_utf8 <- function() {
  if (l10n_info()[["UTF-8"]]) return(invisible())
  for (name in c("C.UTF-8", "en_US.UTF-8", "UTF-8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", name)))) {
      Sys.unsetenv("LC_ALL")
      Sys.setenv(LC_CTYPE = name)
      return(invisible())
    }
  }
}

#' Use packsmith inside Claude Code or Codex
#'
#' In these apps you ask for a package in the chat, and the app's own AI plans it, writes the
#' code and writes the checks. packsmith leads the build, runs the checks and gives the
#' labels, as [make_package()] does. It makes no AI calls itself, so you need no key. The
#' work counts towards the usage limits of your plan with the app.
#'
#' `connect_app()` shows what to paste, once, to connect packsmith to the app. It changes
#' nothing itself. The app then starts `packsmith_server()` whenever it needs it. You never
#' call that function yourself.
#'
#' You decide about the plan, and about installing packages and running code that does more
#' than calculate. Claude Code shows you each request for the last two itself. For Codex,
#' the lines from `connect_app()` ask it to do the same.
#'
#' How far to trust the checks: in Claude Code, a separate helper writes them. It has only
#' two of packsmith's tools and cannot open files, so it does not see the code. Codex cannot
#' limit a helper in this way, so the author of the checks may have seen the code, and the
#' report says so. packsmith cannot see who answers its questions.
#'
#' @param app Which app to connect: `"claude"` for Claude Code, or `"codex"` for Codex.
#' @param helper Whether the app has packsmith's helper for the checks. The lines from
#'   `connect_app()` set this.
#' @return Nothing. `connect_app()` prints the lines to paste.
#' @export
#' @examples
#' connect_app("codex")
connect_app <- function(app = c("claude", "codex")) {
  app <- match.arg(app)
  if (!file.exists(kb_path())) {
    cli::cli_inform(c("!" = "Build the knowledge base first, once: {.run packsmith::kb_build()}"))
  }
  if (app == "claude") {
    cli::cli_inform("Paste this line into a terminal. It needs Claude Code 2.1.275 or later:")
    cat("", "claude plugin install packsmith --marketplace okanbulut/packsmith", "", sep = "\n")
    if (!same_file(rscript_found(), rscript())) {
      windows <- .Platform$OS.type == "windows"
      cli::cli_inform(if (windows) {
        "Claude Code would not find this R by itself. Paste this line as well:"
      } else {
        "Claude Code would not find this R by itself. Add this line to the file
         {.file ~/.zshrc} or {.file ~/.bashrc}:"
      })
      cat("", sprintf(
        if (windows) "setx PACKSMITH_RSCRIPT \"%s\"" else "export PACKSMITH_RSCRIPT=\"%s\"",
        rscript()
      ), "", sep = "\n")
    }
    cli::cli_inform("Then open a new terminal, start {.code claude}, and ask for a package.")
  } else {
    cli::cli_inform("Paste these lines at the end of the file {.file ~/.codex/config.toml}:")
    cat("", "[mcp_servers.packsmith]", sprintf("command = \"%s\"", rscript()),
        "args = [\"--no-init-file\", \"-e\", \"packsmith::packsmith_server()\"]",
        "startup_timeout_sec = 60", "",
        "[mcp_servers.packsmith.tools.get_consent]", "approval_mode = \"prompt\"", "", sep = "\n")
    cli::cli_inform("Then start Codex again, and ask for a package.")
  }
  invisible()
}

rscript <- function() {
  name <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  normalizePath(file.path(R.home("bin"), name), "/", mustWork = FALSE)
}
rscript_found <- function() unname(Sys.which("Rscript"))
same_file <- function(a, b) {
  nzchar(a) && normalizePath(a, "/", mustWork = FALSE) == normalizePath(b, "/", mustWork = FALSE)
}

#' @rdname connect_app
#' @export
packsmith_server <- function(helper = FALSE) {
  if (interactive()) {
    cli::cli_abort(c(
      "An AI app starts this function. You do not call it yourself.",
      i = "Use {.run packsmith::connect_app()} to connect an app."
    ))
  }
  options(cli.num_colors = 1L)
  use_utf8()
  app <- new_app(helper)
  input <- file("stdin", "r")
  on.exit({
    close(input)
    for (build in app$builds) build$process$kill_tree()
  })
  while (length(line <- readLines(input, n = 1, warn = FALSE, encoding = "UTF-8"))) {
    reply <- respond(app, line)
    if (!is.null(reply)) {
      writeLines(reply, stdout(), useBytes = TRUE)
      flush(stdout())
    }
  }
  invisible()
}
