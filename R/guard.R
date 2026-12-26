risky_calls <- c(
  system = "runs a system command", system2 = "runs a system command",
  shell = "runs a system command", shell.exec = "runs a system command",
  pipe = "runs a system command", dyn.load = "loads compiled code",
  unlink = "deletes files", file.remove = "deletes files",
  file.rename = "moves files", setwd = "changes the working directory",
  download.file = "uses the internet", url = "uses the internet",
  socketConnection = "uses the internet",
  install.packages = "installs packages", source = "runs code from a file",
  Sys.setenv = "changes system settings", quit = "ends the R session",
  q = "ends the R session"
)

risky_packages <- c(
  processx = "runs system commands", callr = "starts other R sessions",
  httr = "uses the internet", httr2 = "uses the internet",
  curl = "uses the internet"
)

# Names too ordinary to flag unless they are being called.
ordinary_names <- c("url", "source", "shell", "pipe", "q", "quit")

# Functions that turn a piece of text into a function to call.
indirect_calls <- c(
  "do.call", "match.fun", "get", "get0", "mget", "getFunction",
  "getExportedValue", "getFromNamespace"
)

# Find code that deletes files, runs commands, uses the internet or evaluates
# text as code. Works on parsed code, so comments and messages do not count.
# This catches accidents and obvious problems. It is not a security barrier.
scan_code <- function(files) {
  found <- lapply(files, scan_file)
  out <- do.call(rbind, found)
  if (is.null(out)) {
    out <- data.frame(
      file = character(), line = integer(), call = character(), reason = character()
    )
  }
  rownames(out) <- NULL
  out
}

scan_file <- function(file) {
  tokens <- utils::getParseData(parse(file, keep.source = TRUE), includeText = TRUE)
  if (is.null(tokens)) return(NULL)
  tokens <- tokens[order(tokens$line1, tokens$col1, -tokens$line2, -tokens$col2), ]
  leaf <- tokens[tokens$terminal, ]
  leaf$name <- gsub("^[`'\"]|[`'\"]$", "", leaf$text)
  before <- c("", utils::head(leaf$token, -1))
  after <- c(utils::tail(leaf$token, -1), "")

  is_text <- leaf$token == "STR_CONST"
  called <- leaf$token == "SYMBOL_FUNCTION_CALL" | (is_text & after == "'('")
  passed <- leaf$token == "SYMBOL" & !before %in% c("'$'", "'@'") &
    !leaf$name %in% ordinary_names

  # Text inside do.call("unlink", ...) and similar names a function.
  parent_of <- function(id) tokens$parent[match(id, tokens$id)]
  caller <- function(id) {
    call <- parent_of(parent_of(id))
    first <- tokens$id[tokens$parent == call][1]
    name <- tokens$text[tokens$parent == first & tokens$token == "SYMBOL_FUNCTION_CALL"]
    if (length(name)) name[1] else ""
  }
  indirect <- is_text
  indirect[is_text] <- vapply(leaf$id[is_text], caller, "") %in% indirect_calls

  reason <- rep(NA_character_, nrow(leaf))
  hit <- (called | passed | indirect) & leaf$name %in% names(risky_calls)
  reason[hit] <- risky_calls[leaf$name[hit]]
  hit <- leaf$token == "SYMBOL_PACKAGE" & leaf$name %in% names(risky_packages)
  reason[hit] <- risky_packages[leaf$name[hit]]
  hit <- is_text & grepl("^(https?|ftp)://", leaf$name)
  reason[hit] <- "uses the internet"
  makes_code <- leaf$name %in% c("parse", "str2lang", "str2expression")
  if (any((called | passed) & leaf$name %in% c("eval", "evalq"))) {
    reason[(called | passed) & makes_code] <- "evaluates text as code"
  }

  flagged <- leaf[!is.na(reason), ]
  data.frame(
    file = rep(basename(file), nrow(flagged)), line = flagged$line1,
    call = flagged$name, reason = reason[!is.na(reason)]
  )
}
