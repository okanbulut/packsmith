risky_calls <- c(
  system = "runs a system command", system2 = "runs a system command",
  shell = "runs a system command", shell.exec = "runs a system command",
  pipe = "runs a system command", dyn.load = "loads compiled code",
  unlink = "deletes files", file.remove = "deletes files",
  remove.packages = "deletes installed packages",
  file.rename = "moves files", setwd = "changes the working directory",
  file.create = "writes files", file.copy = "writes files",
  file.append = "writes files", file.symlink = "writes files",
  file.link = "writes files", dir.create = "writes files",
  file = "opens a file", gzfile = "opens a file", write = "writes files",
  save = "writes files", save.image = "writes files", saveRDS = "writes files",
  dump = "writes files", sink = "writes files", ggsave = "writes files",
  download.file = "uses the internet", url = "uses the internet",
  socketConnection = "uses the internet",
  install.packages = "installs packages", source = "runs code from a file",
  Sys.setenv = "changes system settings", readRenviron = "reads your saved settings",
  quit = "ends the R session", q = "ends the R session"
)

risky_packages <- c(
  processx = "runs system commands", callr = "starts other R sessions",
  sys = "runs system commands", fs = "changes files",
  httr = "uses the internet", httr2 = "uses the internet",
  curl = "uses the internet", RCurl = "uses the internet"
)

# These print unless they are given a file. The name of that argument, and
# whether it can also be given by position.
print_or_write <- c(
  cat = "file", writeLines = "con", write.csv = "file", write.csv2 = "file",
  write.table = "file", dput = "file"
)
file_by_position <- setdiff(names(print_or_write), "cat")

# These draw to a file unless the file is NULL.
devices <- c("pdf", "png", "jpeg", "tiff", "bmp", "svg", "postscript", "cairo_pdf")

# Names too ordinary to flag unless they are being called.
ordinary_names <- c(
  "url", "source", "shell", "pipe", "q", "quit", "file", "write", "save", "dump",
  "sink", "system"
)

# Functions that turn a piece of text into a function to call.
indirect_calls <- c(
  "do.call", "match.fun", "get", "get0", "mget", "getFunction",
  "getExportedValue", "getFromNamespace", "lapply", "sapply", "vapply",
  "mapply", "Map", "Reduce", "Filter", "outer", "apply", "tapply", "rapply"
)

# Help comments may contain these. Some others, such as @eval, run code.
help_tags <- c(
  "title", "description", "details", "param", "return", "returns", "examples",
  "export", "noRd", "references", "seealso", "section", "note", "author",
  "keywords", "concept", "family", "rdname", "name", "source", "format"
)

# Find code that deletes files, runs commands, uses the internet or evaluates
# text as code. Works on parsed code, so comments and messages do not count.
# This catches accidents and obvious problems. It is not a security barrier.
scan_code <- function(files) {
  found <- lapply(files, scan_file)
  out <- do.call(rbind, found)
  if (is.null(out)) {
    out <- data.frame(
      file = character(), line = integer(), call = character(), reason = character(),
      code = character(), path = character()
    )
  }
  rownames(out) <- NULL
  # Identifies exactly what was scanned, so that a yes covers nothing else.
  attr(out, "scanned") <- unlist(lapply(files, readLines, warn = FALSE))
  out
}

scan_file <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  out <- rbind(scan_text(lines), scan_help(lines))
  out <- out[order(out$line), ]
  cbind(
    data.frame(file = rep(basename(file), nrow(out))), out,
    path = rep(normalizePath(file, "/"), nrow(out))
  )
}

finding <- function(line, call, reason, code) {
  data.frame(line = line, call = call, reason = reason, code = code)
}

# R runs the examples in help comments, and some tags run code while the help is
# being made.
scan_help <- function(lines) {
  help <- grepl("^\\s*#+'", lines)
  text <- ifelse(help, sub("^\\s*#+' ?", "", lines), "")
  tag <- ifelse(grepl("^\\s*@[A-Za-z]", text), sub("^\\s*@([A-Za-z]+).*", "\\1", text), NA)
  bad <- which(
    (!is.na(tag) & !tag %in% help_tags) |
      grepl("`r[ {]|\\{r[ ,}]|\\\\Sexpr", text)
  )
  out <- finding(
    bad, ifelse(is.na(tag[bad]), "inline code", paste0("@", tag[bad])),
    rep("may run code while the help page is made", length(bad)), trimws(lines[bad])
  )

  # Every line belongs to the last tag before it in the same block.
  block <- cumsum(!help)
  current <- NA
  in_examples <- vapply(seq_along(lines), function(i) {
    if (i == 1 || block[i] != block[i - 1]) current <<- NA
    if (!is.na(tag[i])) current <<- tag[i]
    help[i] && identical(current, "examples")
  }, NA)
  if (!any(in_examples)) return(out)
  code <- ifelse(in_examples, sub("^\\s*@examples", "", text), "")
  code <- gsub("\\\\(dontrun|donttest|dontshow|testonly|dontdiff)\\s*\\{", "{", code)
  code <- gsub("\\\\([%\\\\])", "\\1", code)
  found <- tryCatch(scan_text(code), error = function(e) {
    finding(which(in_examples)[1], "@examples", "cannot be read, so was not checked",
            trimws(lines[in_examples][1]))
  })
  rbind(out, found)
}

# Whether a call to a function that can print or write is writing.
writes_file <- function(name, call, piped) {
  call <- tryCatch(str2lang(call), error = function(e) NULL)
  if (!is.call(call)) return(FALSE)
  named <- names(as.list(call))[-1] %||% rep("", length(call) - 1)
  if (name %in% devices) return(!(length(call) > 1 && is.null(call[[2]])))
  by_position <- name %in% file_by_position && sum(named == "") + piped >= 2
  by_position || print_or_write[[name]] %in% named
}

scan_text <- function(lines) {
  tokens <- utils::getParseData(parse(text = lines, keep.source = TRUE), includeText = TRUE)
  if (is.null(tokens)) return(finding(integer(), character(), character(), character()))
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
  call_text <- function(id) {
    whole <- parent_of(parent_of(id))
    text <- tokens$text[match(whole, tokens$id)]
    if (is.na(text)) tokens$text[match(id, tokens$id)] else text
  }
  is_piped <- function(id) {
    beside <- tokens$token[tokens$parent == parent_of(parent_of(parent_of(id)))]
    any(beside %in% c("PIPE", "SPECIAL"))
  }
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
  maybe <- which((called | passed) & leaf$name %in% c(names(print_or_write), devices))
  writing <- vapply(maybe, function(i) {
    if (!called[i]) return(any(grepl("\\b(file|con)\\s*=", call_text(leaf$id[i]))))
    writes_file(leaf$name[i], call_text(leaf$id[i]), is_piped(leaf$id[i]))
  }, NA)
  reason[maybe[writing]] <- "writes files"
  hit <- leaf$token == "SYMBOL_PACKAGE" & leaf$name %in% names(risky_packages)
  reason[hit] <- risky_packages[leaf$name[hit]]
  hit <- is_text & grepl("^(https?|ftp)://", leaf$name)
  reason[hit] <- "uses the internet"
  makes_code <- leaf$name %in% c("parse", "str2lang", "str2expression")
  if (any((called | passed) & leaf$name %in% c("eval", "evalq"))) {
    reason[(called | passed) & makes_code] <- "evaluates text as code"
  }

  flagged <- which(!is.na(reason))
  finding(
    leaf$line1[flagged], leaf$name[flagged], reason[flagged],
    vapply(leaf$id[flagged], call_text, "")
  )
}
