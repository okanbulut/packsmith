marker_file <- ".packsmith"

read_marker <- function(path) {
  file <- file.path(path, marker_file)
  if (!file.exists(file)) return(NULL)
  jsonlite::read_json(file, simplifyVector = TRUE)
}

write_marker <- function(path, ...) {
  marker <- read_marker(path) %||% list()
  new <- list(...)
  marker[names(new)] <- new
  jsonlite::write_json(
    marker, file.path(path, marker_file), auto_unbox = TRUE, pretty = TRUE,
    null = "null"
  )
}

planned_uses <- function(plan) {
  unique(as.character(unlist(lapply(plan$functions, function(f) f$uses))))
}

planned_comparisons <- function(plan) {
  unique(as.character(unlist(lapply(plan$checks, function(check) check$against))))
}

exports <- function(package) {
  tryCatch(getNamespaceExports(package), error = function(e) character())
}

# Packages the plan needs that are not installed. Stops if an installed package
# is too old (or too new) to have a function the plan relies on.
check_installed <- function(plan) {
  ids <- setdiff(c(planned_uses(plan), planned_comparisons(plan)), "")
  part <- split_ids(ids)
  installed <- nzchar(vapply(part$package, function(p) system.file(package = p), ""))
  for (i in which(installed)) {
    if (!part$name[i] %in% exports(part$package[i])) {
      cli::cli_abort(c(
        "The installed version of {.pkg {part$package[i]}} has no function
         {.fn {part$name[i]}}, which the plan relies on.",
        i = "Update it with {.code install.packages(\"{part$package[i]}\")} and try again."
      ))
    }
  }
  unique(part$package[!installed])
}

plan_as_text <- function(plan) {
  keep <- plan[c("name", "title", "description", "functions", "checks")]
  as.character(jsonlite::toJSON(keep, auto_unbox = TRUE, pretty = TRUE, null = "null"))
}

help_as_text <- function(plan, ids = names(plan$help)) {
  text <- plan$help[intersect(ids, names(plan$help))]
  if (length(text) == 0) return("(none)")
  paste0("### ", names(text), "\n", unlist(text), collapse = "\n\n")
}

code_type <- function() {
  ellmer::type_object(functions = ellmer::type_array(ellmer::type_object(
    name = ellmer::type_string("Name of the planned function."),
    code = ellmer::type_string("R code with roxygen2 comments, without code fences.")
  )))
}

strip_fences <- function(code) {
  gsub("^\\s*```[a-zA-Z]*\\s*\n|\n\\s*```\\s*$", "", code)
}

# The package::function pairs used in some code, without running it.
used_functions <- function(code) {
  tokens <- utils::getParseData(parse(text = code, keep.source = TRUE))
  tokens <- tokens[tokens$terminal, ]
  at <- which(tokens$token == "SYMBOL_PACKAGE")
  data.frame(
    package = tokens$text[at],
    name = gsub("`", "", tokens$text[at + 2]),
    internal = tokens$token[at + 1] == "NS_GET_INT"
  ) |> unique()
}

# Names that some code defines at its top level.
defined_names <- function(code) {
  unlist(lapply(as.list(parse(text = code)), function(e) {
    if (is.call(e) && as.character(e[[1]])[1] %in% c("<-", "=")) as.character(e[[2]])[1]
  }))
}

# Everything wrong with the code for one function, in words the AI can act on.
code_problems <- function(name, code, plan) {
  parsed <- tryCatch(parse(text = code), error = identity)
  if (inherits(parsed, "error")) {
    return(sprintf("The code for %s() is not valid R: %s", name, conditionMessage(parsed)))
  }
  problems <- character()
  add <- function(...) problems <<- c(problems, sprintf(...))
  if (!name %in% defined_names(code)) add("The code does not define %s().", name)
  if (any(all.names(parsed) %in% c("library", "require", "requireNamespace", "attachNamespace"))) {
    add("The code for %s() uses library() or require(). Use package::function() instead.", name)
  }
  used <- used_functions(code)
  base <- base_packages()
  for (i in seq_len(nrow(used))) {
    id <- paste0(used$package[i], "::", used$name[i])
    if (used$internal[i]) {
      add("%s() uses the private function %s. Use exported functions only.", name, id)
    } else if (!used$name[i] %in% exports(used$package[i])) {
      add("%s() uses %s, which does not exist.", name, id)
    } else if (!id %in% planned_uses(plan) && !used$package[i] %in% c(base, "ggplot2")) {
      add("%s() uses %s, which is not in the plan.", name, id)
    }
  }
  problems
}

files_problems <- function(files, plan) {
  planned <- vapply(plan$functions, function(f) f$name, "")
  reused <- Filter(function(id) {
    !split_ids(id)$package %in% base_packages()
  }, planned_uses(plan))
  valid <- Filter(function(code) !inherits(try(parse(text = code), TRUE), "try-error"), files)
  called <- unlist(lapply(valid, function(code) {
    used <- used_functions(code)
    paste0(used$package, "::", used$name)
  }))
  c(
    if (length(valid) == length(files)) {
      sprintf("The plan reuses %s(), but the code does not.", setdiff(reused, called))
    },
    sprintf("There is no code for %s().", setdiff(planned, names(files))),
    unlist(Map(function(name, code) code_problems(name, code, plan), names(files), files))
  )
}

# Ask for code, check it against the plan, and allow one correction. `current`
# holds the code so far, for functions the AI leaves unchanged.
ask_for_code <- function(chat, ask, plan, current = list()) {
  for (attempt in 1:2) {
    reply <- chat$chat_structured(ask, type = code_type(), convert = FALSE)
    files <- lapply(reply$functions, function(f) strip_fences(f$code))
    names(files) <- sub("\\(.*", "", vapply(reply$functions, function(f) f$name, ""))
    planned <- vapply(plan$functions, function(f) f$name, "")
    files <- replace_all(current, files[names(files) %in% planned])
    problems <- files_problems(files, plan)
    if (length(problems) == 0) return(files)
    ask <- paste0(
      "That code cannot be used:\n", paste("-", problems, collapse = "\n"),
      "\nGive the code for every function again with these problems fixed."
    )
  }
  abort_with("The AI could not write usable code.", problems)
}

replace_all <- function(x, new) {
  x[names(new)] <- new
  x
}

# cli would treat braces in someone else's text as code to run.
abort_with <- function(message, problems, ...) {
  problems <- gsub("}", "}}", gsub("{", "{{", problems, fixed = TRUE), fixed = TRUE)
  names(problems) <- rep("x", length(problems))
  cli::cli_abort(c(message, problems, ...), call = NULL)
}

write_description <- function(path, plan, imports) {
  reused <- setdiff(split_ids(planned_uses(plan))$package, base_packages())
  licences <- plan$packages$license[plan$packages$name %in% intersect(reused, imports)]
  gpl <- any(grepl("GPL", licences))
  author <- getOption(
    "packsmith.author",
    utils::person("Package", "Author", email = "you@example.org")
  )
  author$role <- c("aut", "cre")
  suggests <- setdiff(
    c("testthat (>= 3.0.0)", split_ids(planned_comparisons(plan))$package),
    c(imports, base_packages())
  )
  fields <- c(
    Package = plan$name,
    Title = plan$title,
    Version = "0.0.1",
    "Authors@R" = paste(format(author, style = "R"), collapse = "\n    "),
    Description = paste0(
      sub("\\.?$", ".", gsub("[[:space:]]+", " ", paste(
        "Built with packsmith from this request:", trimws(plan$description)
      )))
    ),
    License = if (gpl) "GPL-3" else "MIT + file LICENSE",
    Encoding = "UTF-8",
    Imports = paste(imports, collapse = ", "),
    Suggests = paste(suggests, collapse = ", "),
    "Config/testthat/edition" = "3"
  )
  fields <- fields[nzchar(fields)]
  write.dcf(t(fields), file.path(path, "DESCRIPTION"), keep.white = "Authors@R")
  if (!gpl) {
    writeLines(
      c(paste("YEAR:", format(Sys.Date(), "%Y")), paste("COPYRIGHT HOLDER:", plan$name, "authors")),
      file.path(path, "LICENSE")
    )
  }
}

# Packages used by the code itself, leaving out base R.
imports_of <- function(files) {
  used <- unique(unlist(lapply(files, function(code) used_functions(code)$package)))
  sort(setdiff(used, "base"))
}

# Write the package's files. Nothing is run here: scan_code() comes first.
write_package <- function(plan, chat, dir) {
  path <- file.path(dir, plan$name)
  if (file.exists(path)) {
    cli::cli_abort(c(
      "{.path {path}} already exists.",
      i = "Remove it with {.code drop_package(\"{plan$name}\")} or choose another name."
    ))
  }
  ask <- prompt("code.md", plan = plan_as_text(plan), help = help_as_text(plan))
  files <- ask_for_code(chat, ask, plan)

  dir.create(file.path(path, "R"), recursive = TRUE)
  write_code(path, files)
  write_description(path, plan, imports_of(files))
  writeLines(c("^\\.packsmith$", "^\\.Rbuildignore$"), file.path(path, ".Rbuildignore"))
  write_marker(
    path, name = plan$name, title = plan$title, description = plan$description,
    status = "unfinished", evidence = list(), created = format(Sys.time(), "%Y-%m-%d %H:%M")
  )
  path
}

read_code <- function(path) {
  files <- list.files(file.path(path, "R"), "\\.R$", full.names = TRUE)
  code <- lapply(files, function(f) paste(readLines(f, encoding = "UTF-8"), collapse = "\n"))
  names(code) <- sub("\\.R$", "", basename(files))
  code
}

write_code <- function(path, files) {
  for (name in names(files)) {
    writeLines(files[[name]], file.path(path, "R", paste0(name, ".R")), useBytes = TRUE)
  }
}
