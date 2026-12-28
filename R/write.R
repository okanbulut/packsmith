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

# Read from the installed files, because R keeps using the old version of a package
# that was updated after it was loaded.
exports <- function(package) {
  loaded <- function() tryCatch(getNamespaceExports(package), error = function(e) character())
  home <- system.file(package = package)
  file <- file.path(home, "Meta", "nsInfo.rds")
  if (!nzchar(home) || !file.exists(file)) return(loaded())
  tryCatch({
    info <- readRDS(file)
    found <- c(info$exports, names(info$exports), info$exportMethods)
    if (length(info$exportPatterns)) {
      defined <- names(readRDS(file.path(home, "R", paste0(package, ".rdx")))$variables)
      found <- c(found, unlist(lapply(info$exportPatterns, grep, defined, value = TRUE)))
    }
    setdiff(unique(unname(found)), "")
  }, error = function(e) loaded())
}

# What can be written after "package::", functions and data sets.
reachable <- function(package) {
  file <- file.path(system.file(package = package), "Meta", "data.rds")
  data <- if (file.exists(file)) readRDS(file)
  c(exports(package), if (length(data)) sub(" .*", "", data[, 1]))
}

# Packages the plan needs that are not installed.
check_installed <- function(plan) {
  packages <- split_ids(c(planned_uses(plan), planned_comparisons(plan)))$package
  packages <- setdiff(packages, "")
  packages[!is_installed(packages)]
}

# Planned functions that their installed package does not offer.
not_offered <- function(plan) {
  ids <- unique(c(planned_uses(plan), planned_comparisons(plan)))
  ids <- ids[is_installed(split_ids(ids)$package)]
  ids[!is_offered(ids)]
}

plan_as_text <- function(plan) {
  keep <- plan[c("name", "title", "description", "functions", "checks")]
  if (length(plan$methods)) keep$methods <- as.list(plan$methods)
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
  # Helpers from a planned package are fine: many functions need their input built
  # by a companion function.
  allowed <- c(base_packages(), "ggplot2", split_ids(planned_uses(plan))$package)
  for (i in seq_len(nrow(used))) {
    id <- paste0(used$package[i], "::", used$name[i])
    if (used$internal[i]) {
      add("%s() uses the private function %s. Use exported functions only.", name, id)
    } else if (!used$name[i] %in% reachable(used$package[i])) {
      add("%s() uses %s, which does not exist.", name, id)
    } else if (!used$package[i] %in% allowed) {
      add("%s() uses %s, which is not in the plan.", name, id)
    }
  }
  for (id in planned_comparisons(plan)) {
    part <- split_ids(id)
    plain <- part$package %in% base_packages() && part$name %in% names_called(parsed)
    if (plain || id %in% paste0(used$package, "::", used$name)) {
      add("%s() uses %s, but its numbers are compared with that function, so it must be independent of it.", name, id)
    }
  }
  tags <- scan_help(strsplit(code, "\n", fixed = TRUE)[[1]])
  tags <- tags[tags$reason == "may run code while the help page is made", ]
  for (tag in unique(tags$call)) {
    add("The help comments of %s() use %s, which can run code. Leave it out.", name, tag)
  }
  problems
}

# Names of the functions that code calls, or hands to lapply() and the like.
names_called <- function(e) {
  if (is.expression(e) || is.pairlist(e)) return(unlist(lapply(as.list(e), names_called)))
  if (!is.call(e)) return(character())
  own <- if (is.symbol(e[[1]])) as.character(e[[1]]) else character()
  passed <- if (length(own) && own %in% indirect_calls) {
    as.character(Filter(is.symbol, as.list(e)[-1]))
  }
  if (length(own) && own %in% c("::", ":::")) return(character())
  c(own, passed, unlist(lapply(as.list(e), function(x) {
    if (missing(x)) character() else names_called(x)
  })))
}

# Functions that the code of some files calls, although no file defines them and R
# does not have them. Arguments and local variables may hold functions too.
undefined_calls <- function(files, new) {
  symbol <- function(x) if (is.symbol(x) || is.character(x)) as.character(x)
  known <- lapply(files, function(code) walk(parse(text = code), function(call) {
    name <- symbol(call[[1]])
    if (identical(name, "function")) return(names(call[[2]]))
    if (length(name) && name %in% c("<-", "=", "<<-", "assign")) symbol(call[[2]])
  }))
  known <- c(unlist(known), unlist(lapply(base_packages(), exports)))
  lapply(files[new], function(code) {
    called <- walk(parse(text = code), function(call) symbol(call[[1]]))
    setdiff(unlist(called), known)
  })
}

# Existing functions that the plan reuses, but the code never calls.
unused <- function(plan, files) {
  called <- unlist(lapply(files, function(code) {
    used <- used_functions(code)
    paste0(used$package, "::", used$name)
  }))
  ids <- setdiff(planned_uses(plan), called)
  ids[!split_ids(ids)$package %in% base_packages()]
}

without_unused <- function(plan, files) {
  gone <- unused(plan, files)
  plan$functions <- lapply(plan$functions, function(f) {
    f$uses <- as.list(setdiff(unlist(f$uses), gone))
    f
  })
  plan
}

files_problems <- function(files, plan, new = names(files)) {
  planned <- vapply(plan$functions, function(f) f$name, "")
  valid <- Filter(function(code) !inherits(try(parse(text = code), TRUE), "try-error"), files)
  c(
    if (length(valid) == length(files)) {
      undefined <- undefined_calls(files, new)
      c(
        sprintf("The plan reuses %s(), but the code does not. Use it if its help shows how.", unused(plan, files)),
        sprintf(
          "The code for %s() calls %s(), which is not defined. Define it below that function, or call it as package::function().",
          rep(names(undefined), lengths(undefined)), unlist(undefined)
        )
      )
    },
    sprintf("There is no code for %s().", setdiff(planned, names(files))),
    unlist(Map(function(name, code) code_problems(name, code, plan), new, files[new]))
  )
}

# Ask for code and check it against the plan. `current`
# holds the code so far, for functions the AI leaves unchanged.
# Replace one function in a file of code, with the comments above it.
replace_function <- function(code, name, new) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  parsed <- tryCatch(parse(text = lines, keep.source = TRUE), error = function(e) NULL)
  for (i in seq_along(parsed)) {
    call <- parsed[[i]]
    if (!is.call(call) || !function_name(call) %in% c("<-", "=") ||
        !identical(call[[2]], as.name(name))) next
    place <- as.integer(attr(parsed, "srcref")[[i]])
    first <- place[1]
    while (first > 1 && grepl("^\\s*#", lines[first - 1])) first <- first - 1
    return(paste(
      c(lines[seq_len(first - 1)], new, lines[-seq_len(place[3])]), collapse = "\n"
    ))
  }
  NULL
}

# An author who sees that the plan cannot work says so in a comment, where the code
# should be. Asking for the same again does not help, but another plan may.
heed_objection <- function(files) {
  said <- Filter(function(code) {
    parsed <- tryCatch(parse(text = code), error = function(e) NULL)
    !is.null(parsed) && length(parsed) == 0 && grepl("#", code)
  }, files)
  if (length(said) == 0) return(invisible())
  lines <- unlist(strsplit(unlist(said), "\n", fixed = TRUE))
  reason <- trimws(paste(trimws(sub("^\\s*#+'?", "", lines)), collapse = " "))
  shown <- gsub("}", "}}", gsub("{", "{{", reason, fixed = TRUE), fixed = TRUE)
  cli::cli_abort(c(
    "The AI says that it cannot write this package as planned.", x = shown,
    i = "Try again, or say in more detail which method or packages to use."
  ), class = "packsmith_objection", reason = reason, call = NULL)
}

# In the end, code that does its job without a function that the plan wanted to
# reuse is accepted, unless the person asked for that package. The numbers are
# checked all the same.
ask_for_code <- function(chat, ask, plan, current = list(), tries = 3, all_uses = FALSE) {
  planned <- vapply(plan$functions, function(f) f$name, "")
  complete <- NULL
  ask_until_usable(
    chat, ask, code_type(),
    read = function(reply) {
      files <- lapply(reply$functions, function(f) strip_fences(f$code))
      names(files) <- sub("\\(.*", "", vapply(reply$functions, function(f) f$name, ""))
      if (length(current) == 0) heed_objection(files)
      now <- replace_all(current, files[names(files) %in% planned])
      # A helper may come on its own. It stands in the file of the function it helps.
      for (helper in setdiff(names(files), planned)) {
        for (name in names(now)) {
          with_it <- replace_function(now[[name]], helper, files[[helper]])
          if (!is.null(with_it)) now[[name]] <- with_it
        }
      }
      now
    },
    # Code that stays as it was is not the AI's to correct.
    problems_in = function(files) {
      same <- vapply(names(files), function(name) identical(files[[name]], current[[name]]), NA)
      problems <- files_problems(files, plan, names(files)[!same])
      if (length(problems) && !all_uses && all(grepl("^The plan reuses", problems)) &&
          !any(split_ids(unused(plan, files))$package %in% plan$named)) {
        complete <<- files
      }
      problems
    },
    failure = "The AI could not write usable code.", tries = tries,
    partly = function() {
      if (is.null(complete)) return(NULL)
      gone <- paste0(unused(plan, complete), "()")
      cli::cli_inform(c("i" = "The code does without {.code {gone}}, which the plan wanted to reuse."))
      complete
    }
  )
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
    Title = squish(plan$title),
    Version = plan$version %||% "0.0.1",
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
  ask <- with_definitions(prompt(
    "code.md", plan = plan_as_text(plan), help = help_as_text(plan, planned_uses(plan))
  ), plan$methods, follow = TRUE)
  files <- ask_for_code(chat, ask, plan)
  plan <- without_unused(plan, files)

  dir.create(file.path(path, "R"), recursive = TRUE)
  write_code(path, files)
  write_description(path, plan, imports_of(files))
  writeLines(c("^\\.packsmith$", "^\\.Rbuildignore$"), file.path(path, ".Rbuildignore"))
  write_marker(
    path, name = plan$name, title = plan$title, description = plan$description,
    plan = plan_as_text(plan), status = "unfinished", evidence = list(), created = format(Sys.time(), "%Y-%m-%d %H:%M")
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
