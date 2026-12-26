look_type <- function() {
  ellmer::type_object(
    question = ellmer::type_string(
      "One question for the researcher, only if the request cannot be planned.",
      required = FALSE
    ),
    queries = ellmer::type_array(ellmer::type_string("A search phrase."))
  )
}

plan_type <- function() {
  text <- ellmer::type_string
  ellmer::type_object(
    name = text("Package name."),
    title = text("Package title in title case, without a full stop."),
    existing = text("Id of one function that already does the whole job.",
                    required = FALSE),
    functions = ellmer::type_array(ellmer::type_object(
      name = text("Function name in snake_case."),
      purpose = text("What it calculates, in one or two sentences."),
      arguments = ellmer::type_array(ellmer::type_object(
        name = text("Argument name."),
        description = text("What it is, its type, and its default if it has one.")
      )),
      returns = text("Exactly what is returned: type, columns or elements, and names."),
      missing = text("What happens to missing responses."),
      uses = ellmer::type_array(text("package::function"))
    )),
    checks = ellmer::type_array(ellmer::type_object(
      fun = text("Name of the function being checked."),
      kind = ellmer::type_enum(c("match", "recover", "none")),
      against = text("For match: the package::function to compare with.",
                     required = FALSE),
      description = text("What is compared, and how close it should be.")
    ))
  )
}

# What the knowledge base knows about the best matches, written for the AI.
describe_candidates <- function(queries, con, each = 12, most = 40) {
  found <- lapply(queries, kb_search, n = each, con = con)
  # Take the best match of every query first, then the second best, and so on.
  rank <- unlist(lapply(found, function(x) seq_len(nrow(x))))
  ids <- unique(do.call(rbind, found)$id[order(rank)])
  if (length(ids) == 0) return("(nothing relevant was found)")
  rows <- DBI::dbGetQuery(con, "
    SELECT f.id, f.package, f.callable, f.title, f.description, f.usage, p.license,
      (SELECT group_concat(e.to_id, ', ') FROM edges e
       WHERE e.from_id = f.id AND e.type = 'implements') AS methods
    FROM functions f JOIN packages p ON p.name = f.package WHERE f.id = ?",
    list(utils::head(ids, most))
  )
  rows <- rows[nzchar(rows$callable), ]
  short <- function(x, n) ifelse(is.na(x), "", substr(gsub("[[:space:]]+", " ", x), 1, n))
  calls <- vapply(seq_len(nrow(rows)), function(i) {
    names <- strsplit(gsub("^\\||\\|$", "", rows$callable[i]), "|", fixed = TRUE)[[1]]
    paste0(rows$package[i], "::", utils::head(names, 6), collapse = ", ")
  }, "")
  installed <- nzchar(vapply(rows$package, function(p) system.file(package = p), ""))
  paste0(
    "- ", calls, " [", rows$license, ifelse(installed, ", installed", ""), "]",
    ifelse(is.na(rows$methods), "", paste0(" methods: ", rows$methods)), "\n  ",
    rows$title, ". ", short(rows$description, 220), "\n  usage: ",
    short(rows$usage, 260), collapse = "\n"
  )
}

# TRUE if "package::function" is known to the knowledge base, or is exported by
# an installed package.
function_exists <- function(ids, con) {
  known <- kb_has(ids, con)
  known[!known] <- vapply(ids[!known], function(id) {
    part <- split_ids(id)
    !is.na(part$name) && nzchar(system.file(package = part$package)) &&
      part$name %in% getNamespaceExports(part$package)
  }, logical(1))
  known
}

valid_package_name <- function(name) {
  grepl("^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]$", name)
}

name_problem <- function(name, con) {
  if (!valid_package_name(name)) {
    return(sprintf(
      "The package name '%s' is not allowed: use only letters and digits, starting with a letter.",
      name
    ))
  }
  taken <- c(
    DBI::dbGetQuery(con, "SELECT name FROM packages")$name, base_packages(),
    my_packages()$name
  )
  if (tolower(name) %in% tolower(taken) || nzchar(system.file(package = name))) {
    return(sprintf("The package name '%s' is already taken: choose another name.", name))
  }
  character()
}

# Everything wrong with a plan, in words the AI can act on.
plan_problems <- function(plan, con) {
  problems <- name_problem(plan$name, con)
  add <- function(...) problems <<- c(problems, sprintf(...))
  names <- vapply(plan$functions, function(f) f$name, "")
  if (length(names) == 0) add("The plan has no functions.")
  if (anyDuplicated(names)) add("Two functions share a name.")
  for (name in names[names != make.names(names)]) {
    add("'%s' is not a valid function name.", name)
  }

  uses <- unique(unlist(lapply(plan$functions, function(f) f$uses)))
  against <- unlist(lapply(plan$checks, function(check) check$against))
  ids <- unique(c(uses, against, plan$existing))
  for (id in ids[!function_exists(ids, con)]) {
    add("%s does not exist, or its package is not available. Use only functions from the list you were given, or from R's own packages.", id)
  }
  for (f in plan$functions) {
    if (!nzchar(trimws(f$missing %||% ""))) {
      add("%s() does not say what it does with missing data.", f$name)
    }
  }

  checked <- vapply(plan$checks, function(check) check$fun, "")
  for (name in setdiff(names, checked)) add("%s() has no check.", name)
  for (name in setdiff(checked, names)) {
    add("There is a check for %s(), which is not in the plan.", name)
  }
  for (check in plan$checks) {
    if (check$kind != "match") next
    if (is.null(check$against)) {
      add("The match check for %s() does not say what to compare with.", check$fun)
    } else if (check$against %in% uses) {
      add("Checking %s() against %s is circular, because the package itself uses that function. Compare with an independent function, or use a recover check.", check$fun, check$against)
    }
  }
  problems
}

# AI replies may use "" or NULL for "nothing here".
tidy_plan <- function(plan) {
  empty <- function(x) is.null(x) || !nzchar(trimws(x)) || tolower(x) %in% c("none", "null")
  if (empty(plan$existing)) plan["existing"] <- list(NULL)
  plan$existing <- if (!is.null(plan$existing)) sub("\\(.*", "", plan$existing)
  plan$checks <- lapply(plan$checks, function(check) {
    if (check$kind != "match" || empty(check$against)) check$against <- NULL
    check
  })
  plan$functions <- lapply(plan$functions, function(f) {
    f$uses <- as.list(unique(sub("\\(.*", "", unlist(f$uses))))
    f
  })
  plan
}

#' Plan a package from a description
#'
#' Looks for existing functions in the knowledge base and drafts a plan: what to
#' reuse, what to write, how missing data is treated, and how the numbers will
#' be checked. Nothing is built. [make_package()] calls this for you.
#'
#' @param description What you need, in plain language.
#' @param chat An ellmer chat, or the name of a model provider such as
#'   `"openai"` or `"ollama/llama3.2"`. By default, `getOption("packsmith.chat")`,
#'   or a provider whose key is set.
#' @param con A connection from `kb_open()`. Opened for you by default.
#' @return A `packsmith_plan`. If the request was too vague to plan, its
#'   `question` says what to clarify and it has no functions.
#' @export
plan_package <- function(description, chat = NULL, con = NULL) {
  description <- trimws(paste(description, collapse = "\n"))
  if (!nzchar(description)) {
    cli::cli_abort("Describe the package you need, for example
                    {.val Mantel-Haenszel DIF analysis with a plot}.")
  }
  if (is.null(con)) {
    con <- kb_open()
    on.exit(DBI::dbDisconnect(con))
  }
  chat <- fresh_chat(get_chat(chat))

  look <- ask_ai(
    chat, prompt("look.md", description = description), look_type()
  )
  if (nzchar(trimws(look$question %||% "")) && length(look$queries) == 0) {
    return(new_plan(list(question = look$question, functions = list()), description))
  }

  candidates <- describe_candidates(c(description, unlist(look$queries)), con)
  ask <- prompt("plan.md", candidates = candidates)
  for (attempt in 1:2) {
    plan <- tidy_plan(ask_ai(chat, ask, plan_type()))
    problems <- plan_problems(plan, con)
    if (length(problems) == 0) return(add_reference(new_plan(plan, description), con))
    ask <- paste0(
      "That plan cannot be used:\n", paste("-", problems, collapse = "\n"),
      "\nGive the whole plan again with these problems fixed."
    )
  }
  abort_with(
    "The AI could not produce a usable plan.", problems,
    i = "Try again, or describe the package in more detail."
  )
}

new_plan <- function(plan, description) {
  plan$description <- description
  structure(plan, class = "packsmith_plan")
}

# Keep the help text and licences of the functions a plan names, so the later
# steps do not need the knowledge base.
add_reference <- function(plan, con) {
  ids <- unique(c(planned_uses(plan), planned_comparisons(plan)))
  help <- lapply(ids, function(id) {
    topic <- kb_topics(id, con)
    if (length(topic) == 0) return(NULL)
    f <- DBI::dbGetQuery(con, "SELECT * FROM functions WHERE id = ?", list(topic[1]))
    parts <- c(
      Title = f$title, Description = f$description, Usage = f$usage,
      Arguments = f$arguments, Value = f$value, Examples = substr(f$examples, 1, 1500)
    )
    parts <- parts[!is.na(parts)]
    paste0(names(parts), ": ", parts, collapse = "\n")
  })
  names(help) <- ids
  plan$help <- help[lengths(help) > 0]
  plan$packages <- DBI::dbGetQuery(
    con, "SELECT name, license FROM packages WHERE name = ?",
    list(unique(split_ids(ids)$package))
  )
  plan
}

#' @export
print.packsmith_plan <- function(x, ...) {
  say <- function(..., indent = 2) {
    cat(strwrap(paste0(...), indent = indent, exdent = indent + 4), sep = "\n")
  }
  if (length(x$functions) == 0) {
    say("I need to know one thing first: ", x$question, indent = 0)
    return(invisible(x))
  }
  if (!is.null(x$existing)) {
    say(x$existing, "() may already do all of this. Consider using it instead.", indent = 0)
    cat("\n")
  }
  cat(x$name, ": ", x$title, "\n\n", sep = "")

  uses <- unique(unlist(lapply(x$functions, function(f) f$uses)))
  if (length(uses)) {
    cat("Reusing:\n")
    for (id in uses) {
      by <- Filter(function(f) id %in% unlist(f$uses), x$functions)
      by <- vapply(by, function(f) paste0(f$name, "()"), "")
      say(id, " (for ", paste(by, collapse = ", "), ")")
    }
  }
  cat("Writing:\n")
  for (f in x$functions) say(f$name, "(): ", f$purpose)
  cat("Missing data:\n")
  for (f in x$functions) say(f$name, "(): ", f$missing)
  cat("Checked by:\n")
  for (check in x$checks) {
    how <- switch(check$kind,
      match = paste0("compared with ", check$against, "(). "),
      recover = "known answers. ",
      none = "nothing can confirm this one. "
    )
    say(check$fun, "(): ", how, check$description)
  }
  invisible(x)
}
