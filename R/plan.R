look_type <- function() {
  ellmer::type_object(
    question = ellmer::type_string(
      "One question for the researcher, only if the request cannot be planned.",
      required = FALSE
    ),
    queries = ellmer::type_array(ellmer::type_string("A search phrase.")),
    named = ellmer::type_array(ellmer::type_string("A package the researcher asks for.")),
    suggested = ellmer::type_array(ellmer::type_string("Another package that would help.")),
    methods = ellmer::type_array(ellmer::type_string("Id of a listed method."), required = FALSE)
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
      results = ellmer::type_array(ellmer::type_object(
        name = text("A main result in a few words, such as confidence interval."),
        not_compared = text(
          "Only if no match check confirms it: which existing function comes closest, as package::function, and why it cannot confirm this result.",
          required = FALSE
        )
      )),
      missing = text("What happens to missing responses."),
      uses = ellmer::type_array(text("package::function"))
    )),
    checks = ellmer::type_array(ellmer::type_object(
      fun = text("Name of the function being checked."),
      kind = ellmer::type_enum(c("match", "recover", "none")),
      against = text("For match: the package::function to compare with.",
                     required = FALSE),
      results = ellmer::type_array(text("Name of a main result that this check confirms.")),
      description = text("What is compared, and how close it should be.")
    )),
    left_out = ellmer::type_array(ellmer::type_object(
      package = text("A package the researcher named that the plan does not use."),
      reason = text("Why it cannot do any part of this, in one short sentence.")
    ), required = FALSE)
  )
}

# The best match of every query first, then the second best, and so on.
best_matches <- function(queries, con, each, package = NULL) {
  found <- lapply(queries, kb_search, n = each, package = package, con = con)
  rank <- unlist(lapply(found, function(x) seq_len(nrow(x))))
  unique(do.call(rbind, found)$id[order(rank)])
}

# What the knowledge base knows about the best matches, written for the AI.
describe_candidates <- function(queries, con, each = 12, most = 40) {
  ids <- utils::head(best_matches(queries, con, each), most)
  if (length(ids) == 0) return("(nothing relevant was found)")
  describe_functions(ids, con)
}

used_by <- function(n) {
  paste("used by", ifelse(n == 0, "no other", n), ifelse(n > 1, "packages", "package"))
}

describe_functions <- function(ids, con) {
  rows <- DBI::dbGetQuery(con, "
    SELECT f.id, f.package, f.callable, f.title, f.description, f.usage, p.license,
      (SELECT COUNT(*) FROM edges e
       WHERE e.to_id = f.package AND e.type = 'depends') AS users,
      (SELECT COUNT(*) FROM edges e
       WHERE e.to_id = f.id AND e.type = 'uses') AS callers,
      (SELECT group_concat(e.to_id, ', ') FROM edges e
       WHERE e.from_id = f.id AND e.type = 'implements') AS methods
    FROM functions f JOIN packages p ON p.name = f.package WHERE f.id = ?",
    list(ids)
  )
  rows <- rows[nzchar(rows$callable) & function_exists(rows$id, con), ]
  if (nrow(rows) == 0) return(NULL)
  short <- function(x, n) ifelse(is.na(x), "", substr(gsub("[[:space:]]+", " ", x), 1, n))
  calls <- vapply(seq_len(nrow(rows)), function(i) {
    names <- strsplit(gsub("^\\||\\|$", "", rows$callable[i]), "|", fixed = TRUE)[[1]]
    paste0(rows$package[i], "::", utils::head(names, 6), collapse = ", ")
  }, "")
  installed <- is_installed(rows$package)
  packages <- unique(rows$package)
  cost <- kb_cost(packages, con)[match(rows$package, packages), ]
  paste0(
    "- ", calls, " [", rows$license, ", ", used_by(rows$users),
    ifelse(rows$callers == 0, "", paste0(", this function by ", rows$callers)),
    ifelse(installed, ", installed", ""),
    ifelse(cost$brings == 0, "", paste0(
      ", brings ", cost$brings, ifelse(cost$brings > 1, " others", " other")
    )),
    ifelse(nzchar(cost$programs), paste0(", needs the program ", cost$programs), ""), "]",
    ifelse(is.na(rows$methods), "", paste0(" methods: ", rows$methods)), "\n  ",
    rows$title, ". ", short(rows$description, 220), "\n  usage: ",
    short(rows$usage, 260), collapse = "\n"
  )
}

# Packages that could not be installed. They are left out of plans until R restarts.
session <- new.env(parent = emptyenv())
session$broken <- character()

# TRUE if "package::function" can be called: an installed package exports it, or
# the knowledge base knows it. An installed package has the last word, because the
# knowledge base is made from help pages, which some functions have that only their
# own package can call.
function_exists <- function(ids, con) {
  known <- kb_has(ids, con)
  part <- split_ids(ids)
  here <- !is.na(part$name) & is_installed(part$package)
  known[here] <- is_offered(ids[here])
  known[!here & part$package %in% session$broken] <- FALSE
  # Nor can a package be installed that needs a newer version of R.
  open <- unique(part$package[known & !here])
  known[!here & part$package %in% open[!kb_cost(open, con)$fits]] <- FALSE
  known
}

is_installed <- function(packages) {
  nzchar(vapply(packages, function(p) system.file(package = p), ""))
}

is_offered <- function(ids) {
  part <- split_ids(ids)
  packages <- unique(part$package)
  offered <- lapply(packages, exports)
  names(offered) <- packages
  vapply(seq_along(ids), function(i) part$name[i] %in% offered[[part$package[i]]], NA)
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
plan_problems <- function(plan, con, named = character()) {
  # A package that is being changed keeps its name.
  problems <- if (is.null(plan$touched)) name_problem(plan$name, con)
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
    add("%s does not exist, cannot be called from outside its package, or belongs to a package that is not available. Use only functions from the list you were given, or from R's own packages.", id)
  }
  for (f in plan$functions) {
    if (!nzchar(trimws(f$missing %||% ""))) {
      add("%s() does not say what it does with missing data.", f$name)
    }
  }

  explained <- vapply(plan$left_out, function(x) x$package, "")
  for (package in setdiff(named, c(split_ids(ids)$package, explained))) {
    add("The researcher asked for the package %s, but the plan does not use it. Use it, or give the reason in `left_out`.", package)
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
    } else {
      own <- unlist(plan$functions[[match(check$fun, names)]]$uses)
      related <- Filter(length, lapply(own, rests_on, check$against, con = con))
      if (length(related)) {
        others <- kb_alternatives(check$against, con, n = 50)
        others <- others[!split_ids(others)$package %in% split_ids(uses)$package]
        free <- vapply(others, function(x) {
          all(lengths(lapply(own, rests_on, x, con = con)) == 0)
        }, NA)
        others <- others[free & function_exists(others, con)]
        add("Checking %s() against %s is circular, because %s itself calls %s. Compare with an independent function%s, or use a recover check.",
            check$fun, check$against, related[[1]][1], related[[1]][2],
            if (length(others)) paste0(", such as ", toString(utils::head(others, 3))) else "")
      }
    }
  }
  problems
}

# ---- Main results ------------------------------------------------------------

# A function may have several main results, such as an estimate and its interval, and
# each needs evidence of its own. Plans of earlier versions of packsmith name none.
result_names <- function(f) vapply(f$results, function(r) trimws(r$name %||% ""), "")

mentions <- function(names, result) tolower(trimws(result)) %in% tolower(trimws(unlist(names)))

# The numbers of the planned checks that are about one result of a function.
checks_about <- function(plan, fun, result) {
  which(vapply(plan$checks, function(check) {
    check$fun == fun && mentions(check$results, result)
  }, NA))
}

# Whether a check compares this result with an existing function. The author of its code
# may have found that the function does not give all of them: those are in `own`.
compares <- function(check, result) check$kind == "match" && !mentions(check$own, result)

is_compared <- function(plan, fun, result) {
  any(vapply(plan$checks[checks_about(plan, fun, result)], compares, NA, result))
}

# Independent functions that may give a result which the plan compares with nothing.
comes_close <- function(plan, f, result, con, most = 4) {
  ids <- kb_search(paste(result, plan$title), n = 15, con = con)$id
  against <- unlist(lapply(plan$checks, function(check) if (check$fun == f$name) check$against))
  ids <- setdiff(ids[!split_ids(ids)$package %in% split_ids(planned_uses(plan))$package], against)
  ids <- ids[function_exists(ids, con)]
  free <- vapply(ids, function(id) {
    all(lengths(lapply(unlist(f$uses), rests_on, id, con = con)) == 0)
  }, NA)
  utils::head(ids[free], most)
}

ids_in <- function(text) {
  found <- regmatches(text, gregexpr("[A-Za-z][A-Za-z0-9.]*::[A-Za-z0-9._]+", text))[[1]]
  sub("\\.+$", "", found)
}

# Main results without evidence of their own, in words the AI can act on. Unlike those of
# plan_problems(), these do not stop a build: the person sees them in the plan.
result_problems <- function(plan, con) {
  problems <- character()
  add <- function(...) problems <<- c(problems, sprintf(...))
  shown <- character()
  for (f in plan$functions) {
    if (!is.null(plan$touched) && !f$name %in% plan$touched) next
    results <- result_names(f)
    if (length(results) == 0 || !all(nzchar(results))) {
      add("%s() does not say what its main results are. List them in `results`.", f$name)
      next
    }
    named <- unlist(lapply(plan$checks, function(check) if (check$fun == f$name) check$results))
    for (name in unique(named[!tolower(trimws(named)) %in% tolower(results)])) {
      add("A check confirms '%s', which is not among the results of %s().", name, f$name)
    }
    for (i in seq_along(results)) {
      what <- sprintf("the %s of %s()", results[i], f$name)
      if (length(checks_about(plan, f$name, results[i])) == 0) add("No check confirms %s.", what)
      if (is_compared(plan, f$name, results[i])) next
      reason <- f$results[[i]]$not_compared
      close <- comes_close(plan, f, results[i], con)
      if (!is.null(reason) && (length(close) == 0 || any(function_exists(ids_in(reason), con)))) next
      if (length(close) == 0) {
        add("No check compares %s with an existing function. Add a match check, or say in `not_compared` why no function can confirm it.", what)
        next
      }
      add("No check compares %s with an existing function. Look at what these return, and with which arguments: %s. If one of them gives this result, add a match check against it. If not, say in `not_compared` which of them comes closest, as package::function, and why it cannot confirm this result.",
          what, toString(close))
      shown <- union(shown, close)
    }
  }
  c(problems, if (length(shown)) paste0("About these functions:\n", describe_functions(shown, con)))
}

# Ask for a plan until nothing is wrong with it. If only main results without a
# comparison are left, the last such plan is used all the same.
ask_for_plan <- function(chat, ask, type, read, problems_in, con, failure, hint) {
  usable <- NULL
  ask_until_usable(
    chat, ask, type, read,
    problems_in = function(plan) {
      problems <- problems_in(plan)
      if (length(problems) == 0) usable <<- plan
      c(problems, result_problems(plan, con))
    },
    failure, hint, partly = function() usable
  )
}

# AI replies may use "" or NULL for "nothing here".
tidy_plan <- function(plan, named = character()) {
  empty <- function(x) length(x) == 0 || !nzchar(trimws(x)) || tolower(x) %in% c("none", "null")
  if (empty(plan$existing)) plan["existing"] <- list(NULL)
  plan$existing <- if (!is.null(plan$existing)) sub("\\(.*", "", plan$existing)
  plan$checks <- lapply(plan$checks, function(check) {
    if (check$kind != "match" || empty(check$against)) check$against <- NULL
    check
  })
  plan$functions <- lapply(plan$functions, function(f) {
    f$uses <- as.list(unique(sub("\\(.*", "", unlist(f$uses))))
    f$results <- lapply(f$results, function(r) if (is.list(r)) r else list(name = as.character(r)))
    f$results <- Filter(function(r) !empty(r$name), f$results)
    f$results <- lapply(f$results, function(r) {
      if (empty(r$not_compared) || is_compared(plan, f$name, r$name)) r$not_compared <- NULL
      r
    })
    f
  })
  used <- split_ids(c(planned_uses(plan), planned_comparisons(plan)))$package
  plan$left_out <- Filter(function(x) {
    x$package %in% setdiff(named, used) && !empty(x$reason)
  }, plan$left_out)
  plan
}

#' Plan a package from a description
#'
#' Looks for existing functions in the knowledge base and drafts a plan: what to
#' reuse, what to write, how missing data is treated, and how the numbers will
#' be checked. Nothing is built. [make_package()] calls this for you.
#'
#' Packages that you name are always considered: the plan uses them, or says why
#' not. packsmith may also suggest others from anywhere on CRAN. It reads the help
#' pages of a package from CRAN when it first needs them.
#'
#' @param description What you need, in plain language.
#' @param chat The name of a model provider, such as `"openai"` or
#'   `"ollama/<model>"`, or a chat made with ellmer, such as
#'   [ellmer::chat_openai_compatible()] for any service that works like OpenAI's.
#'   By default, `getOption("packsmith.chat")`,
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

  found <- find_functions(description, description, chat, con)
  if (!is.null(found$question)) {
    return(new_plan(list(question = found$question, functions = list()), description))
  }
  plan <- ask_for_plan(
    chat,
    with_definitions(prompt(
      "plan.md", rules = prompt("rules.md"), candidates = found$candidates,
      named = found$named_text, description = description
    ), found$methods, follow = TRUE),
    plan_type(),
    read = function(plan) tidy_plan(plan, found$named),
    problems_in = function(plan) plan_problems(plan, con, found$named), con,
    failure = "The AI could not produce a usable plan.",
    hint = c(i = "Try again, or describe the package in more detail.")
  )
  plan$named <- found$named
  plan$methods <- found$methods
  add_reference(new_plan(plan, description), con)
}

# Ask the AI what to look for, and describe what there is to build on. `topic` is
# searched for as it stands, and the packages in `also` are read if necessary.
find_functions <- function(request, topic, chat, con, also = character()) {
  look <- ask_ai(
    chat,
    prompt(
      "look.md", description = request, words = names_in_request(topic, con),
      methods = list_known_methods()
    ),
    look_type()
  )
  if (nzchar(trimws(look$question %||% "")) && length(look$queries) == 0) {
    return(list(question = look$question))
  }

  names_of <- function(x) {
    # The AI may write "mirt::mirt" for "mirt".
    setdiff(unique(trimws(sub("::.*", "", as.character(unlist(x))))), base_packages())
  }
  wanted <- names_of(look$named)
  named <- real_packages(wanted, con)
  unknown <- wanted[!tolower(wanted) %in% tolower(named)]
  if (length(unknown)) {
    cli::cli_inform(c("!" = "There is no package called {.pkg {unknown}} on CRAN, so
                             the plan does without it."))
  }
  queries <- c(topic, unlist(look$queries))
  picked <- pick_packages(queries, chat, con) %||% look$suggested
  suggested <- setdiff(real_packages(names_of(picked), con), named)
  named <- setdiff(named, session$broken)
  shown <- c(named, utils::head(setdiff(suggested, session$broken), 3))
  ready <- kb_learn(unique(c(shown, setdiff(also, base_packages()))), con)
  named <- intersect(named, ready)

  candidates <- c(
    vapply(intersect(shown, ready), describe_package, "", queries = queries, con = con),
    describe_candidates(queries, con), describe_relations(queries, con)
  )
  list(
    candidates = paste(candidates, collapse = "\n"), named = named,
    named_text = if (length(named)) paste(named, collapse = ", ") else "(none)",
    methods = find_methods(topic, look$methods)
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
  plan$help <- read_help(ids, con)
  plan$packages <- DBI::dbGetQuery(
    con, "SELECT name, license FROM packages WHERE name = ?",
    list(unique(split_ids(ids)$package))
  )
  new <- plan$packages$name[!is_installed(plan$packages$name)]
  plan$install <- if (length(new)) data.frame(name = new, kb_cost(new, con))
  plan
}

read_help <- function(ids, con) {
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
  help[lengths(help) > 0]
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
  if (length(x$install)) {
    cat("To install:\n")
    needs <- x$install$brings
    say(paste0(
      x$install$name,
      ifelse(needs == 0, "", paste0(
        " and ", needs, ifelse(needs > 1, " packages", " package"), " that it needs"
      )), collapse = "; "
    ))
    programs <- unique(x$install$programs[nzchar(x$install$programs)])
    for (one in programs) say(one, ", a separate program that R cannot install")
  }
  if (length(x$left_out)) {
    cat("Left out:\n")
    for (one in x$left_out) say(one$package, ": ", one$reason)
  }
  cat("Writing:\n")
  for (f in x$functions) say(f$name, "(): ", f$purpose)
  cat("Missing data:\n")
  for (f in x$functions) say(f$name, "(): ", f$missing)
  cat("Checked by:\n")
  for (check in Filter(function(check) check$kind != "none" || !isTRUE(check$added), x$checks)) {
    how <- switch(check$kind,
      match = paste0("compared with ", check$against, "(). "),
      recover = "known answers. ",
      none = "nothing can confirm this one. "
    )
    f <- Filter(function(f) f$name == check$fun, x$functions)
    about <- if (length(f) && length(f[[1]]$results) > 1) paste0(", ", in_words(unlist(check$results)))
    say(check$fun, "()", about, ": ", how, check$description)
  }
  alone <- unlist(lapply(x$functions, function(f) lapply(f$results, function(r) {
    if (is_compared(x, f$name, r$name)) return(NULL)
    paste0(
      f$name, "()", if (length(f$results) > 1) paste0(", ", r$name), ": ",
      r$not_compared %||% "the plan gives no reason"
    )
  })))
  if (length(alone)) cat("Not compared with an existing function:\n")
  for (one in alone) say(one)
  invisible(x)
}
