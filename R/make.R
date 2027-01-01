# In an AI app, `session$person` takes the question there. It also gets what the person
# sees above the question, because the app does not show what R prints.
read_answer <- function(question, shown = NULL) {
  if (is.function(session$person)) return(session$person(question, shown = shown))
  if (!interactive()) {
    cli::cli_abort(c(
      "This needs an answer from you: {question}",
      i = "Run it in an interactive R session, or use {.code ask = FALSE}."
    ))
  }
  trimws(readline(paste0(question, " ")))
}

# Ask until one of the choices is given; the first letter is enough. `consent` marks a
# yes that lets packsmith do something on this computer.
choose <- function(question, choices, shown = NULL, consent = FALSE) {
  if (is.function(session$person)) {
    return(session$person(question, choices, shown, consent))
  }
  repeat {
    answer <- tolower(read_answer(paste0(question, " (", paste(choices, collapse = " / "), ")")))
    hit <- if (nzchar(answer)) choices[startsWith(choices, answer)]
    if (length(hit) == 1) return(hit)
  }
}

install_from_cran <- function(packages) {
  utils::install.packages(packages, repos = cran_mirror)
}

#' Make a package from a description
#'
#' Describe what you need in plain language. packsmith looks for existing
#' functions, shows you a plan, and after your yes writes the package, runs R's
#' package check, and tests the numbers.
#'
#' Every function gets one label for the evidence behind its numbers:
#'
#' * `matched`: agrees with an independent, existing function.
#' * `recovered`: finds known values in simulated or hand-worked data.
#' * `unverified`: runs, but nothing confirms the numbers.
#' * `failed`: a check did not pass. Either the code or the check is wrong, so do
#'   not rely on the function until you have looked at both.
#'
#' The report also says what confirmed each main result of a function, such as an
#' estimate and its confidence interval: an existing function, or only the AI's own
#' calculation or simulation. packsmith asks the AI to compare every main result with an
#' existing function, or to say in the plan which one comes closest and why it cannot be
#' used. If a planned function turns out not to give a result, packsmith offers others. It
#' asks you before it installs a package only for this.
#'
#' Every check in the plan must pass for `matched` or `recovered`. The checks are
#' written by a separate AI conversation that never sees the code. If one
#' disagrees with the code, it is reworked once without showing what the code
#' returned, and it may not be made less strict. One that crashes before comparing
#' anything may be mended up to three times. If a check with random data fails, it is
#' repeated with other random data. One that chance decides does not count, unless it
#' can be reworked with clearer data. The label also names the results in which a small
#' mistake would go unnoticed, as in `its checks would miss small mistakes in table$se`:
#' test these yourself. Corrections are shown, and noted
#' beside the label. Labels describe tests on small examples. They are not a
#' substitute for your own judgement about the method.
#'
#' For ten common methods, such as coefficient alpha, Mantel-Haenszel DIF and the
#' Rasch model, packsmith brings its own definitions and test cases with known
#' answers. The definitions guide the plan unless you ask for something else. If the
#' finished package gets one of the answers wrong, its label is `failed`. A repair that
#' breaks a right answer is undone. To build
#' without them, set `options(packsmith.cases = FALSE)`.
#'
#' Code that deletes or writes files, runs system commands or uses the internet is
#' shown to you before it runs. Generated code runs in a separate R process with a time
#' limit and without your keys. This limits accidents, but it is not a security
#' sandbox.
#'
#' @param description What you need, in plain language. Say so if you want
#'   something written from scratch rather than built on existing packages.
#' @param chat The name of a model provider, such as `"openai"` or
#'   `"ollama/<model>"`, or a chat made with ellmer, such as
#'   [ellmer::chat_openai_compatible()] for any service that works like OpenAI's.
#'   By default, `getOption("packsmith.chat")`,
#'   or a provider whose key is set.
#' @param ask Whether to ask you before building, installing packages or running
#'   risky code. With `FALSE`, the plan is built as it is, and anything that
#'   would need your approval stops the build.
#' @return The path of the draft, invisibly, or `NULL` if you cancelled.
#' @seealso [try_package()] to try, keep or drop the result.
#' @export
#' @examples
#' \dontrun{
#' make_package("Flag careless survey respondents using long-string,
#'   Mahalanobis distance and response time, with a plot")
#' }
make_package <- function(description, chat = NULL, ask = interactive()) {
  built <- build_package(description, chat, ask)
  if (is.null(built)) {
    cli::cli_inform("Cancelled. Nothing was built.")
    return(invisible(NULL))
  }
  report(built$plan, built$done, built$started, built$path)
  invisible(built$path)
}

# NULL if the person cancels.
build_package <- function(description, chat, ask) {
  con <- kb_open()
  on.exit(DBI::dbDisconnect(con))
  chat <- get_chat(chat)
  started <- Sys.time()

  plan <- agree_on_plan(description, chat, con, ask)
  if (is.null(plan)) return(NULL)

  coder <- fresh_chat(chat)
  cli::cli_inform(c(">" = "Writing the code"))
  path <- tryCatch(
    write_package(plan, coder, draft_dir()), packsmith_objection = identity
  )
  if (inherits(path, "packsmith_objection")) {
    cli::cli_inform(c("!" = "The AI cannot write this as planned, so packsmith plans again.
                             It says: {path$reason}"))
    plan <- plan_around(plan, path$reason, chat, con, ask)
    if (is.null(plan)) return(NULL)
    coder <- fresh_chat(chat)
    cli::cli_inform(c(">" = "Writing the code"))
    path <- write_package(plan, coder, draft_dir())
  }
  plan <- without_unused(plan, read_code(path))
  cli::cli_inform(c(">" = "Writing checks for the numbers, without looking at the code"))
  plan <- write_checks(plan, chat, path, con = con, ask = ask)
  write_known(plan, chat, path)
  done <- finish_build(plan, chat, coder, path, approver(ask))
  list(plan = plan, done = done, started = started, path = path)
}

# Install what the plan needs, and see what the reused functions really return.
# NULL if a package cannot be installed, or does not offer a planned function.
# How many packages would have to be installed along with each of these.
comes_with <- function(packages, db = utils::available.packages(repos = cran_mirror)) {
  tryCatch({
    needed <- suppressWarnings(tools::package_dependencies(
      packages, db, which = c("Depends", "Imports", "LinkingTo"), recursive = TRUE
    ))
    vapply(needed, function(x) length(x) - sum(is_installed(x)), 0L)
  }, error = function(e) stats::setNames(rep(0L, length(packages)), packages))
}

# Packages that only serve to compare with, and would bring in many others.
too_heavy <- function(plan, named = plan$named) {
  optional <- setdiff(check_installed(plan), c(split_ids(planned_uses(plan))$package, named))
  if (length(optional) == 0) return(integer())
  others <- comes_with(optional)
  others[others > 10]
}

get_ready <- function(plan, ask) {
  if (length(heavy <- too_heavy(plan))) {
    session$broken <- union(session$broken, names(heavy))
    for (package in names(heavy)) {
      cli::cli_inform(c("!" = "{.pkg {package}} would bring in {heavy[[package]]} other
                               packages, only to compare with, so packsmith plans again
                               without it."))
    }
    return(NULL)
  }
  get_missing(check_installed(plan), ask)
  if (length(still <- check_installed(plan))) {
    session$broken <- union(session$broken, still)
    cli::cli_inform(c("!" = "{.pkg {still}} could not be installed, so packsmith plans
                             again without {?it/them}."))
    return(NULL)
  }
  if (length(gone <- not_offered(plan))) {
    cli::cli_inform(c("!" = "{.code {paste0(gone, '()')}} cannot be used after all, so
                             packsmith plans again without {?it/them}."))
    return(NULL)
  }
  add_returns(plan)
}

# Check a package that has been written, mend what can be mended, and record the
# evidence. `corrected` lists the corrections made to its checks in earlier builds.
finish_build <- function(plan, chat, coder, path, approve, corrected = no_revisions()) {
  cli::cli_inform(c(">" = "Building and checking"))
  results <- run_checks(path, approve)
  if (any(results$results$failed > 0 | nzchar(results$results$crash))) {
    cli::cli_inform(c(">" = "Reworking a check that failed"))
    results <- recheck(path, plan, results, chat, approve)
  }
  left <- drop_idle(plan, results, path)
  if (nzchar(problems_as_text(left$results))) {
    cli::cli_inform(c(">" = "Repairing the code"))
    left$results <- repair_package(path, left$plan, left$results, coder, approve = approve, checker = chat)
    left <- drop_idle(left$plan, left$results, path)
  }
  plan <- left$plan
  results <- left$results
  # A check that would not notice wrong numbers does not count.
  blind <- results$results$which[results$results$blind]
  for (number in blind[!is_known(blind)]) {
    plan$checks[[as.integer(number)]]$kind <- "none"
  }

  evidence <- label_evidence(plan, results)
  corrected <- rbind(corrected, results$revised)
  weak <- misses_small(path, evidence, results)
  remarks <- evidence_remarks(plan, evidence, corrected, results, weak, path)
  confirmed <- lapply(stats::setNames(nm = names(evidence)), function(fun) {
    as.list(what_confirms(plan, fun, results))
  })
  write_marker(
    path, plan = plan_as_text(plan), status = "draft",
    evidence = as.list(evidence), remarks = remarks, confirmed = confirmed,
    errors = as.list(results$errors), corrected_checks = corrected,
    repairs = results$repairs %||% 0
  )
  list(results = results, evidence = evidence, remarks = remarks, confirmed = confirmed)
}

# Plan, and with a person present, talk it over until they say yes or cancel. Then
# install what is needed. If that shows that the plan cannot work, plan again.
# With `old`, the plan is for a change to that one.
agree_on_plan <- function(description, chat, con, ask, old = NULL) {
  repeat {
    cli::cli_inform(c(">" = "Searching the knowledge base and planning"))
    plan <- if (is.null(old)) {
      plan_package(description, chat, con)
    } else {
      plan_change(old, description, chat, con)
    }
    if (length(plan$functions) == 0) {
      if (!ask) {
        abort_with("The request is not clear enough to plan.", plan$question)
      }
      print(plan)
      description <- paste0(
        description, "\n\nQuestion: ", plan$question, "\nAnswer: ",
        read_answer(">", shown = plan$question)
      )
      next
    }
    shown <- utils::capture.output(if (is.null(old)) print(plan) else print_change(plan, old))
    cat("", shown, "", sep = "\n")
    if (!ask) {
      if (is.null(plan$existing)) {
        ready <- get_ready(plan, ask)
        if (is.null(ready)) next
        return(ready)
      }
      abort_with(
        "An existing function may already do this, so nothing was built.",
        paste0(plan$existing, "()"),
        i = "To build it anyway, use {.code ask = TRUE}, or say in the description
             that you want your own version."
      )
    }
    answer <- choose(
      if (is.null(old)) "Build this?" else "Make this change?",
      c("yes", "change", "cancel"), shown = c(shown, "")
    )
    if (answer == "yes") {
      ready <- get_ready(plan, ask)
      if (is.null(ready)) next
      return(ready)
    }
    if (answer == "cancel") return(NULL)
    description <- paste0(
      description, "\n\nChange to the plan: ", read_answer("What should change?")
    )
  }
}

# Plan again, knowing why the author of the code could not follow the first plan.
plan_around <- function(plan, reason, chat, con, ask) {
  uses <- planned_uses(plan)
  note <- paste0(
    "\n\nAn earlier plan", if (length(uses)) paste0(", which reused ", toString(uses), ","),
    " could not be carried out. The author of its code said: ", reason,
    "\nPlan it so that this cannot happen: for example, name the model that a reused",
    " function really fits, reuse another one, or have the calculation written."
  )
  plan <- agree_on_plan(paste0(plan$description, note), chat, con, ask)
  if (!is.null(plan)) plan$description <- sub(note, "", plan$description, fixed = TRUE)
  plan
}

may_install <- function(packages, why) {
  others <- max(comes_with(packages))
  question <- paste0(
    why, paste(packages, collapse = ", "),
    if (others > 0) paste0(" and about ", others, " others that they need"),
    ". Install from CRAN?"
  )
  choose(question, c("yes", "no"), consent = TRUE) == "yes"
}

get_missing <- function(packages, ask) {
  if (length(packages) == 0) return(invisible())
  if (ask && may_install(packages, "The plan needs ")) return(install_from_cran(packages))
  cli::cli_abort(c(
    "The plan needs {.pkg {packages}}, which {?is/are} not installed.",
    i = "Install them with {.code install.packages()} and try again."
  ))
}

# Shows risky code before it runs. A yes covers exactly the code that was scanned:
# if any of it changes, the question is asked again.
approver <- function(ask) {
  accepted <- list()
  function(findings) {
    code <- attr(findings, "scanned")
    if (any(vapply(accepted, identical, NA, code))) return(TRUE)
    if (!ask) return(FALSE)
    shown <- c("This code does things you should know about:", sprintf(
      "\n  %s\n    %s\n    %s, line %s", findings$reason,
      gsub("\n", "\n    ", findings$code), findings$path, findings$line
    ), "")
    cat("", shown, sep = "\n")
    if (choose("Run it?", c("yes", "no"), shown, consent = TRUE) == "no") return(FALSE)
    accepted <<- c(accepted, list(code))
    TRUE
  }
}

evidence_meaning <- c(
  matched = "agrees with an independent existing function",
  recovered = "finds the known answers",
  unverified = "runs, but nothing confirms the numbers",
  failed = "a check did not pass; the code or the check may be wrong"
)

# What a label means for one function, given what confirms each of its main results.
meaning_of <- function(label, confirmed) {
  if (label != "matched" || length(confirmed) == 0) return(evidence_meaning[[label]])
  if (!all(is_agreement(confirmed))) return("but not in every result")
  if (length(confirmed) == 1) confirmed[[1]] else "agrees with independent existing functions"
}

report <- function(plan, done, started, path) {
  results <- done$results
  evidence <- done$evidence
  remarks <- done$remarks
  escape <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
  symbol <- c(matched = "v", recovered = "v", unverified = "!", failed = "x")
  lines <- unlist(lapply(names(evidence), function(fun) {
    label <- evidence[[fun]]
    confirmed <- unlist(done$confirmed[[fun]])
    each <- length(confirmed) > 1 && any(confirmed != "nothing confirms it")
    c(
      stats::setNames(escape(paste0(
        fun, "(): ", label, ", ", meaning_of(label, confirmed),
        if (!is.null(remarks[[fun]])) paste0(" (", remarks[[fun]], ")")
      )), symbol[[label]]),
      if (each) stats::setNames(escape(paste0(names(confirmed), ": ", confirmed)), rep(" ", length(confirmed)))
    )
  }))
  minutes <- as.numeric(difftime(Sys.time(), started, units = "mins"))
  cli::cli_inform(c("", paste0("{.strong ", plan$name, "} ", plan$version, if (length(plan$version)) " ", "took ",
                              format(round(minutes, 1), nsmall = 1), " minutes."), lines))

  trouble <- problems_as_text(results)
  if (nzchar(trouble)) {
    cli::cli_inform(c("!" = "These problems remain:"))
    cli::cli_verbatim(trouble)
  }
  if ("failed" %in% evidence) {
    cli::cli_inform(c(i = "Compare the code in {.path {file.path(path, 'R')}} with the
                           checks in {.path {file.path(path, 'tests', 'testthat')}}
                           before you rely on this."))
  }
  for (fun in names(evidence)) {
    for (part in unconfirmed(plan, fun)) {
      cli::cli_inform(c("!" = paste0("Nothing confirms this part of ", fun, "(): ", escape(part))))
    }
  }
  for (i in seq_len(nrow(results$revised))) {
    cli::cli_inform(c(i = paste0(
      "A check was corrected after it first failed (",
      escape(results$revised$file[i]), "): ", escape(results$revised$mistake[i])
    )))
    cli::cli_verbatim(changed_lines(results$revised$before[i], results$revised$after[i]))
  }
  cli::cli_inform(c(
    "",
    " " = "Try it:  {.code try_package(\"{plan$name}\")}",
    " " = "Keep it: {.code keep_package(\"{plan$name}\")}",
    " " = if (is.null(plan$touched)) "Drop it: {.code drop_package(\"{plan$name}\")}"
          else "Undo it: {.code undo_change(\"{plan$name}\")}"
  ))
}

# The lines that differ between two versions of a check.
changed_lines <- function(before, after, most = 12) {
  lines <- lapply(c(before, after), function(x) trimws(strsplit(x, "\n", fixed = TRUE)[[1]]))
  out <- c(
    paste("  before:", setdiff(lines[[1]], lines[[2]]), recycle0 = TRUE),
    paste("  after: ", setdiff(lines[[2]], lines[[1]]), recycle0 = TRUE)
  )
  if (length(out) > most) out <- c(out[seq_len(most)], "  (more changes are in the package's .packsmith file)")
  out
}
