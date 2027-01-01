# ---- Versions ----------------------------------------------------------------

# Versions that were replaced, one folder for each.
earlier_dir <- function(name) packsmith_dir("earlier", name)

version_of <- function(path) {
  file <- file.path(path, "DESCRIPTION")
  if (file.exists(file)) read.dcf(file, "Version")[[1]] else ""
}

next_version <- function(name) {
  paths <- c(
    file.path(c(draft_dir(), kept_dir()), name),
    list.dirs(earlier_dir(name), recursive = FALSE)
  )
  paths <- paths[file.exists(file.path(paths, "DESCRIPTION"))]
  parts <- unlist(max(package_version(vapply(paths, version_of, ""))))
  parts[length(parts)] <- parts[length(parts)] + 1L
  paste(parts, collapse = ".")
}

move_folder <- function(from, to) {
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(to) || !suppressWarnings(file.rename(from, to))) {
    cli::cli_abort("Could not move {.path {from}} to {.path {to}}.")
  }
  invisible(to)
}

set_aside <- function(path) {
  move_folder(path, file.path(earlier_dir(basename(path)), version_of(path)))
}

# ---- Planning a change -------------------------------------------------------

saved_plan <- function(path) {
  marker <- read_marker(path)
  if (is.null(marker$plan)) {
    cli::cli_abort(c(
      "{.pkg {marker$name}} was made by an earlier version of packsmith, which did
       not save what a change needs.",
      i = "Make it again with {.fn make_package}. The request was:
           {.val {marker$description}}"
    ))
  }
  new_plan(jsonlite::fromJSON(marker$plan, simplifyVector = FALSE), marker$description)
}

change_type <- function() {
  text <- ellmer::type_string
  whole <- plan_type()@properties
  ellmer::type_object(
    title = text("A new title, only if the old one no longer fits.", required = FALSE),
    functions = whole$functions,
    remove = ellmer::type_array(text("Name of a function to delete.")),
    checks = whole$checks,
    left_out = whole$left_out
  )
}

names_of <- function(functions) vapply(functions, function(f) f$name, "")
checked_functions <- function(checks) vapply(checks, function(check) check$fun, "")

# The old plan with the change worked in. `touched` names the functions that are
# new or different, and `was` gives the old numbers of the checks that stay.
merge_change <- function(old, reply) {
  new <- reply$functions
  names(new) <- names_of(new)
  before <- names_of(old$functions)
  remove <- sub("\\(.*", "", as.character(unlist(reply$remove)))
  plan <- old
  plan$functions <- c(
    lapply(old$functions, function(f) new[[f$name]] %||% f)[!before %in% remove],
    unname(new[setdiff(names(new), before)])
  )
  plan$was <- which(!checked_functions(old$checks) %in% c(names(new), remove))
  plan$checks <- c(old$checks[plan$was], reply$checks)
  plan$title <- if (nzchar(trimws(reply$title %||% ""))) reply$title else old$title
  plan$left_out <- c(old$left_out, reply$left_out)
  plan$touched <- names(new)
  plan$removed <- remove
  plan$stray <- setdiff(checked_functions(reply$checks), names(new))
  plan$unknown <- setdiff(remove, before)
  plan
}

change_problems <- function(plan) {
  c(
    if (length(c(plan$touched, plan$removed)) == 0) "The plan changes nothing.",
    sprintf("There is no function %s() to remove.", plan$unknown),
    sprintf(
      "There is a check for %s(), which is not among the functions that change. Add the function too, or leave out the check.",
      plan$stray
    )
  )
}

plan_change <- function(old, change, chat, con) {
  chat <- fresh_chat(chat)
  found <- find_functions(
    paste0(
      old$description, "\n\nThis package exists already. Give search phrases and ",
      "suggested packages only for this change to it: ", change
    ),
    topic = change, chat = chat, con = con,
    also = setdiff(split_ids(c(planned_uses(old), planned_comparisons(old)))$package, "")
  )
  if (!is.null(found$question)) {
    return(new_plan(list(question = found$question, functions = list()), change))
  }
  plan <- ask_for_plan(
    chat,
    with_definitions(prompt(
      "change.md", rules = prompt("rules.md"), plan = plan_as_text(old),
      change = change, candidates = found$candidates, named = found$named_text
    ), union(unlist(old$methods), found$methods), follow = TRUE),
    change_type(),
    read = function(reply) tidy_plan(merge_change(old, reply), found$named),
    problems_in = function(plan) c(change_problems(plan), plan_problems(plan, con, found$named)), con,
    failure = "The AI could not produce a usable plan for this change.",
    hint = c(i = "Nothing was changed. Try again, or describe the change in more detail.")
  )
  plan$named <- found$named
  plan$methods <- union(unlist(old$methods), found$methods)
  add_reference(
    new_plan(plan, paste0(old$description, "\n\nLater change: ", change)), con
  )
}

# The part of a plan that is about some of its functions.
part_of_plan <- function(plan, functions) {
  plan$functions <- Filter(function(f) f$name %in% functions, plan$functions)
  plan$checks <- Filter(function(check) check$fun %in% functions, plan$checks)
  plan
}

print_change <- function(plan, old) {
  before <- names_of(old$functions)
  after <- names_of(plan$functions)
  line <- function(label, names) {
    if (length(names)) {
      cat(strwrap(paste0(label, ": ", paste0(names, "()", collapse = ", ")), exdent = 4), sep = "\n")
    }
  }
  cat("Change to ", plan$name, "\n\n", sep = "")
  line("New", setdiff(plan$touched, before))
  line("Changed", intersect(plan$touched, before))
  line("Removed", plan$removed)
  line("Stays as it is", setdiff(after, plan$touched))
  cat("\n")
  if (length(plan$touched)) print(part_of_plan(plan, plan$touched))
}

# ---- Making a change ---------------------------------------------------------

# Rewrite only the functions that the change touches.
write_change <- function(path, plan, chat) {
  files <- read_code(path)
  stays <- setdiff(names_of(plan$functions), plan$touched)
  if (length(plan$touched)) {
    ask <- with_definitions(paste0(
      prompt(
        "code.md", plan = plan_as_text(plan),
        help = help_as_text(plan, planned_uses(part_of_plan(plan, plan$touched)))
      ),
      "\n\n",
      prompt(
        "change-code.md", functions = paste0(plan$touched, "()", collapse = ", "),
        code = paste0("### ", names(files), ".R\n\n", unlist(files), collapse = "\n\n")
      )
    ), plan$methods, follow = TRUE)
    new <- ask_for_code(chat, ask, plan, files[names(files) %in% stays])
    write_code(path, new[plan$touched])
  }
  unlink(file.path(path, "R", paste0(plan$removed, ".R")))
  write_description(path, plan, imports_of(read_code(path)))
}

# Checks are numbered as in the plan. Drop those of functions that changed, and
# give the others their new numbers. Returns the old and new names of the files.
renumber_checks <- function(path, plan) {
  dir <- file.path(path, "tests", "testthat")
  files <- list.files(dir, "^test-.*\\.R$")
  part <- check_parts(files)
  # A case with a known answer has no number in the plan. It is written again if it
  # calls a function that changes.
  known <- files[is_known(part$which)]
  affected <- vapply(known, function(file) {
    length(known_functions(known_code(file.path(dir, file)), c(plan$touched, plan$removed))) > 0
  }, NA)
  unlink(file.path(dir, known[affected]))
  files <- files[!is_known(part$which)]
  part <- part[!is_known(part$which), ]
  text <- lapply(file.path(dir, files), readLines, encoding = "UTF-8", warn = FALSE)
  stays <- part$fun %in% setdiff(names_of(plan$functions), plan$touched)
  now <- ifelse(
    part$which == "missing", files,
    check_file(part$fun, match(part$which, as.character(plan$was)))
  )
  gone <- !is.na(part$fun) & part$fun %in% c(plan$touched, plan$removed)
  unlink(file.path(dir, files[stays | gone]))
  for (i in which(stays)) {
    writeLines(text[[i]], file.path(dir, now[i]), useBytes = TRUE)
  }
  same <- known[!affected]
  data.frame(old = c(files[stays], same), new = c(now[stays], same))
}

#' Change a package you made
#'
#' Say what should be different, in plain language. packsmith plans the change,
#' shows you what is new, what changes and what stays, and after your yes rewrites
#' only that. Then every check runs again, also those of the functions that stay
#' the same.
#'
#' The version before the change is always kept: `undo_change()` brings it back.
#' If you had already kept the package, the installed version stays in use until
#' you keep the new one with [keep_package()].
#'
#' @param name The package's name, as shown by [my_packages()].
#' @param change What should change, in plain language.
#' @inheritParams make_package
#' @return `change_package()` returns the path of the changed package, or `NULL`
#'   if you cancelled. `undo_change()` returns the package's name. Both invisibly.
#' @export
#' @examples
#' \dontrun{
#' change_package("itemlens", "Add a plot of the item curves")
#' undo_change("itemlens")
#' }
change_package <- function(name, change, chat = NULL, ask = interactive()) {
  path <- find_made(name)
  stop_if_unfinished(path)
  old <- saved_plan(path)
  change <- trimws(paste(change, collapse = "\n"))
  if (!nzchar(change)) {
    cli::cli_abort("Say what should change, for example {.val add a plot of the item curves}.")
  }
  con <- kb_open()
  on.exit(DBI::dbDisconnect(con))
  chat <- get_chat(chat)
  started <- Sys.time()

  plan <- agree_on_plan(change, chat, con, ask, old)
  if (is.null(plan)) {
    cli::cli_inform("Cancelled. Nothing was changed.")
    return(invisible(NULL))
  }
  plan$version <- next_version(name)

  # Work on a copy, so that the package is untouched until the change is done.
  work <- packsmith_dir("changing", name)
  unlink(work, recursive = TRUE)
  dir.create(dirname(work), recursive = TRUE, showWarnings = FALSE)
  file.copy(path, dirname(work), recursive = TRUE)
  marker <- read_marker(path)
  file.copy(file.path(path, marker_file), file.path(work, marker_file), overwrite = TRUE)

  approve <- approver(ask)
  coder <- fresh_chat(chat)
  if (length(plan$touched)) cli::cli_inform(c(">" = "Writing the code"))
  write_change(work, plan, coder)
  plan <- without_unused(plan, read_code(work))
  renamed <- renumber_checks(work, plan)
  corrected <- as.data.frame(marker$corrected_checks)
  corrected <- corrected[corrected$file %in% renamed$old, , drop = FALSE]
  corrected$file <- renamed$new[match(corrected$file, renamed$old)]
  write_marker(
    work, title = plan$title, description = plan$description, plan = plan_as_text(plan),
    status = "unfinished", id = NULL, library = NULL, changed_from = version_of(path),
    created = format(Sys.time(), "%Y-%m-%d %H:%M")
  )
  if (length(plan$touched)) {
    cli::cli_inform(c(">" = "Writing checks for the numbers, without looking at the code"))
    plan <- write_checks(plan, chat, work, only = plan$touched, con = con, ask = ask)
    write_known(plan, chat, work)
  }
  done <- finish_build(plan, chat, coder, work, approve, corrected)

  if (!is_kept(path)) set_aside(path)
  path <- move_folder(work, file.path(draft_dir(), name))
  report(plan, done, started, path)
  invisible(path)
}

#' @rdname change_package
#' @export
undo_change <- function(name) {
  path <- find_made(name)
  from <- read_marker(path)$changed_from
  if (is.null(from)) {
    cli::cli_abort("This is the first version of {.pkg {name}}, so there is nothing to undo.")
  }
  draft <- file.path(draft_dir(), name)
  kept <- file.path(kept_dir(), name)
  earlier <- file.path(earlier_dir(name), from)
  from_kept <- !is_kept(path) && dir.exists(kept) && identical(version_of(kept), from)
  if (!from_kept && !dir.exists(earlier)) {
    cli::cli_abort("Version {from} of {.pkg {name}} is no longer there.")
  }

  forget_loaded(name)
  unlink(c(draft, file.path(draft_library(), name)), recursive = TRUE)
  if (from_kept) {
    cli::cli_inform(c(v = "Undone. You have version {from} of {.pkg {name}}, which you kept."))
    return(invisible(name))
  }
  move_folder(earlier, draft)
  write_marker(draft, status = "draft", id = NULL, library = NULL)
  cli::cli_inform(c(
    v = "Version {from} of {.pkg {name}} is back as a draft.",
    if (dir.exists(kept)) {
      c(i = "Version {version_of(kept)} stays installed until you use
             {.code keep_package(\"{name}\")}.")
    }
  ))
  invisible(name)
}
