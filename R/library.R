draft_dir <- function() packsmith_dir("drafts")
kept_dir <- function() packsmith_dir("kept")
draft_library <- function() packsmith_dir("draft-library")

# Folders that packsmith made, recognised by their marker file.
made_here <- function() {
  paths <- list.dirs(c(draft_dir(), kept_dir()), recursive = FALSE)
  Filter(function(path) identical(read_marker(path)$name, basename(path)), paths)
}

find_made <- function(name) {
  path <- Filter(function(path) basename(path) == name, made_here())
  if (length(path) == 0) {
    cli::cli_abort(c(
      "No package called {.val {name}} was made here.",
      i = "See {.run packsmith::my_packages()} for the ones that were."
    ))
  }
  path[[1]]
}

# Two spellings of one folder must count as the same.
is_kept <- function(path) {
  identical(read_marker(path)$status, "kept") ||
    normalizePath(dirname(path), "/", FALSE) == normalizePath(kept_dir(), "/", FALSE)
}

# Installing or loading a package runs its code, so a package whose build was
# stopped, perhaps because its code was refused, must not get that far.
stop_if_unfinished <- function(path) {
  if (identical(read_marker(path)$status, "unfinished")) {
    cli::cli_abort(c(
      "{.pkg {basename(path)}} was not finished, so it cannot be used.",
      i = "Look at it in {.path {path}}, or remove it with
           {.code drop_package(\"{basename(path)}\")}."
    ))
  }
}

forget_loaded <- function(name) {
  if (name %in% loadedNamespaces()) try(unloadNamespace(name), silent = TRUE)
}

#' The packages you have made
#'
#' @return A data frame with each package's `name`, `title`, `status` (`draft`,
#'   `kept`, or `unfinished` if the build was stopped), the `evidence` behind each
#'   function's numbers, when it was `created`, and its `version`. A kept package
#'   with a changed version that you have not kept yet is listed twice. See
#'   [make_package()] for what the evidence labels mean.
#' @export
my_packages <- function() {
  rows <- lapply(made_here(), function(path) {
    marker <- read_marker(path)
    evidence <- unlist(marker$evidence)
    noted <- vapply(names(evidence), function(fun) {
      confirmed <- unlist(marker$confirmed[[fun]])
      alone <- if (evidence[[fun]] == "matched") confirmed[!is_agreement(confirmed)]
      remark <- c(marker$remarks[[fun]], paste0(names(alone), ": ", alone, recycle0 = TRUE))
      if (length(remark)) paste0(" (", paste(remark, collapse = "; "), ")") else ""
    }, "")
    data.frame(
      name = marker$name,
      title = marker$title %||% "",
      status = marker$status %||% "draft",
      evidence = paste0(names(evidence), ": ", evidence, noted, recycle0 = TRUE) |>
        paste(collapse = ", "),
      created = marker$created %||% "", version = version_of(path)
    )
  })
  if (length(rows) == 0) {
    return(data.frame(
      name = character(), title = character(), status = character(),
      evidence = character(), created = character(), version = character()
    ))
  }
  do.call(rbind, rows)
}

# Where a kept package is installed, or NULL if what is there is something else.
installed_copy <- function(path) {
  marker <- read_marker(path)
  installed <- file.path(marker$library, basename(path))
  ours <- tryCatch(
    identical(
      unname(read.dcf(file.path(installed, "DESCRIPTION"), "Config/packsmith/id")[1, 1]),
      marker$id
    ),
    error = function(e) FALSE, warning = function(w) FALSE
  )
  if (ours) installed
}

#' Try, keep or drop a package you made
#'
#' `try_package()` loads a draft so that you can use it, without adding it to
#' your R library. `keep_package()` installs it like any other package and adds
#' it to your knowledge base, so that later packages can build on it.
#' `drop_package()` deletes it. To go back to the version before a change, use
#' [undo_change()] instead.
#'
#' @param name The package's name, as shown by [my_packages()].
#' @param force Keep the package even though a check failed.
#' @param ask Whether to ask before deleting a package that you kept, or one with
#'   earlier versions. Other drafts are dropped without asking.
#' @return The package's name, invisibly.
#' @export
#' @examples
#' \dontrun{
#' try_package("carelessflags")
#' keep_package("carelessflags")
#' }
try_package <- function(name) {
  path <- find_made(name)
  if (is_kept(path)) {
    library(name, character.only = TRUE)
    return(invisible(name))
  }
  stop_if_unfinished(path)
  forget_loaded(name)
  install_package(path, draft_library())
  library(name, character.only = TRUE, lib.loc = c(draft_library(), .libPaths()))
  invisible(name)
}

#' @rdname try_package
#' @export
keep_package <- function(name, force = FALSE) {
  path <- find_made(name)
  if (is_kept(path)) {
    cli::cli_inform("{.pkg {name}} is already kept.")
    return(invisible(name))
  }
  stop_if_unfinished(path)
  marker <- read_marker(path)
  evidence <- unlist(marker$evidence)
  failed <- names(evidence)[evidence == "failed"]
  if ((length(failed) || length(marker$errors)) && !force) {
    cli::cli_abort(c(
      if (length(failed)) "{.pkg {name}} has failed checks: {.fn {failed}}."
      else "{.pkg {name}} still has errors in R's package check.",
      i = "Its numbers may be wrong. To keep it anyway, use
           {.code keep_package(\"{name}\", force = TRUE)}."
    ))
  }
  # The version that you kept before, if there is one, makes room for this one.
  kept <- file.path(kept_dir(), name)
  replaced <- if (dir.exists(kept)) version_of(kept)
  ours <- if (dir.exists(kept)) installed_copy(kept)
  lib <- if (length(ours)) dirname(ours) else .libPaths()[1]
  forget_loaded(name)
  if (is.null(ours) &&
      (nzchar(system.file(package = name)) || file.exists(file.path(lib, name)))) {
    cli::cli_abort(c(
      "Another package called {.pkg {name}} is already installed.",
      i = "Nothing was changed. Remove that package first if you no longer need it."
    ))
  }

  # A private id shows later that the installed copy is this package.
  id <- basename(tempfile(""))
  description <- file.path(path, "DESCRIPTION")
  fields <- read.dcf(description, keep.white = "Authors@R")
  write.dcf(
    cbind(fields[, colnames(fields) != "Config/packsmith/id", drop = FALSE],
          "Config/packsmith/id" = id),
    description, keep.white = "Authors@R"
  )
  install_package(path, lib)

  if (length(replaced)) set_aside(kept)
  move_folder(path, kept)
  unlink(file.path(draft_library(), name), recursive = TRUE)
  write_marker(kept, status = "kept", id = id, library = lib)
  if (file.exists(kb_path())) {
    con <- kb_open()
    on.exit(DBI::dbDisconnect(con))
    if (length(replaced)) kb_remove(con, name)
    kb_add_kept(con)
  }
  cli::cli_inform(c(
    v = "Kept. Use it with {.code library({name})}.",
    if (length(replaced)) {
      c(i = "It replaces version {replaced}. To get that one back, use
             {.code undo_change(\"{name}\")}.")
    }
  ))
  invisible(name)
}


#' @rdname try_package
#' @export
drop_package <- function(name, ask = TRUE) {
  path <- find_made(name)
  earlier <- length(list.dirs(earlier_dir(name), recursive = FALSE)) > 0
  and_earlier <- if (earlier) " and its earlier versions"
  if (!is_kept(path)) {
    has_kept <- dir.exists(file.path(kept_dir(), name))
    question <- paste0("Delete ", name, and_earlier, "? undo_change() goes back one version instead.")
    if (ask && earlier && !has_kept && choose(question, c("yes", "no")) == "no") {
      cli::cli_inform("{.pkg {name}} was not deleted.")
      return(invisible(name))
    }
    forget_loaded(name)
    unlink(c(path, file.path(draft_library(), name)), recursive = TRUE)
    if (!has_kept) unlink(earlier_dir(name), recursive = TRUE)
    cli::cli_inform(c(v = "Dropped the draft {.pkg {name}}."))
    return(invisible(name))
  }

  question <- paste0("Delete the kept package ", name, ", its source", and_earlier, "?")
  if (ask && choose(question, c("yes", "no")) == "no") {
    cli::cli_inform("{.pkg {name}} was not deleted.")
    return(invisible(name))
  }
  installed <- installed_copy(path)
  forget_loaded(name)
  unlink(c(installed, path, earlier_dir(name)), recursive = TRUE)
  if (file.exists(kb_path())) {
    con <- kb_open()
    on.exit(DBI::dbDisconnect(con))
    kb_remove(con, name)
  }
  cli::cli_inform(c(v = "Deleted {.pkg {name}}."))
  invisible(name)
}

# ---- Kept packages in the knowledge base -------------------------------------

rd_text <- function(rd) squish(paste(unlist(rd), collapse = ""))

# The help topics of a package on disk, in the layout of read_help_page().
read_package_help <- function(path, package) {
  rows <- lapply(tools::Rd_db(dir = path), function(rd) {
    tags <- vapply(rd, function(x) attr(x, "Rd_tag") %||% "", "")
    section <- function(tag) {
      if (tag %in% tags) rd_text(rd[tags == tag][[1]]) else NA_character_
    }
    arguments <- NA_character_
    if ("\\arguments" %in% tags) {
      items <- Filter(
        function(x) identical(attr(x, "Rd_tag"), "\\item"),
        rd[tags == "\\arguments"][[1]]
      )
      arguments <- as.character(jsonlite::toJSON(stats::setNames(
        lapply(items, function(x) rd_text(x[[2]])),
        vapply(items, function(x) rd_text(x[[1]]), "")
      ), auto_unbox = TRUE))
    }
    name <- section("\\name")
    usage <- section("\\usage")
    data.frame(
      id = paste0(package, "::", name), package = package, name = name,
      callable = callable_names(vapply(rd[tags == "\\alias"], rd_text, ""), usage),
      title = section("\\title"), description = section("\\description"),
      usage = usage, arguments = arguments, value = section("\\value"),
      examples = section("\\examples"),
      cited = cited_names(section("\\details"), section("\\references")), url = NA_character_
    )
  })
  out <- do.call(rbind, rows) %||% empty_functions()
  rownames(out) <- NULL
  out
}

kb_add_made <- function(con, path) {
  d <- read.dcf(file.path(path, "DESCRIPTION"))[1, ]
  package <- data.frame(
    name = d[["Package"]], version = d[["Version"]], title = d[["Title"]],
    description = squish(d[["Description"]]), license = d[["License"]],
    url = NA_character_, psychometric = 1L, source = "kept"
  )
  imports <- if ("Imports" %in% names(d)) strsplit(d[["Imports"]], ",\\s*")[[1]]
  package$depends <- list(setdiff(as.character(imports), base_packages()))
  kb_fill(con, package, read_package_help(path, package$name))
}

kb_add_kept <- function(con) {
  for (path in Filter(is_kept, made_here())) kb_add_made(con, path)
  invisible(con)
}

kb_remove <- function(con, name) {
  DBI::dbWithTransaction(con, {
    ids <- DBI::dbGetQuery(con, "SELECT id FROM functions WHERE package = ?", list(name))$id
    DBI::dbExecute(con, "DELETE FROM search WHERE id = ?", list(ids))
    DBI::dbExecute(con, "DELETE FROM edges WHERE from_id = ? OR to_id = ?",
                   list(c(ids, name), c(ids, name)))
    DBI::dbExecute(con, "DELETE FROM functions WHERE package = ?", list(name))
    DBI::dbExecute(con, "DELETE FROM packages WHERE name = ?", list(name))
  })
  invisible(con)
}
