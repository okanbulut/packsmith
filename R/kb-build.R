# "difMH" -> "difMH dif MH"; "fit_rasch" -> "fit_rasch fit rasch"
searchable_name <- function(x) {
  split <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", gsub("[._|]+", " ", x))
  trimws(paste(gsub("|", " ", x, fixed = TRUE), split))
}

# Add packages and functions, with the links and search entries that follow.
kb_fill <- function(con, packages, functions, methods = read_methods()) {
  depends <- packages$depends
  minimum <- packages$minimum %||% lapply(depends, function(x) rep(NA_character_, length(x)))
  links <- packages$links %||% lapply(depends, function(x) character())
  packages[c("depends", "minimum", "links")] <- NULL
  if (is.null(packages$source)) packages$source <- "cran"
  kb_add(con, "packages", packages)
  kb_add(con, "methods", methods)
  kb_add_relations(con)
  kb_add(con, "edges", rbind(
    kb_link(
      rep(packages$name, lengths(depends)), "depends", as.character(unlist(depends)),
      as.character(unlist(minimum))
    ),
    kb_link(rep(packages$name, lengths(links)), "links", as.character(unlist(links)))
  ))
  kb_add_functions(con, functions, methods)
}

kb_link <- function(from, type, to, evidence = rep(NA_character_, length(from))) {
  data.frame(from_id = from, type = rep(type, length(from)), to_id = to, evidence = evidence)
}

# Which functions of psychometric packages the code of other CRAN packages calls. Made by
# data-raw/function-use.R, because it takes the source code of about 4,000 packages.
read_function_use <- function() {
  utils::read.csv(system.file("extdata", "function-use.csv.gz", package = "packsmith"))
}

# Store these calls between functions that the knowledge base knows.
kb_add_uses <- function(con, uses = read_function_use()) {
  topics <- DBI::dbGetQuery(con, "SELECT id, package, callable FROM functions WHERE callable <> ''")
  names <- strsplit(gsub("^\\||\\|$", "", topics$callable), "|", fixed = TRUE)
  known <- rep(topics$id, lengths(names))
  names(known) <- paste0(rep(topics$package, lengths(names)), "::", unlist(names))
  packages <- DBI::dbGetQuery(con, "SELECT name FROM packages")$name
  names(packages) <- packages

  whole <- !grepl("::", uses$from, fixed = TRUE)
  from <- unname(ifelse(whole, packages[uses$from], known[uses$from]))
  to <- unname(known[uses$to])
  edges <- kb_link(from, "calls", to, sub(".*::", "", uses$to))
  edges$type[whole] <- "uses"
  edges <- edges[!is.na(from) & !is.na(to), ]
  kb_add(con, "edges", edges[!duplicated(edges[c("from_id", "type", "to_id")]), ])
}

kb_add_functions <- function(con, functions, methods = read_methods()) {
  if (is.null(functions) || nrow(functions) == 0) return(invisible(con))
  kb_add(con, "functions", functions)
  kb_add(con, "edges", rbind(
    kb_link(functions$package, "contains", functions$id),
    tag_methods(functions, methods)
  ))

  kb_add(con, "search", search_entries(functions))
  invisible(con)
}

search_entries <- function(functions) {
  blank <- function(x) ifelse(is.na(x), "", x)
  data.frame(
    id = functions$id,
    name = searchable_name(paste(functions$package, functions$name, functions$callable)),
    title = blank(functions$title),
    body = paste(
      blank(functions$description), blank(functions$value), blank(functions$arguments)
    ),
    cited = blank(functions$cited %||% NA)
  )
}

#' Build the psychometric knowledge base
#'
#' Reads CRAN's package index and the help pages of every psychometric package,
#' links functions to the psychometric methods they implement, and stores the
#' result in one file. Needs internet access, but no AI key. Run it again at any
#' time to refresh; packages you kept are carried over.
#'
#' The file also holds what every CRAN package needs: other packages, the version
#' of R, and programs such as JAGS. Which functions other packages call comes with
#' packsmith, because reading the source code of thousands of packages takes long.
#'
#' @param path Where to store the knowledge base.
#' @return The path, invisibly.
#' @export
#' @examples
#' \dontrun{
#' kb_build()
#' kb_search("differential item functioning")
#' }
kb_build <- function(path = kb_path()) {
  cli::cli_progress_step("Reading CRAN's package index")
  index <- fetch_all(c(
    "CRAN's package index" = paste0(cran_mirror, "/web/packages/packages.rds"),
    "the Psychometrics task view" = paste0(cran_mirror, "/web/views/Psychometrics.html")
  ))
  if (any(lengths(index) == 0)) {
    cli::cli_abort(c(
      "Could not reach CRAN, so the knowledge base was not built.",
      i = "Check your internet connection. Any existing knowledge base is unchanged."
    ))
  }
  packages <- read_cran_packages(index[[1]])
  chosen <- select_psychometric(
    packages, read_task_view(index[[2]]), read_exclusions()$package
  )
  packages$psychometric <- as.integer(packages$name %in% chosen)

  cli::cli_progress_step("Downloading help pages for {length(chosen)} packages")
  pages <- fetch_help_pages(chosen)

  cli::cli_progress_step("Reading {length(pages)} help pages")
  functions <- do.call(rbind, Map(read_help_page, pages, names(pages)))

  cli::cli_progress_step("Storing {nrow(functions)} help topics and their links")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fresh <- tempfile("kb", tmpdir = dirname(path))
  con <- kb_create(fresh)
  on.exit(unlink(fresh))
  kb_fill(con, packages, functions)
  kb_add_uses(con)
  kb_add_kept(con)
  kb_add(con, "meta", data.frame(
    key = c("built", "psychometric_packages", "help_topics"),
    value = c(format(Sys.Date()), length(pages), nrow(functions))
  ))
  DBI::dbExecute(con, "INSERT INTO search (search) VALUES ('optimize')")
  DBI::dbExecute(con, "VACUUM")
  DBI::dbDisconnect(con)
  file.rename(fresh, path)
  invisible(path)
}

help_page_urls <- function(packages) {
  urls <- sprintf("%s/web/packages/%s/refman/%s.html", cran_mirror, packages, packages)
  stats::setNames(urls, packages)
}

# A page that fails is tried once more. If more than a few still fail, stop: a
# partial knowledge base must not replace a good one.
fetch_help_pages <- function(packages, allowed = 5) {
  urls <- help_page_urls(packages)
  pages <- fetch_all(urls)
  missing <- lengths(pages) == 0
  if (any(missing)) {
    pages[missing] <- fetch_all(urls[missing])
    missing <- lengths(pages) == 0
  }
  if (sum(missing) > allowed) {
    cli::cli_abort(c(
      "{sum(missing)} of {length(packages)} help pages could not be downloaded, so
       the knowledge base was not built.",
      i = "Check your internet connection and try again. Any existing knowledge
           base is unchanged."
    ))
  }
  pages[!missing]
}
