# Packages that a request names, or that the AI suggests, can come from anywhere
# on CRAN. The knowledge base has the functions of psychometric packages from the
# start, and reads about any other package when it is first needed.

# Packages with their names spelled as on CRAN, or as installed. Unknown names are
# left out.
real_packages <- function(names, con) {
  names <- names[vapply(names, valid_package_name, NA)]
  if (length(names) == 0) return(character())
  known <- DBI::dbGetQuery(con, "SELECT name FROM packages")$name
  found <- known[match(tolower(names), tolower(known))]
  installed <- nzchar(vapply(names, function(p) system.file(package = p), ""))
  found[is.na(found) & installed] <- names[is.na(found) & installed]
  unique(found[!is.na(found)])
}

# Read about the packages whose functions are not in the knowledge base yet.
# Returns the packages that have functions to offer.
kb_learn <- function(packages, con) {
  has_functions <- function() {
    DBI::dbGetQuery(con, "SELECT DISTINCT package FROM functions")$package
  }
  on_cran <- DBI::dbGetQuery(con, "SELECT name FROM packages WHERE source = 'cran'")$name
  new <- setdiff(intersect(packages, on_cran), has_functions())
  if (length(new)) {
    cli::cli_inform(c(">" = "Reading about {.pkg {new}} on CRAN"))
    pages <- fetch_all(help_page_urls(new))
    pages <- pages[lengths(pages) > 0]
    kb_add_functions(con, do.call(rbind, Map(read_help_page, pages, names(pages))))
  }
  installed <- nzchar(vapply(packages, function(p) system.file(package = p), ""))
  packages[packages %in% has_functions() | installed]
}

# Words of a request that are also names of packages, for the AI to judge: in
# "careless survey respondents" both adjectives are, but neither is meant.
names_in_request <- function(description, con, most = 20) {
  words <- regmatches(description, gregexpr("[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]", description))[[1]]
  words <- setdiff(unique(tolower(words)), stop_words)
  found <- DBI::dbGetQuery(
    con, "SELECT name, title FROM packages WHERE lower(name) = ?", list(words)
  )
  if (nrow(found) == 0) return("(none)")
  paste0("- ", found$name, " (", found$title, ")")[seq_len(min(most, nrow(found)))] |>
    paste(collapse = "\n")
}

# The functions of one package that suit the queries, and the names of the others.
describe_package <- function(package, queries, con, n = 8, others = 250) {
  own <- kb_topics(paste0(package, "::", package), con)
  ids <- utils::head(unique(c(own, best_matches(queries, con, n, package = package))), n)
  callable <- DBI::dbGetQuery(
    con, "SELECT id, callable FROM functions WHERE package = ? AND callable <> ''",
    list(package)
  )
  rest <- unlist(strsplit(callable$callable[!callable$id %in% ids], "|", fixed = TRUE))
  if (nrow(callable) == 0) rest <- sort(exports(package))
  rest <- unique(rest[nzchar(rest)])
  paste(c(
    if (length(ids)) describe_functions(ids, con),
    if (length(rest)) {
      paste0("- ", package, " also has: ", paste(utils::head(rest, others), collapse = ", "),
             if (length(rest) > others) ", and more")
    }
  ), collapse = "\n")
}
