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

# ---- Finding packages by their titles ----------------------------------------

# Search the titles and descriptions of all CRAN packages outside the psychometric
# set, whose functions kb_search() covers. How many other packages rely on one
# counts a little, which brings the established ones to the top.
kb_packages <- function(queries, con, each = 8, most = 20) {
  DBI::dbExecute(con, "CREATE VIRTUAL TABLE IF NOT EXISTS about USING fts5
    (name, title, description, tokenize = 'porter unicode61')")
  DBI::dbExecute(con, "INSERT INTO about SELECT name, title, description FROM packages
    WHERE source = 'cran' AND psychometric = 0 AND NOT EXISTS (SELECT 1 FROM about)")
  found <- lapply(queries, function(query) {
    words <- query_words(query)
    if (length(words) == 0) return(NULL)
    rows <- DBI::dbGetQuery(con, "
      SELECT name, title, description, -bm25(about, 2, 5, 1) AS relevance,
        (SELECT COUNT(*) FROM edges e WHERE e.to_id = name AND e.type = 'depends') AS users
      FROM about WHERE about MATCH ? ORDER BY relevance DESC LIMIT 300",
      list(paste0('"', words, '"', collapse = " OR "))
    )
    score <- rows$relevance / max(rows$relevance, 1e-9) + 0.2 * log1p(rows$users)
    rows <- utils::head(rows[order(-score), ], each)
    rows$rank <- seq_len(nrow(rows))
    rows
  })
  found <- do.call(rbind, found)
  if (is.null(found)) return(data.frame(name = character()))
  found <- found[order(found$rank), ]
  found <- utils::head(found[!duplicated(found$name), ], most)
  rownames(found) <- NULL
  found[c("name", "title", "description", "users")]
}

# Let the AI choose from what the titles bring up. NULL if they bring up nothing.
pick_packages <- function(queries, chat, con) {
  found <- kb_packages(queries, con)
  if (nrow(found) == 0) return(NULL)
  text <- paste0(
    "- ", found$name, " (used by ", found$users, " packages): ", found$title, ". ",
    substr(ifelse(is.na(found$description), "", found$description), 1, 160),
    collapse = "\n"
  )
  type <- ellmer::type_object(
    packages = ellmer::type_array(ellmer::type_string("Name of a package."))
  )
  as.list(ask_ai(chat, prompt("pick.md", packages = text), type)$packages)
}
