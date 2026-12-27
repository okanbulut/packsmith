# How much each signal counts. Chosen with data-raw/search-check.R.
search_weights <- list(
  name = 4, title = 5, body = 1, method = 0.5, users = 0.1, demote = 0.5
)

stop_words <- c(
  "a", "an", "and", "are", "as", "at", "be", "between", "by", "can", "compute",
  "calculate", "data", "do", "each", "find", "for", "from", "function", "get",
  "have", "how", "i", "in", "into", "is", "it", "me", "my", "need", "of", "on",
  "many", "or", "package", "r", "s", "should", "that", "the", "their", "them", "then", "this",
  "to", "use", "using", "want", "what", "when", "which", "who", "with"
)

query_words <- function(query) {
  words <- strsplit(tolower(gsub("[^[:alnum:]]+", " ", query)), " ")[[1]]
  setdiff(unique(words[nzchar(words)]), stop_words)
}

# Methods whose synonyms appear in the query.
query_methods <- function(query, con) {
  methods <- DBI::dbReadTable(con, "methods")
  if (nrow(methods) == 0) return(character())
  # People rarely type acronyms in capitals, so look at both spellings.
  ask <- data.frame(id = "query", title = query, description = toupper(query))
  unique(tag_methods(ask, methods)$to_id)
}

no_matches <- function() {
  data.frame(
    id = character(), title = character(), methods = character(),
    license = character(), url = character(), score = numeric()
  )
}

#' Search the knowledge base
#'
#' Finds functions by plain-language description. Works offline and needs no AI
#' key once the knowledge base has been built with [kb_build()].
#'
#' @param query What you are looking for, in plain language.
#' @param n The largest number of results to return.
#' @param package Look only in this package, such as `"mirt"`. By default, in all
#'   psychometric packages and the packages you kept.
#' @param con A connection from `kb_open()`. Opened for you by default.
#' @return A data frame with the best matches first: `id` (package and help
#'   topic), `title`, the psychometric `methods` it is linked to, the package's
#'   `license`, a `url` for the help page, and a relevance `score`.
#' @export
#' @examples
#' \dontrun{
#' kb_search("coefficient omega with confidence intervals")
#' kb_search("person fit", package = "mirt")
#' }
kb_search <- function(query, n = 10, package = NULL, con = NULL) {
  w <- getOption("packsmith.search_weights", search_weights)
  if (is.null(con)) {
    con <- kb_open()
    on.exit(DBI::dbDisconnect(con))
  }
  query <- paste(query, collapse = " ")
  words <- query_words(query)
  if (length(words) == 0) return(no_matches())

  # Packages read later, on request, are found only when asked for by name.
  within <- if (is.null(package)) {
    DBI::dbGetQuery(con, "SELECT name FROM packages WHERE psychometric = 1")$name
  } else {
    package
  }
  within <- as.character(jsonlite::toJSON(within))
  text <- DBI::dbGetQuery(con, "
    SELECT id, -bm25(search, 0, ?, ?, ?) AS relevance FROM search
    WHERE search MATCH ? AND id IN (
      SELECT id FROM functions WHERE package IN (SELECT value FROM json_each(?)))
    ORDER BY relevance DESC LIMIT 500",
    list(w$name, w$title, w$body, paste0('"', words, '"', collapse = " OR "), within)
  )
  methods <- query_methods(query, con)
  linked <- DBI::dbGetQuery(con, "
    SELECT from_id AS id, COUNT(*) AS shared FROM edges
    WHERE type = 'implements' AND to_id IN (SELECT value FROM json_each(?))
      AND from_id IN (
        SELECT id FROM functions WHERE package IN (SELECT value FROM json_each(?)))
    GROUP BY from_id",
    list(as.character(jsonlite::toJSON(as.character(methods))), within)
  )

  found <- merge(text, linked, by = "id", all = TRUE)
  if (nrow(found) == 0) return(no_matches())
  found$relevance[is.na(found$relevance)] <- 0
  found$shared[is.na(found$shared)] <- 0
  best <- max(found$relevance, 1)

  info <- DBI::dbGetQuery(con, "
    SELECT f.id, f.title, f.callable, f.url, p.license,
      (SELECT COUNT(*) FROM edges e WHERE e.to_id = f.package AND e.type = 'depends') AS users,
      (SELECT group_concat(e.to_id, ', ') FROM edges e
       WHERE e.from_id = f.id AND e.type = 'implements') AS methods
    FROM functions f JOIN packages p ON p.name = f.package
    WHERE f.id = ?", list(found$id))
  found <- merge(found, info, by = "id")

  # Relevance of the words, then shared methods, then how widely the package is
  # used. Data sets, overview pages and internal helpers come later.
  aside <- !nzchar(found$callable) | grepl("^\\(?internal", found$title, ignore.case = TRUE)
  found$score <- found$relevance / best +
    w$method * pmin(found$shared, 3) / max(1, min(length(methods), 3)) +
    w$users * log1p(found$users) - w$demote * aside
  found$methods[is.na(found$methods)] <- ""
  found <- found[order(-found$score, found$id), ]
  found$score <- round(found$score, 3)
  rownames(found) <- NULL
  utils::head(found[names(no_matches())], n)
}

split_ids <- function(ids) {
  # A plan that builds on nothing has no ids at all.
  parts <- strsplit(as.character(ids), "::", fixed = TRUE)
  data.frame(
    package = vapply(parts, `[`, "", 1),
    name = vapply(parts, function(x) if (length(x) == 2) x[2] else NA_character_, "")
  )
}

# The help topics that document "package::function", if it really is a function.
kb_topics <- function(id, con) {
  part <- split_ids(id)
  if (is.na(part$name)) return(character())
  DBI::dbGetQuery(
    con,
    "SELECT id FROM functions WHERE package = ? AND instr(callable, ?) > 0",
    list(part$package, paste0("|", part$name, "|"))
  )$id
}

kb_has <- function(ids, con) {
  vapply(ids, function(id) length(kb_topics(id, con)) > 0, logical(1), USE.NAMES = FALSE)
}

# Functions from other packages that implement the same method.
kb_alternatives <- function(id, con, n = 10) {
  topics <- kb_topics(id, con)
  if (length(topics) == 0) return(character())
  DBI::dbGetQuery(con, "
    SELECT f.id, COUNT(DISTINCT b.to_id) AS shared FROM edges a
    JOIN edges b ON b.to_id = a.to_id AND b.type = 'implements'
    JOIN functions f ON f.id = b.from_id
    WHERE a.from_id = ? AND a.type = 'implements'
      AND f.package <> ? AND f.callable <> ''
    GROUP BY f.id ORDER BY shared DESC, f.id LIMIT ?",
    list(topics[1], split_ids(id)$package, n)
  )$id
}
