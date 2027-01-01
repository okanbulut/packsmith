# How much each signal counts. Chosen with data-raw/search-check.R.
search_weights <- list(
  name = 4, title = 5, body = 1, cited = 4, method = 0.5, users = 0.1, calls = 0.4, demote = 0.5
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

# The index keeps only the stem of a word, so that "scores" finds "score". These words share
# a stem but mean different things in psychometrics. Each row is one stem.
same_stem <- list(
  c("equat(e|es|ed|ing|ings)", "equations?"),
  c("discriminat(e|es|ed|ing|ion|ions)", "discriminants?"),
  c("ordinal", "ordinations?"),
  c("covariances?", "covariates?"),
  c("correspondences?", "correspond(s|ed|ing)?"),
  c("persons?", "personal", "personality"),
  c("indices", "indicators?", "indicat(e|es|ed|ing|ion|ions)"),
  c("general|generally|generali[sz](e|es|ed|ing|ation|ations)", "generat(e|es|ed|ing|ion|or|ors)", "generic")
)

# The meanings a word can be told apart by: a pattern for its own, or nothing.
own_meaning <- function(word) {
  patterns <- unlist(same_stem)
  patterns[vapply(patterns, function(p) grepl(paste0("^(", p, ")$"), word), logical(1))]
}

# Take back what a word of the query added to the texts that only hold another word with
# the same stem. The relevance of a text is the sum over the words, so this is exact.
without_mixups <- function(text, words, con, w) {
  for (word in words) {
    own <- own_meaning(word)
    if (length(own) == 0) next
    alone <- DBI::dbGetQuery(con, "
      SELECT id, name || ' ' || title || ' ' || body AS words,
        -bm25(search, 0, ?, ?, ?, ?) AS relevance FROM search WHERE search MATCH ?",
      list(w$name, w$title, w$body, w$cited, paste0('"', word, '"')))
    alone <- alone[!grepl(paste0("(?i)(?<![a-z])(", own, ")(?![a-z])"), alone$words, perl = TRUE), ]
    at <- match(text$id, alone$id)
    text$relevance <- text$relevance - ifelse(is.na(at), 0, alone$relevance[at])
  }
  text[text$relevance > 1e-9, ]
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
    license = character(), used_by = integer(), url = character(), score = numeric()
  )
}

#' Search the knowledge base
#'
#' Finds functions by plain-language description, or by the author of a method, such as
#' "Horn's method for the number of factors". Works offline and needs no AI key once the
#' knowledge base has been built with [kb_build()].
#'
#' @param query What you are looking for, in plain language.
#' @param n The largest number of results to return.
#' @param package Look only in this package, such as `"mirt"`. By default, in all
#'   psychometric packages and the packages you kept.
#' @param con A connection from `kb_open()`. Opened for you by default.
#' @return A data frame with the best matches first: `id` (package and help
#'   topic), `title`, the psychometric `methods` it is linked to, the package's
#'   `license`, how many other CRAN packages call it (`used_by`), a `url` for the help
#'   page, and a relevance `score`. Printing it also names other methods that answer the
#'   same question.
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
    SELECT id, -bm25(search, 0, ?, ?, ?, ?) AS relevance FROM search
    WHERE search MATCH ? AND id IN (
      SELECT id FROM functions WHERE package IN (SELECT value FROM json_each(?)))
    ORDER BY relevance DESC LIMIT 500",
    list(w$name, w$title, w$body, w$cited, paste0('"', words, '"', collapse = " OR "), within)
  )
  text <- without_mixups(text, words, con, w)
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
      (SELECT COUNT(*) FROM edges e WHERE e.to_id = f.id AND e.type = 'uses') AS used_by,
      (SELECT group_concat(e.to_id, ', ') FROM edges e
       WHERE e.from_id = f.id AND e.type = 'implements') AS methods
    FROM functions f JOIN packages p ON p.name = f.package
    WHERE f.id = ?", list(found$id))
  found <- merge(found, info, by = "id")

  # How well the words and methods fit. How many packages need this one, and call this very
  # function, counts only as far as it fits, or popular functions come up in every search.
  # Data sets, overview pages and internal helpers come later.
  aside <- !nzchar(found$callable) | grepl("^\\(?internal", found$title, ignore.case = TRUE)
  fit <- found$relevance / best +
    w$method * pmin(found$shared, 3) / max(1, min(length(methods), 3))
  popular <- w$users * log1p(found$users) + w$calls * log1p(found$used_by)
  found$score <- fit + popular * fit / max(fit) - w$demote * aside
  found$methods[is.na(found$methods)] <- ""
  found <- found[order(-found$score, found$id), ]
  found$score <- round(found$score, 3)
  rownames(found) <- NULL
  # Other methods that answer the same question, for the reader to look at too.
  also <- kb_relations(methods, con, "alternative")
  structure(
    utils::head(found[names(no_matches())], n),
    also = setdiff(c(also$from_id, also$to_id), methods),
    class = c("packsmith_matches", "data.frame")
  )
}

#' @export
print.packsmith_matches <- function(x, ...) {
  NextMethod()
  also <- attr(x, "also")
  if (length(also)) {
    cat("See also: ", paste(gsub("_", " ", also), collapse = ", "),
        " (the same question, answered in another way)\n", sep = "")
  }
  invisible(x)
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
    SELECT f.id, COUNT(DISTINCT b.to_id) AS shared,
      (SELECT COUNT(*) FROM edges e WHERE e.to_id = f.id AND e.type = 'uses') AS used_by
    FROM edges a
    JOIN edges b ON b.to_id = a.to_id AND b.type = 'implements'
    JOIN functions f ON f.id = b.from_id
    WHERE a.from_id = ? AND a.type = 'implements'
      AND f.package <> ? AND f.callable <> ''
    GROUP BY f.id ORDER BY shared DESC, used_by DESC, f.id LIMIT ?",
    list(topics[1], split_ids(id)$package, n)
  )$id
}

# Do these two functions belong to the same method, or to methods that give the same
# numbers, and does one call the other, also through others? Then they agree with each
# other whether they are right or wrong.
# Returns the caller first, or nothing if they are independent.
rests_on <- function(one, other, con) {
  topics <- c(kb_topics(one, con)[1], kb_topics(other, con)[1])
  if (anyNA(topics)) return(character())
  shared <- DBI::dbGetQuery(con, "
    SELECT COUNT(*) AS n FROM edges a JOIN edges b ON b.type = 'implements'
    WHERE a.type = 'implements' AND a.from_id = ? AND b.from_id = ?
      AND (a.to_id = b.to_id OR EXISTS (
        SELECT 1 FROM edges r WHERE r.type IN ('kind_of', 'same_if', 'close_if')
          AND ((r.from_id = a.to_id AND r.to_id = b.to_id) OR
               (r.from_id = b.to_id AND r.to_id = a.to_id))))", as.list(topics))$n
  if (shared == 0) return(character())
  reaches <- function(from, to) {
    DBI::dbGetQuery(con, "
      WITH RECURSIVE called(id) AS (
        SELECT to_id FROM edges WHERE type = 'calls' AND from_id = ?
        UNION SELECT e.to_id FROM edges e JOIN called c ON e.from_id = c.id WHERE e.type = 'calls')
      SELECT COUNT(*) AS n FROM called WHERE id = ?", list(from, to))$n > 0
  }
  if (reaches(topics[1], topics[2])) return(c(one, other))
  if (reaches(topics[2], topics[1])) return(c(other, one))
  character()
}

# Everything a package needs, at every level, the nearest first.
kb_needs <- function(package, con) {
  found <- package
  last <- package
  while (length(last)) {
    more <- DBI::dbGetQuery(con, "
      SELECT DISTINCT to_id FROM edges WHERE type IN ('depends', 'links')
        AND from_id IN (SELECT value FROM json_each(?)) ORDER BY to_id",
      list(as.character(jsonlite::toJSON(last))))$to_id
    last <- setdiff(more, found)
    found <- c(found, last)
  }
  setdiff(found, package)
}

# What it takes to install each of these packages: the others it brings that are not
# installed yet, programs other than R, and whether this version of R will do.
kb_cost <- function(packages, con) {
  rows <- lapply(packages, function(package) {
    if (is_installed(package)) return(data.frame(brings = 0L, programs = "", fits = TRUE))
    others <- kb_needs(package, con)
    others <- others[!is_installed(others)]
    all <- DBI::dbGetQuery(con, "
      SELECT needs_r, system FROM packages WHERE name IN (SELECT value FROM json_each(?))",
      list(as.character(jsonlite::toJSON(c(package, others)))))
    data.frame(
      brings = length(others), programs = toString(programs_in(all$system)),
      fits = all(package_version(all$needs_r[!is.na(all$needs_r)]) <= getRversion())
    )
  })
  do.call(rbind, c(list(data.frame(brings = integer(), programs = character(), fits = logical())), rows))
}

# Packages name their system requirements in free text. Compilers and libraries are left
# out: on Windows and a Mac, CRAN's packages come ready to use.
programs_in <- function(text) {
  known <- c("JAGS", "WinBUGS", "OpenBUGS", "CmdStan", "Java", "Python", "Julia", "Mplus", "ConQuest")
  text <- text[!is.na(text) & !grepl("optional", text, ignore.case = TRUE)]
  known[vapply(known, function(x) any(grepl(paste0("\\b", x, "\\b"), text, ignore.case = TRUE)), NA)]
}
