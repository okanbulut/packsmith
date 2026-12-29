# How psychometric methods relate, reviewed by a psychometrician. Each row says something
# about `method` and `other`, by the relation:
#   kind_of      method is a kind of the other
#   part_of      method is a step or tool in the other
#   alternative  both answer the same question, with different numbers
#   same_if      method gives the same numbers as the other, on the condition in `note`
#   close_if     nearly the same numbers, on the condition in `note`
read_relations <- function() {
  utils::read.csv(system.file("extdata", "relations.csv", package = "packsmith"))
}

method_links <- c("kind_of", "part_of", "alternative", "same_if", "close_if")

# Store them as links between methods, in place of those that are there.
kb_add_relations <- function(con, relations = read_relations()) {
  DBI::dbExecute(con, "DELETE FROM edges WHERE type IN (SELECT value FROM json_each(?))",
                 list(as.character(jsonlite::toJSON(method_links))))
  kb_add(con, "edges", data.frame(
    from_id = relations$method, type = relations$relation, to_id = relations$other,
    evidence = relations$note
  ))
}

# The relations of these methods to any others, those that say most first. Two methods
# that agree on a condition are not listed as alternatives as well.
kb_relations <- function(methods, con, types = c("same_if", "close_if", "alternative")) {
  rows <- DBI::dbGetQuery(con, "
    SELECT * FROM edges WHERE type IN (SELECT value FROM json_each(?1))
      AND (from_id IN (SELECT value FROM json_each(?2)) OR to_id IN (SELECT value FROM json_each(?2)))",
    list(as.character(jsonlite::toJSON(types)), as.character(jsonlite::toJSON(as.character(methods))))
  )
  rows <- rows[order(match(rows$type, types), rows$from_id, rows$to_id), ]
  pair <- paste(pmin(rows$from_id, rows$to_id), pmax(rows$from_id, rows$to_id))
  rows[!(rows$type == "alternative" & duplicated(pair)), ]
}

# The functions that fit a method best, one of each package, as "package::function".
functions_for <- function(method, con, n = 3) {
  linked <- DBI::dbGetQuery(con, "
    SELECT f.id, f.package, f.name, f.callable FROM edges e JOIN functions f ON f.id = e.from_id
    WHERE e.type = 'implements' AND e.to_id = ? AND f.callable <> ''", list(method))
  found <- kb_search(gsub("_", " ", method), n = 100, con = con)$id
  linked <- linked[match(intersect(found, linked$id), linked$id), ]
  linked <- linked[!duplicated(linked$package), ]
  # A help topic may have another name than the functions it describes.
  own <- mapply(grepl, paste0("|", linked$name, "|"), linked$callable, fixed = TRUE)
  name <- ifelse(as.logical(own), linked$name, sub("^\\|([^|]*)\\|.*", "\\1", linked$callable))
  ids <- paste0(linked$package, "::", name, recycle0 = TRUE)
  utils::head(ids[function_exists(ids, con)], n)
}

# What whoever plans a package should know about the methods it is about: which others
# give the same numbers in a special case, and which only answer the same question.
describe_relations <- function(queries, con, most = 12) {
  asked <- unique(unlist(lapply(queries, query_methods, con = con)))
  rows <- utils::head(kb_relations(asked, con), most)
  if (nrow(rows) == 0) return(NULL)
  text <- ifelse(
    rows$type == "alternative",
    paste0(rows$from_id, " and ", rows$to_id,
           " answer the same question in another way, so their numbers differ"),
    paste0(rows$from_id,
           ifelse(rows$type == "same_if", " gives the same numbers as ", " comes close to "),
           rows$to_id, " if ", rows$evidence)
  )
  others <- setdiff(c(rows$from_id, rows$to_id), asked)
  functions <- vapply(others, function(m) paste(functions_for(m, con), collapse = ", "), "")
  functions <- functions[nzchar(functions)]
  paste(c(
    "", "How these methods relate to others:", paste0("- ", text, "."),
    if (length(functions)) paste0("- Functions for ", names(functions), ": ", functions, ".")
  ), collapse = "\n")
}
