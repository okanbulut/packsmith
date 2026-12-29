packsmith_dir <- function(...) {
  file.path(tools::R_user_dir("packsmith", "data"), ...)
}

kb_path <- function() packsmith_dir("kb.sqlite")

kb_schema <- c(
  "CREATE TABLE packages (name TEXT PRIMARY KEY, version TEXT, title TEXT,
     description TEXT, license TEXT, url TEXT, psychometric INTEGER, source TEXT, needs_r TEXT, system TEXT)",
  "CREATE TABLE functions (id TEXT PRIMARY KEY, package TEXT, name TEXT, callable TEXT,
     title TEXT, description TEXT, usage TEXT, arguments TEXT, value TEXT,
     examples TEXT, url TEXT)",
  "CREATE TABLE methods (name TEXT PRIMARY KEY, area TEXT, synonyms TEXT)",
  "CREATE TABLE edges (from_id TEXT, type TEXT, to_id TEXT, evidence TEXT,
     PRIMARY KEY (from_id, type, to_id))",
  "CREATE TABLE meta (key TEXT PRIMARY KEY, value TEXT)",
  "CREATE INDEX functions_package ON functions (package)",
  "CREATE INDEX edges_to ON edges (to_id, type)",
  "CREATE VIRTUAL TABLE search USING fts5
     (id UNINDEXED, name, title, body, tokenize = 'porter unicode61')"
)

# What the links in `edges` mean, by their type:
#   contains    package -> its help topic
#   implements  function -> psychometric method, with the words that show it
#   depends     package -> package it needs to run, with the version it asks for
#   links       package -> package it needs to be compiled
#   uses        package -> function of another package that its code calls
#   calls       function -> function of another package that it calls, also indirectly
# Links between methods are explained in R/relations.R.
kb_format <- "3"

kb_create <- function(path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  for (statement in kb_schema) DBI::dbExecute(con, statement)
  kb_add(con, "meta", data.frame(key = "format", value = kb_format))
  con
}

kb_open <- function(path = kb_path()) {
  if (!file.exists(path)) {
    cli::cli_abort(c(
      "No knowledge base found at {.path {path}}.",
      i = "Run {.run packsmith::kb_build()} to create it. It needs internet
           access, but no AI key."
    ))
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  # Wait for another R session that is writing, rather than stop.
  RSQLite::sqliteSetBusyHandler(con, 10000L)
  format <- DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = 'format'")$value
  if (!identical(format, kb_format)) kb_upgrade(con, format)
  con
}

# Correct a knowledge base that an earlier version of packsmith made, with what is known
# without the internet. The format is noted last, so a stop in between does no harm.
kb_upgrade <- function(con, format) {
  cli::cli_inform(c(">" = "Updating the knowledge base for this version of packsmith, once.
                          This takes less than a minute"))
  for (field in setdiff(c("needs_r", "system"), DBI::dbListFields(con, "packages"))) {
    DBI::dbExecute(con, paste("ALTER TABLE packages ADD COLUMN", field, "TEXT"))
  }
  methods <- read_methods()
  functions <- DBI::dbGetQuery(con, "SELECT id, title, description FROM functions")
  DBI::dbExecute(con, "DELETE FROM methods")
  DBI::dbExecute(con, "DELETE FROM edges WHERE type = 'implements'")
  kb_add(con, "methods", methods)
  kb_add_relations(con)
  if (nrow(functions)) kb_add(con, "edges", tag_methods(functions, methods))
  kb_add_uses(con)
  kb_add(con, "meta", data.frame(key = "format", value = kb_format))
  if (identical(format, "2")) return(invisible(con))
  cli::cli_inform(c(i = "Run {.run packsmith::kb_build()} when you have a few minutes. It also
                         adds which version of R and which programs packages need."))
}

# Insert rows, replacing any that share the table's key.
kb_add <- function(con, table, rows) {
  if (nrow(rows) == 0) return(invisible(con))
  fields <- names(rows)
  DBI::dbWithTransaction(con, {
    if (table == "search") {
      DBI::dbExecute(con, "DELETE FROM search WHERE id = ?", list(rows$id))
    }
    DBI::dbExecute(
      con,
      sprintf(
        "INSERT OR REPLACE INTO %s (%s) VALUES (%s)", table,
        paste(fields, collapse = ", "),
        paste(rep("?", length(fields)), collapse = ", ")
      ),
      unname(as.list(rows))
    )
  })
  invisible(con)
}
