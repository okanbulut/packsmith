packsmith_dir <- function(...) {
  file.path(tools::R_user_dir("packsmith", "data"), ...)
}

kb_path <- function() packsmith_dir("kb.sqlite")

kb_schema <- c(
  "CREATE TABLE packages (name TEXT PRIMARY KEY, version TEXT, title TEXT,
     description TEXT, license TEXT, url TEXT, psychometric INTEGER, source TEXT)",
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

kb_create <- function(path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  for (statement in kb_schema) DBI::dbExecute(con, statement)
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
  con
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
