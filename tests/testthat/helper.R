# Send everything packsmith stores to a temporary folder for one test.
local_packsmith_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(R_USER_DATA_DIR = dir, .local_envir = env)
  dir
}

local_kb <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".sqlite", .local_envir = env)
  con <- kb_create(path)
  withr::defer(DBI::dbDisconnect(con), envir = env)
  con
}

package_row <- function(name, version = "1.0", title = name, description = "",
                        license = "MIT", psychometric = 1L, source = "cran") {
  data.frame(name, version, title, description, license,
    url = paste0("https://cran.r-project.org/package=", name),
    psychometric, source
  )
}

function_row <- function(id, title, description = NA_character_, callable = "") {
  parts <- strsplit(id, "::", fixed = TRUE)[[1]]
  data.frame(
    id, package = parts[1], name = parts[2], callable, title, description,
    usage = NA_character_, arguments = NA_character_, value = NA_character_,
    examples = NA_character_, url = NA_character_
  )
}

# A small knowledge base with a few realistic entries.
local_toy_kb <- function(env = parent.frame()) {
  con <- local_kb(env)
  packages <- rbind(
    package_row("careless", license = "GPL-2"),
    package_row("difR", license = "GPL (>= 2)"),
    package_row("lordif", license = "GPL-3"),
    package_row("psych", license = "GPL (>= 2)"),
    package_row("zoo", psychometric = 0L)
  )
  packages$depends <- list("psych", character(), "psych", character(), character())
  functions <- rbind(
    function_row("careless::longstring",
      "Identifies the longest string of identical consecutive responses",
      "Longest run of the same answer.", "|longstring|"),
    function_row("careless::mahad", "Find and graph Mahalanobis Distance (D)",
      "Flags outliers.", "|mahad|"),
    function_row("careless::careless_dataset", "Simulated dataset",
      "Simulated data with careless responses."),
    function_row("difR::difMH", "Mantel-Haenszel DIF method",
      "Performs DIF detection using the Mantel-Haenszel method.", "|difMH|"),
    function_row("difR::difLogistic", "Logistic regression DIF method",
      "Performs DIF detection.", "|difLogistic|difLogReg|"),
    function_row("lordif::lordif", "Logistic Ordinal Regression DIF",
      "Differential item functioning with IRT.", "|lordif|"),
    function_row("psych::alpha", "Cronbach's alpha",
      "Internal consistency.", "|alpha|")
  )
  kb_fill(con, packages, functions)
  con
}
