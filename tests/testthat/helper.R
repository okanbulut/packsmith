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
