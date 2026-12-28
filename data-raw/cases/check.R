# Checks the test cases themselves: independent correct calculations must agree with
# the answer of each case, and typical mistakes must not.
# From the main folder: Rscript data-raw/cases/check.R [methods]
# Without methods, it runs all of them. If they are all in order, it writes checks.csv,
# README.md and inst/extdata/cases.json, which packsmith uses.
folder <- "data-raw/cases"
wanted <- commandArgs(TRUE)
files <- list.files(folder, "\\.R$")
files <- setdiff(files, c("check.R", "readme.R", "export.R"))
if (length(wanted)) files <- paste0(wanted, ".R")

# How far each number of the answer may be off.
limits <- function(case) {
  each <- if (is.null(names(case$within))) rep(case$within, length(case$truth)) else case$within[names(case$truth)]
  rep(each, lengths(case$truth))
}

quiet <- function(code) {
  utils::capture.output(out <- suppressMessages(suppressWarnings(code)))
  out
}

try_one <- function(case, data, kind, name) {
  within <- limits(case)
  case$truth <- unlist(case$truth)
  problem <- if (all(is.na(case$truth))) "the case has no answer yet" else ""
  warned <- FALSE
  value <- tryCatch(as.numeric(unlist(quiet(withCallingHandlers(
    case[[kind]][[name]](data),
    warning = function(w) if (!is.null(case$warns) && grepl(case$warns, conditionMessage(w))) warned <<- TRUE
  )))), error = function(e) {
    problem <<- conditionMessage(e)
    rep(NA_real_, length(case$truth))
  })
  if (length(value) != length(case$truth)) {
    problem <- "another number of values"
    value <- rep(NA_real_, length(case$truth))
  }
  gap <- abs(value - case$truth)
  # Missing is right only where the answer of the case is missing too.
  gap[is.na(gap)] <- ifelse(is.na(value) == is.na(case$truth), 0, Inf)[is.na(gap)]
  off <- max(gap / within)
  # Some cases ask for a warning too. The right numbers without it are a mistake.
  silent <- !is.null(case$warns) && !warned
  agrees <- off <= 1 && !silent
  data.frame(
    case = case$name, kind = kind, calculation = name, agrees = agrees,
    as_expected = agrees == (kind == "right") && problem == "", times_the_tolerance = signif(off, 2),
    warning_missing = silent, problem = problem
  )
}

check_method <- function(file) {
  grDevices::pdf(NULL)
  method <- eval(parse(file.path(folder, file), encoding = "UTF-8"))
  do.call(rbind, lapply(method$cases, function(case) {
    data <- new.env(parent = globalenv())
    eval(case$data, data)
    stopifnot(identical(names(case$asks), names(case$truth)), names(case$given) %in% names(data))
    if (!is.null(case$also)) eval(case$also, data)
    todo <- unlist(lapply(c("right", "wrong"), function(kind) {
      lapply(names(case[[kind]]), function(name) list(kind, name))
    }), recursive = FALSE)
    out <- do.call(rbind, lapply(todo, function(x) try_one(case, data, x[[1]], x[[2]])))
    cbind(method = method$method, out)
  }))
}

cores <- if (.Platform$OS.type == "windows") 1 else 3
checks <- parallel::mclapply(files, check_method, mc.cores = cores, mc.preschedule = FALSE)
broken <- vapply(checks, inherits, logical(1), "try-error")
if (any(broken)) stop(files[broken], ": ", unlist(checks[broken]))
checks <- do.call(rbind, checks)

cat(sprintf(
  "%-2s %-24s %-9s %-52s %8s x %s\n", ifelse(checks$as_expected, "ok", "XX"),
  checks$method, checks$kind, checks$calculation, format(checks$times_the_tolerance), checks$problem
), sep = "")
bad <- sum(!checks$as_expected)
cat(nrow(checks), "calculations,", bad, "not as expected\n")
if (!length(wanted) && !bad) {
  write.csv(checks, file.path(folder, "checks.csv"), row.names = FALSE)
  source(file.path(folder, "readme.R"))
  source(file.path(folder, "export.R"))
}
if (bad) quit(status = 1)
