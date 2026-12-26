# Five live builds with a real AI model. Costs a little money.
# Usage: Rscript data-raw/benchmark.R <1-5> [provider]
# Builds land in the usual drafts folder; set R_USER_DATA_DIR to redirect them.
pkgload::load_all(quiet = TRUE)
requests <- c(
  careless = "Flag careless survey respondents using long-string, Mahalanobis
    distance and response time, with a plot",
  dif = "Mantel-Haenszel DIF analysis for dichotomous items, written from scratch:
    common odds ratio, the continuity-corrected chi-square with its p-value, the
    ETS delta, and the ETS A/B/C classification. Match on the total score.",
  omega = "My own version, written from scratch, of coefficient omega total for a
    one-factor scale with a bootstrap confidence interval",
  rasch = "Estimate the Rasch model from scratch by marginal maximum likelihood,
    giving item difficulties with standard errors and EAP person abilities",
  equating = "Linear equating of two test forms for an equivalent-groups design,
    with bootstrap standard errors and a conversion table"
)
arguments <- commandArgs(TRUE)
which <- as.integer(arguments[1])
provider <- if (length(arguments) > 1) arguments[2] else "openai"
request <- gsub("\\s+", " ", requests[[which]])

started <- Sys.time()
failure <- NULL
path <- tryCatch(
  make_package(request, chat = provider, ask = FALSE),
  error = function(e) {
    failure <<- conditionMessage(e)
    NULL
  }
)
marker <- if (!is.null(path)) read_marker(path)
evidence <- unlist(marker$evidence)
cat("\nRESULT", names(requests)[which], "\n")
cat("minutes:", round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), "\n")
cat("cost:", format(sum(as.numeric(sub("\\$", "", ellmer::token_usage()$price)))), "USD\n")
cat("repairs:", marker$repairs, " corrected checks:", NROW(marker$corrected_checks), "\n")
cat("labels:", paste(names(evidence), evidence, collapse = "; "), "\n")
cat("path:", path, "\n")
if (!is.null(failure)) cat("STOPPED:", failure, "\n")
