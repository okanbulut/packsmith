# Writes README.md from the cases and checks.csv. check.R calls it.
folder <- "data-raw/cases"
order <- c(
  "cronbach_alpha", "coefficient_omega", "classical_item_analysis", "mantel_haenszel_dif",
  "logistic_regression_dif", "number_of_factors", "rasch_model", "two_parameter_logistic",
  "graded_response_model", "explanatory_irt"
)
methods <- lapply(order, function(m) eval(parse(file.path(folder, paste0(m, ".R")), encoding = "UTF-8")))
checks <- utils::read.csv(file.path(folder, "checks.csv"))
n <- function(kind) sum(checks$kind == kind)

table_of <- function(x) {
  c("", paste("|", paste(colnames(x), collapse = " | "), "|"), paste0("|", strrep("---|", ncol(x))),
    apply(x, 1, function(r) paste("|", paste(ifelse(is.na(r), "missing", r), collapse = " | "), "|")), "")
}
number <- function(x) ifelse(is.na(x), "missing", format(round(x, 4), drop0trailing = TRUE, trim = TRUE))
answer <- function(case) {
  within <- if (is.null(names(case$within))) stats::setNames(rep(case$within, length(case$truth)), names(case$truth)) else case$within
  vapply(names(case$truth), function(q) {
    sprintf("- %s: **%s** (within %s)", case$asks[[q]],
            paste(vapply(case$truth[[q]], number, ""), collapse = ", "), format(within[[q]]))
  }, "")
}
far <- function(x) ifelse(is.finite(x), paste(format(x, big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE), "times the tolerance off"), "missing where a number belongs, or the other way round")
question <- 0
cases <- unlist(lapply(methods, `[[`, "cases"), recursive = FALSE)
by_hand <- sum(vapply(cases, function(case) startsWith(case$working, "No calculation by hand"), TRUE))

body <- unlist(lapply(methods, function(m) {
  cases <- unlist(lapply(m$cases, function(case) {
    data <- new.env(parent = globalenv())
    eval(case$data, data)
    own <- checks[checks$method == m$method & checks$case == case$name, ]
    made <- function(kind) own[own$kind == kind, ]
    small <- is.matrix(data$x) && nrow(data$x) <= 10
    c(paste("###", case$name), if (small) table_of(data$x) else "",
      "Answer:", "", answer(case), if (!is.null(case$warns)) "- and a warning", "", case$working, "",
      paste0("Agree: ", paste(made("right")$calculation, collapse = "; "), "."), "",
      "Caught:", "", sprintf("- %s (%s)", made("wrong")$calculation, ifelse(made("wrong")$warning_missing, "no warning", far(made("wrong")$times_the_tolerance))), "")
  }))
  decisions <- vapply(names(m$decisions), function(q) {
    question <<- question + 1
    sprintf("- **%d. %s** %s", question, q, m$decisions[[q]])
  }, "")
  c(paste("##", m$title), "", m$definition, "",
    sprintf("[Data and code](%s.R). Source: %s", m$method, paste(m$sources, collapse = " ")), "",
    cases, "### To keep in mind", "", paste("-", m$warnings), "",
    "### Decided", "", decisions, "")
}))

top <- c(
  "# Test cases for ten common methods", "",
  "**Draft, written by AI. packsmith uses these cases since 28 December 2026.** The author of packsmith",
  sprintf("answered %d open questions on 28 December 2026, and the cases follow the answers (see", question),
  "\"Decided\" under each method). The numbers have not been confirmed one by one.", "",
  "Each case has fixed data, the known answer and how it was reached, and how far a",
  "calculation may be off. When a request needs one of these methods, packsmith gives the",
  "definition to the AI that plans, writes and checks the package. Then it tests the",
  "finished package with the cases. The answers are shown only to the author of the code,",
  "and only after the package got one wrong.", "",
  sprintf("There are %d cases for %d methods. Each case was tested from both sides:", length(cases), length(methods)), "",
  sprintf("- %d of %d correct calculations agree with the answers", sum(checks$kind == "right" & checks$agrees), n("right")),
  sprintf("- %d of %d typical mistakes are caught", sum(checks$kind == "wrong" & !checks$agrees), n("wrong")), "",
  sprintf("In %d cases there is no answer by hand. There the answer is the one that independent", by_hand),
  "programs share, so their agreement was the condition and not the proof. These cases say so.", "",
  "\"Times the tolerance\" says how clearly a mistake is caught: anything above 1 is caught.", "",
  "To review: is the definition the one you would use, is each answer right, and which",
  "mistakes are missing?", "",
  "`Rscript data-raw/cases/check.R` tests all cases again and writes this page.", ""
)
writeLines(c(top, body), file.path(folder, "README.md"), useBytes = TRUE)
cat("README.md written\n")
