#' Estimate a persons-by-raters-by-tasks G-study
#'
#' Estimates crossed random-facet variance components by restricted maximum
#' likelihood, assuming independent residual errors and missingness at random.
#'
#' @param data Data frame with one score per row.
#' @param person Character string naming the person identifier column.
#' @param rater Character string naming the rater identifier column.
#' @param task Character string naming the task identifier column.
#' @param score Character string naming the numeric score column.
#' @return A list containing the named variance vector, numbers of rows used and
#'   omitted, a singularity indicator, and convergence and singularity warnings.
#'   Without repeated cells, the three-way component is missing and residual
#'   variance combines the three-way interaction and error.
#' @details The model includes all random main effects and two-way interactions.
#'   A separate three-way interaction is included when cells are repeated. An
#'   error is reported if the restricted-likelihood covariance components are
#'   not identifiable from the observed design.
#' @examples
#' dat <- expand.grid(person = seq_len(5), rater = seq_len(3),
#'                    task = seq_len(3))
#' dat$score <- stats::rnorm(nrow(dat))
#' result <- g_study(dat, "person", "rater", "task", "score")
#' @export
g_study <- function(data, person, rater, task, score) {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  args <- list(person, rater, task, score)
  if (any(!vapply(args, function(x) is.character(x) && length(x) == 1L &&
                  !is.na(x) && nzchar(x), logical(1)))) {
    stop("Each column name must be one nonempty character string.", call. = FALSE)
  }
  cols <- unlist(args, use.names = FALSE)
  if (anyDuplicated(cols) || anyDuplicated(names(data)) ||
      !all(cols %in% names(data))) {
    stop("Specify four distinct, existing columns in a data frame with unique column names.",
         call. = FALSE)
  }
  if (!is.numeric(data[[score]]) || is.complex(data[[score]])) {
    stop("The score column must be numeric.", call. = FALSE)
  }
  if (any(vapply(data[cols[1:3]], function(x) !is.atomic(x) || !is.null(dim(x)),
                 logical(1)))) {
    stop("Identifier columns must be atomic vectors.", call. = FALSE)
  }
  keep <- stats::complete.cases(data[cols])
  n_used <- sum(keep)
  n_omitted <- nrow(data) - n_used
  if (n_used < 2L) stop("At least two complete observations are required.", call. = FALSE)
  y <- data[[score]][keep]
  if (any(!is.finite(y))) stop("Nonmissing scores must be finite.", call. = FALSE)

  p <- as.integer(factor(data[[person]][keep]))
  r <- as.integer(factor(data[[rater]][keep]))
  t <- as.integer(factor(data[[task]][keep]))
  if (any(c(max(p), max(r), max(t)) < 2L)) {
    stop("Each facet must have at least two observed levels.", call. = FALSE)
  }
  pr <- .g_study_pair(p, r)
  pt <- .g_study_pair(p, t)
  rt <- .g_study_pair(r, t)
  prt <- .g_study_pair(pr, t)
  repeated <- anyDuplicated(prt) > 0L
  groups <- list(pp = p, rr = r, tt = t, pr = pr, pt = pt, rt = rt)
  if (repeated) groups$prt <- prt
  if (!.g_study_identifiable(c(groups, list(residual = seq_len(n_used))))) {
    stop("Variance components are not identifiable from the observed design; collect more crossed observations or repeated cells.",
         call. = FALSE)
  }

  fit_data <- data.frame(y = y, lapply(groups, factor), check.names = FALSE)
  form <- if (repeated) {
    y ~ 1 + (1 | pp) + (1 | rr) + (1 | tt) + (1 | pr) +
      (1 | pt) + (1 | rt) + (1 | prt)
  } else {
    y ~ 1 + (1 | pp) + (1 | rr) + (1 | tt) + (1 | pr) +
      (1 | pt) + (1 | rt)
  }
  fit_warnings <- character()
  fit_messages <- character()
  fit <- tryCatch(
    withCallingHandlers(
      lme4::lmer(form, data = fit_data, REML = TRUE,
                 control = lme4::lmerControl(optimizer = "bobyqa",
                                            optCtrl = list(maxfun = 100000))),
      warning = function(w) {
        fit_warnings <<- c(fit_warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        fit_messages <<- c(fit_messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }),
    error = function(e) stop("REML fitting failed: ", conditionMessage(e),
                             call. = FALSE)
  )
  singular <- lme4::isSingular(fit)
  info <- fit@optinfo
  messages <- unique(trimws(c(fit_warnings, fit_messages,
                              unlist(info$conv$lme4$messages, use.names = FALSE))))
  messages <- messages[nzchar(messages)]
  singular_messages <- messages[grepl("singular", messages, ignore.case = TRUE)]
  convergence_messages <- messages[!grepl("singular", messages, ignore.case = TRUE)]
  if (is.numeric(info$conv$opt) && any(info$conv$opt != 0)) {
    convergence_messages <- unique(c(convergence_messages,
                                     "The REML optimizer reported nonconvergence."))
  }
  if (singular && !length(singular_messages)) {
    singular_messages <- "The fitted random-effects model is singular or nearly singular."
  }
  if (length(convergence_messages)) {
    warning(paste(convergence_messages, collapse = "; "), call. = FALSE)
  }
  if (length(singular_messages)) {
    warning(paste(singular_messages, collapse = "; "), call. = FALSE)
  }
  vc <- lme4::VarCorr(fit)
  variances <- c(person = unname(vc[["pp"]][1, 1]),
                 rater = unname(vc[["rr"]][1, 1]),
                 task = unname(vc[["tt"]][1, 1]),
                 person_rater = unname(vc[["pr"]][1, 1]),
                 person_task = unname(vc[["pt"]][1, 1]),
                 rater_task = unname(vc[["rt"]][1, 1]),
                 person_rater_task = if (repeated) unname(vc[["prt"]][1, 1]) else NA_real_,
                 residual = unname(attr(vc, "sc")^2))
  list(variances = variances, n_used = n_used, n_omitted = n_omitted,
       singular = singular, convergence_warnings = convergence_messages,
       singularity_warnings = singular_messages)
}

#' @noRd
.g_study_pair <- function(x, y) {
  key <- paste(x, y, sep = ":")
  match(key, unique(key))
}

#' @noRd
.g_study_identifiable <- function(groups) {
  n <- length(groups[[1L]])
  k <- length(groups)
  counts <- lapply(groups, tabulate)
  rows <- lapply(seq_len(k), function(i) counts[[i]][groups[[i]]])
  totals <- vapply(rows, sum, numeric(1))
  gram <- matrix(0, k, k)
  for (i in seq_len(k)) {
    for (j in seq_len(i)) {
      joint <- .g_study_pair(groups[[i]], groups[[j]])
      overlap <- sum(as.double(tabulate(joint))^2)
      value <- overlap - 2 * sum(as.double(rows[[i]]) * rows[[j]]) / n +
        totals[i] * totals[j] / n^2
      gram[i, j] <- gram[j, i] <- value
    }
  }
  scale <- diag(gram)
  if (any(!is.finite(scale)) || any(scale <= 0)) return(FALSE)
  gram <- gram / outer(sqrt(scale), sqrt(scale))
  qr(gram, tol = 1e-8)$rank == k
}
