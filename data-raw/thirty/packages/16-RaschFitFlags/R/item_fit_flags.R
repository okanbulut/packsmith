#' Rasch item fit flags
#'
#' Estimate a dichotomous Rasch model by joint maximum likelihood and report
#' item infit and outfit mean squares with descriptive misfit flags.
#'
#' @param responses A person-by-item matrix or data frame of 0 and 1 responses,
#'   with missing responses coded as NA.
#' @param lower Lower mean-square cutoff for potential overfit. Defaults to 0.7.
#' @param upper Upper mean-square cutoff for potential underfit. Defaults to 1.3.
#' @return A data frame with one row per input item and columns item, n_used,
#'   infit, outfit, infit_flag, and outfit_flag. Excluded items have zero
#'   responses used and missing statistics and flags.
#' @details The model assumes unidimensionality and local independence. Joint
#'   maximum likelihood estimates can be biased for short tests. The cutoffs
#'   are descriptive rules of thumb, not significance tests. Persons and
#'   items without variation among their remaining responses are iteratively
#'   excluded and reported in a warning. Fitting uses a tolerance of 1e-10
#'   and at most 100 iterations.
#' @examples
#' responses <- diag(3)[sample.int(3), , drop = FALSE]
#' colnames(responses) <- paste0("item", seq_len(3))
#' item_fit_flags(responses)
#' @export
item_fit_flags <- function(responses, lower = 0.7, upper = 1.3) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame of 0, 1, and NA values.")
  }
  if (length(dim(responses)) != 2L || nrow(responses) == 0L || ncol(responses) == 0L) {
    stop("responses must contain at least one person and one item.")
  }
  if (is.data.frame(responses)) {
    valid_columns <- vapply(responses, function(x) {
      (is.numeric(x) || is.logical(x)) && is.null(dim(x))
    }, logical(1))
    if (!all(valid_columns)) {
      stop("Every response column must be numeric or logical and contain only 0, 1, or NA.")
    }
  } else if (!is.numeric(responses) && !is.logical(responses)) {
    stop("responses must contain numeric or logical 0, 1, and NA values.")
  }
  x <- as.matrix(responses)
  if (any(!is.na(x) & !(x %in% c(0, 1))) || any(is.nan(x))) {
    stop("Responses must be coded 0 or 1, with NA for missing responses.")
  }
  if (!is.numeric(lower) || length(lower) != 1L || !is.finite(lower) ||
      !is.numeric(upper) || length(upper) != 1L || !is.finite(upper) ||
      lower > upper) {
    stop("lower and upper must be finite numeric values with lower no greater than upper.")
  }

  item_names <- colnames(x)
  if (is.null(item_names)) {
    item_names <- paste0("item_", seq_len(ncol(x)))
  } else if (anyNA(item_names) || any(!nzchar(item_names)) || anyDuplicated(item_names)) {
    stop("Item column names must be nonempty and unique, or absent.")
  }
  colnames(x) <- item_names

  people <- seq_len(nrow(x))
  items <- seq_len(ncol(x))
  repeat {
    current <- x[people, items, drop = FALSE]
    keep_people <- rowSums(current == 0, na.rm = TRUE) > 0 &
      rowSums(current == 1, na.rm = TRUE) > 0
    keep_items <- colSums(current == 0, na.rm = TRUE) > 0 &
      colSums(current == 1, na.rm = TRUE) > 0
    if (all(keep_people) && all(keep_items)) break
    people <- people[keep_people]
    items <- items[keep_items]
    if (!length(people) || !length(items)) break
  }

  excluded_people <- setdiff(seq_len(nrow(x)), people)
  excluded_items <- setdiff(seq_len(ncol(x)), items)
  if (length(excluded_people) || length(excluded_items)) {
    warning(sprintf(
      "Excluded persons (row numbers): %s; excluded items: %s.",
      if (length(excluded_people)) paste(excluded_people, collapse = ", ") else "none",
      if (length(excluded_items)) paste(item_names[excluded_items], collapse = ", ") else "none"
    ), call. = FALSE)
  }
  if (length(people) < 2L || length(items) < 2L) {
    stop("Too few varying persons or items remain to identify a Rasch model.")
  }

  current <- x[people, items, drop = FALSE]
  observed <- !is.na(current)
  reached_people <- rep(FALSE, length(people))
  reached_items <- rep(FALSE, length(items))
  reached_people[1L] <- TRUE
  repeat {
    old_count <- sum(reached_people) + sum(reached_items)
    reached_items <- reached_items | colSums(observed[reached_people, , drop = FALSE]) > 0
    reached_people <- reached_people | rowSums(observed[, reached_items, drop = FALSE]) > 0
    if (sum(reached_people) + sum(reached_items) == old_count) break
  }
  if (!all(reached_people) || !all(reached_items)) {
    stop("The remaining person-item response graph is disconnected; a common Rasch model is not identifiable.")
  }

  positions <- which(observed, arr.ind = TRUE)
  long <- data.frame(
    y = current[positions],
    person = factor(positions[, 1L], levels = seq_along(people)),
    item = factor(positions[, 2L], levels = seq_along(items))
  )
  fit <- stats::glm(
    y ~ person + item, data = long, family = stats::binomial(),
    contrasts = list(person = stats::contr.treatment(length(people)),
                     item = stats::contr.treatment(length(items))),
    control = stats::glm.control(epsilon = 1e-10, maxit = 100)
  )
  if (!fit$converged) {
    warning("Joint maximum likelihood did not converge within 100 iterations.", call. = FALSE)
    stop("The Rasch model could not be estimated reliably.")
  }
  coefficients <- stats::coef(fit)
  if (fit$rank < length(coefficients) || any(!is.finite(coefficients))) {
    stop("The remaining responses do not identify all Rasch model parameters.")
  }
  if (any(fit$fitted.values < 1e-9 | fit$fitted.values > 1 - 1e-9)) {
    stop("Fitted probabilities are too close to 0 or 1; separation may prevent finite joint maximum likelihood estimates.")
  }

  n_person <- length(people)
  n_item <- length(items)
  theta <- c(coefficients[1L], coefficients[1L] + coefficients[seq.int(2L, n_person)])
  difficulty <- c(0, -coefficients[seq.int(n_person + 1L, n_person + n_item - 1L)])
  params <- data.frame(item = item_names[items], model = "2PL", a = 1,
                       b = difficulty, c = 0, d = 1,
                       stringsAsFactors = FALSE)
  fit_stats <- tirt::item_fit(as.data.frame(current), item_params = params,
                              theta = unname(theta), model = "2PL", D = 1)
  if (nrow(fit_stats) != n_item ||
      !all(c("n", "infit", "outfit") %in% names(fit_stats))) {
    stop("tirt::item_fit returned an unexpected result.")
  }
  if (anyNA(fit_stats$n) || any(fit_stats$n != colSums(observed))) {
    stop("tirt::item_fit did not use the expected observed responses.")
  }

  result <- data.frame(
    item = item_names, n_used = integer(ncol(x)),
    infit = rep(NA_real_, ncol(x)), outfit = rep(NA_real_, ncol(x)),
    infit_flag = rep(NA_character_, ncol(x)),
    outfit_flag = rep(NA_character_, ncol(x)), stringsAsFactors = FALSE
  )
  result$n_used[items] <- as.integer(fit_stats$n)
  result$infit[items] <- fit_stats$infit
  result$outfit[items] <- fit_stats$outfit
  result$infit[!is.finite(result$infit)] <- NA_real_
  result$outfit[!is.finite(result$outfit)] <- NA_real_
  result$infit_flag <- .rasch_fit_flag(result$infit, lower, upper)
  result$outfit_flag <- .rasch_fit_flag(result$outfit, lower, upper)
  result
}

#' @noRd
.rasch_fit_flag <- function(value, lower, upper) {
  result <- rep(NA_character_, length(value))
  result[!is.na(value)] <- "none"
  result[!is.na(value) & value < lower] <- "overfit"
  result[!is.na(value) & value > upper] <- "underfit"
  result
}
