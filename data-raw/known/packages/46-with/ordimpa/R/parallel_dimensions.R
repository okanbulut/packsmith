#' Parallel analysis for ordered items
#'
#' Estimate the number of dimensions using Horn's principal-component parallel
#' analysis for binary or ordered-category responses.
#'
#' @param responses A data frame or matrix with respondents in rows and items
#'   in columns. Items must use numeric codes in increasing category order or
#'   ordered factors with levels in increasing order.
#' @param n_iter Positive integer number of random datasets. Defaults to 1000.
#' @return A list containing the integer n_factors; eigenvalues, a data frame
#'   with component, observed, reference_95, and exceeds columns; correlation,
#'   identifying the correlation type; and n_complete, the number of complete
#'   respondents used.
#' @details Complete respondents are analyzed using tetrachoric correlations
#'   when every item has two observed categories, and polychoric correlations
#'   otherwise. These correlations assume normally distributed latent variables
#'   divided by category thresholds. Observed principal-component eigenvalues
#'   are compared with the 95th percentiles of independently randomized item
#'   responses. The count stops at the first non-exceedance. This is one of
#'   several rules for categorical data; it can underestimate dimensions when
#'   factors are highly correlated or have few items. Borderline results can
#'   differ between runs because the reference values are random.
#' @examples
#' x <- matrix(stats::rbinom(300, 1, 0.5), ncol = 3)
#' result <- parallel_dimensions(x, n_iter = 3)
#' result$eigenvalues
#' @export
parallel_dimensions <- function(responses, n_iter = 1000) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a data frame or matrix with items in columns.")
  }
  if (length(n_iter) != 1L || !is.numeric(n_iter) || is.na(n_iter) ||
      !is.finite(n_iter) || n_iter < 1 || n_iter != floor(n_iter) ||
      n_iter > .Machine$integer.max) {
    stop("n_iter must be a positive integer.")
  }
  if (ncol(responses) < 2L) {
    stop("responses must contain at least two item columns.")
  }

  items <- as.data.frame(responses)
  valid_type <- vapply(items, function(x) {
    is.ordered(x) || (is.numeric(x) && !is.factor(x))
  }, logical(1))
  if (!all(valid_type)) {
    stop("Each item must be numeric or an ordered factor; order factor levels before analysis.")
  }

  complete <- stats::complete.cases(items)
  removed <- sum(!complete)
  if (removed > 0L) {
    warning(sprintf("Removed %d respondent(s) with missing item responses.", removed),
            call. = FALSE)
  }
  items <- items[complete, , drop = FALSE]
  n_complete <- nrow(items)
  if (n_complete < 3L) {
    stop("At least three complete respondents are required.")
  }
  if (any(vapply(items, function(x) is.numeric(x) && any(!is.finite(x)),
                 logical(1)))) {
    stop("Numeric item responses must be finite.")
  }

  categories <- vapply(items, function(x) length(unique(x)), integer(1))
  if (any(categories < 2L)) {
    bad <- names(items)[categories < 2L]
    stop(sprintf("Each item needs at least two observed categories after removing incomplete respondents; check: %s.",
                 paste(bad, collapse = ", ")))
  }

  coded <- lapply(items, function(x) match(x, sort(unique(x))))
  coded <- as.matrix(as.data.frame(coded, check.names = FALSE))
  rownames(coded) <- rownames(items)
  colnames(coded) <- colnames(items)
  binary <- all(categories == 2L)
  correlation <- if (binary) "tetrachoric" else "polychoric"
  cor_arg <- if (binary) "tet" else "poly"
  n_items <- ncol(coded)
  trials <- matrix(NA_real_, nrow = as.integer(n_iter), ncol = n_items)
  observed <- NULL

  # Run one randomization at a time so R's random-number stream controls each trial.
  for (i in seq_len(as.integer(n_iter))) {
    utils::capture.output(
      fit <- psych::fa.parallel(coded, fa = "pc", n.iter = 1L,
                                sim = FALSE, quant = 0.95, cor = cor_arg,
                                plot = FALSE)
    )
    if (i == 1L) {
      observed <- fit[["pc.values"]]
      if (is.null(observed)) {
        stop("psych::fa.parallel did not return observed component eigenvalues (pc.values).")
      }
      if (!is.numeric(observed) || length(observed) != n_items ||
          any(!is.finite(observed))) {
        stop("The correlation analysis did not produce finite observed eigenvalues for every item; check the response distributions and sample size.")
      }
    }
    reference_trial <- fit[["pc.simr"]]
    if (is.null(reference_trial)) {
      stop("psych::fa.parallel did not return randomized component eigenvalues (pc.simr).")
    }
    if (!is.numeric(reference_trial) || length(reference_trial) != n_items ||
        any(!is.finite(reference_trial))) {
      stop("The random-data analysis did not produce finite eigenvalues for every item; check the response distributions and sample size.")
    }
    trials[i, ] <- reference_trial
  }

  reference <- vapply(seq_len(n_items), function(j) {
    stats::quantile(trials[, j], probs = 0.95, names = FALSE)
  }, numeric(1))
  exceeds <- observed > reference
  first_failure <- match(FALSE, exceeds)
  count <- if (is.na(first_failure)) length(exceeds) else first_failure - 1L
  eigenvalues <- data.frame(component = seq_along(observed),
                            observed = as.numeric(observed),
                            reference_95 = as.numeric(reference),
                            exceeds = as.logical(exceeds))
  list(n_factors = as.integer(count), eigenvalues = eigenvalues,
       correlation = correlation, n_complete = n_complete)
}
