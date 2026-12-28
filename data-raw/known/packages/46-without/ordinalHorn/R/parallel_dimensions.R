#' Parallel Analysis for Ordinal Items
#'
#' Estimate the number of common factors using parallel analysis of
#' polychoric correlations and independently resampled items.
#'
#' @param responses A numeric matrix or data frame with respondents in rows
#'   and ordered items in columns. Code categories in increasing order.
#' @param iterations Number of resampled datasets, as a positive integer.
#' @param percentile Quantile of the resampled factor eigenvalues used as
#'   the retention cutoff, between zero and one inclusive.
#' @return A list containing the integer number of factors, numeric vectors
#'   of observed and cutoff factor eigenvalues, and the integer number of
#'   complete respondents.
#' @details Respondents with any missing item response are removed. The
#'   method assumes independent respondents and normally distributed latent
#'   responses underlying the ordered categories. Users can set the random
#'   seed before calling. The random number generator kind is temporarily
#'   changed to support reproducible parallel resampling, then restored.
#' @examples
#' x <- matrix(as.numeric(stats::rnorm(1200) > 0), ncol = 6)
#' result <- parallel_dimensions(x, iterations = 3)
#' result$n_factors
#' @export
parallel_dimensions <- function(responses, iterations = 1000, percentile = 0.95) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (is.matrix(responses)) {
    if (!is.numeric(responses)) {
      stop("All response columns must be numeric ordered category codes.")
    }
  } else if (!all(vapply(responses, is.numeric, logical(1)))) {
    stop("All response columns must be numeric ordered category codes.")
  }
  if (ncol(responses) < 3L) {
    stop("Provide at least three items for common factor analysis.")
  }
  if (length(iterations) != 1L || !is.numeric(iterations) ||
      is.na(iterations) || !is.finite(iterations) ||
      iterations < 1 || iterations != floor(iterations) ||
      iterations > .Machine$integer.max) {
    stop("iterations must be a positive integer.")
  }
  if (length(percentile) != 1L || !is.numeric(percentile) ||
      is.na(percentile) || !is.finite(percentile) ||
      percentile < 0 || percentile > 1) {
    stop("percentile must be a number between 0 and 1.")
  }

  complete <- stats::complete.cases(responses)
  x <- as.matrix(responses[complete, , drop = FALSE])
  n_complete <- nrow(x)
  if (n_complete < 4L) {
    stop("At least four complete respondents are required; check missing responses.")
  }
  if (any(!is.finite(x))) {
    stop("Complete responses must contain finite category codes.")
  }
  for (j in seq_len(ncol(x))) {
    categories <- sort(unique(x[, j]))
    if (length(categories) < 2L) {
      label <- colnames(x)[j]
      if (is.null(label) || is.na(label) || !nzchar(label)) {
        label <- as.character(j)
      }
      stop("Item ", label, " has fewer than two observed categories among complete respondents.")
    }
    x[, j] <- match(x[, j], categories)
  }

  old_kind <- RNGkind()
  on.exit(do.call(RNGkind, as.list(old_kind)), add = TRUE)
  RNGkind("L'Ecuyer-CMRG")
  utils::capture.output(
    result <- psych::fa.parallel(
      x, fa = "fa", n.iter = as.integer(iterations),
      sim = FALSE, quant = percentile, cor = "poly", plot = FALSE
    )
  )

  observed <- result[["fa.values"]]
  cutoff <- result[["fa.simr"]]
  n_factors <- result[["nfact"]]
  if (!is.numeric(observed) || length(observed) != ncol(x) ||
      any(!is.finite(observed))) {
    stop("psych::fa.parallel did not return usable observed factor eigenvalues.")
  }
  if (!is.numeric(cutoff) || length(cutoff) != ncol(x) ||
      any(!is.finite(cutoff))) {
    stop("psych::fa.parallel did not return usable resampled factor cutoffs.")
  }
  if (!is.numeric(n_factors) || length(n_factors) != 1L ||
      !is.finite(n_factors) || n_factors < 0 ||
      n_factors > ncol(x) || n_factors != floor(n_factors)) {
    stop("psych::fa.parallel did not return a usable factor count.")
  }

  list(
    n_factors = as.integer(n_factors),
    observed_eigenvalues = as.numeric(observed),
    cutoff_eigenvalues = as.numeric(cutoff),
    n_complete = as.integer(n_complete)
  )
}
