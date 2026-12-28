#' Estimate the number of factors by parallel analysis
#'
#' Compares factor-model eigenvalues from tetrachoric or polychoric
#' correlations with those from random comparison data.
#'
#' @param responses A matrix or data frame of numeric item scores or ordered
#'   factors, with respondents in rows and items in columns.
#' @param iterations Number of random comparison datasets. Set the random seed
#'   before calling the function for reproducible results.
#' @return A list with n_factors, observed_eigenvalues, and n_complete. The
#'   eigenvalues are the observed factor-model eigenvalues used by the parallel
#'   analysis, in descending order.
#' @details Respondents with missing responses are removed. Tetrachoric
#'   correlations are used when all items are binary; otherwise polychoric
#'   correlations are used. Sparse response categories can make these
#'   correlations unstable. The number of complete respondents must differ
#'   from the number of items so that the data are not mistaken for a
#'   correlation matrix.
#' @examples
#' f <- stats::rnorm(200)
#' x <- replicate(4, as.integer(0.8 * f + stats::rnorm(200) > 0))
#' result <- parallel_dimensions(x, iterations = 5)
#' @export
parallel_dimensions <- function(responses, iterations = 100) {
  if (length(iterations) != 1L || !is.numeric(iterations) ||
      is.na(iterations) || !is.finite(iterations) || iterations < 1 ||
      iterations != floor(iterations) || iterations > .Machine$integer.max) {
    stop("iterations must be a positive integer.")
  }
  x <- .parallel_dimensions_input(responses)
  if (nrow(x) == ncol(x)) {
    stop("The number of complete respondents must differ from the number of items; provide more complete responses.")
  }
  if (any(vapply(x, function(z) length(unique(z)) > 8L, logical(1)))) {
    stop("psych polychoric analysis supports at most eight observed categories per item.")
  }
  correlation <- if (all(vapply(x, function(z) length(unique(z)) == 2L,
                                logical(1)))) "tet" else "poly"
  utils::capture.output(
    result <- psych::fa.parallel(as.matrix(x), n.iter = as.integer(iterations),
                                 fa = "fa", cor = correlation, plot = FALSE)
  )
  if (is.null(result$nfact) || length(result$nfact) != 1L ||
      !is.numeric(result$nfact) || !is.finite(result$nfact) ||
      result$nfact < 0 || result$nfact > ncol(x) ||
      result$nfact != floor(result$nfact)) {
    stop("psych::fa.parallel did not return a valid factor count in nfact.")
  }
  values <- result$fa.values
  if (is.null(values) || !is.numeric(values) || length(values) != ncol(x) ||
      any(!is.finite(values))) {
    stop("psych::fa.parallel did not return valid observed factor eigenvalues in fa.values.")
  }
  list(n_factors = as.integer(result$nfact),
       observed_eigenvalues = sort(as.numeric(values), decreasing = TRUE),
       n_complete = nrow(x))
}

#' @noRd
.parallel_dimensions_input <- function(responses) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame.")
  }
  if (ncol(responses) < 3L) stop("Provide at least three items.")
  x <- as.data.frame(responses, optional = TRUE)
  valid <- vapply(x, function(z) is.numeric(z) || is.ordered(z), logical(1))
  if (!all(valid)) stop("Each item must be numeric or an ordered factor.")
  x <- x[stats::complete.cases(x), , drop = FALSE]
  if (nrow(x) < 4L) stop("At least four complete respondents are required.")
  for (j in seq_along(x)) {
    z <- x[[j]]
    if (is.ordered(z)) z <- as.integer(z)
    if (any(!is.finite(z))) stop("Numeric responses must be finite.")
    categories <- sort(unique(z))
    if (length(categories) < 2L) {
      stop("Every item must have at least two observed categories among complete respondents.")
    }
    x[[j]] <- match(z, categories)
  }
  names(x) <- paste0("item", seq_along(x))
  x
}
