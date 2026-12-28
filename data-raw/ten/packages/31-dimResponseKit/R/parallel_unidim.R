#' Parallel analysis for ordinal item responses
#'
#' Assess dimensionality using factor parallel analysis of polychoric
#' correlations. This is a diagnostic rather than a formal hypothesis test.
#'
#' @details Ordered categories are assumed to reflect underlying continuous
#'   variables with approximately bivariate normal distributions. Randomized
#'   response datasets provide the reference eigenvalues. Rows with any
#'   missing response are removed before analysis. The random number generator
#'   kind is temporarily changed when necessary to make parallel resampling
#'   reproducible from the caller's random seed.
#' @param responses A data frame or matrix of ordered item responses, with
#'   respondents in rows. Numeric, logical, and ordered factor columns are
#'   accepted.
#' @param iterations Positive integer number of comparison datasets.
#' @param quantile Comparison quantile between zero and one, inclusive.
#' @return A list containing numeric vectors observed_eigenvalues and
#'   reference_eigenvalues, integer n_factors, and integer n_used.
#' @examples
#' x <- replicate(5, sample(rep(0:1, 40)))
#' result <- parallel_unidim(x, iterations = 5)
#' @export
parallel_unidim <- function(responses, iterations = 1000, quantile = 0.95) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a data frame or matrix.")
  }
  if (ncol(responses) < 3L) {
    stop("responses must contain at least three items.")
  }
  if (length(iterations) != 1L || !is.numeric(iterations) ||
      is.na(iterations) || !is.finite(iterations) || iterations < 1 ||
      iterations != floor(iterations) || iterations > .Machine$integer.max) {
    stop("iterations must be a positive integer.")
  }
  if (length(quantile) != 1L || !is.numeric(quantile) ||
      is.na(quantile) || !is.finite(quantile) ||
      quantile < 0 || quantile > 1) {
    stop("quantile must be a number between 0 and 1.")
  }

  dat <- as.data.frame(responses)
  valid <- vapply(dat, function(x) {
    is.numeric(x) || is.logical(x) || is.ordered(x)
  }, logical(1))
  if (!all(valid)) {
    stop("Each item must be numeric, logical, or an ordered factor.")
  }
  dat <- dat[stats::complete.cases(dat), , drop = FALSE]
  if (nrow(dat) < 4L) {
    stop("At least four complete respondents are required.")
  }
  for (j in seq_along(dat)) {
    x <- dat[[j]]
    if (is.ordered(x)) x <- as.integer(x)
    if (any(!is.finite(x))) {
      stop("Complete responses must contain only finite values.")
    }
    levels_used <- sort(unique(x))
    if (length(levels_used) < 2L) {
      stop("Each item must have at least two observed categories after removing missing rows.")
    }
    dat[[j]] <- match(x, levels_used)
  }

  # Avoid mistaking a square response matrix for a correlation matrix.
  if (nrow(dat) == ncol(dat)) {
    first <- which(dat[[1L]] != 1L)[1L]
    dat <- dat[c(first, setdiff(seq_len(nrow(dat)), first)), , drop = FALSE]
  }

  old_kind <- RNGkind()
  if (old_kind[1L] != "L'Ecuyer-CMRG") {
    on.exit(do.call(RNGkind, as.list(old_kind)), add = TRUE)
    RNGkind("L'Ecuyer-CMRG")
  }

  utils::capture.output(result <- psych::fa.parallel(
    as.matrix(dat), fa = "fa", n.iter = as.integer(iterations),
    quant = quantile, cor = "poly", sim = FALSE, plot = FALSE
  ))

  # Advance beyond the streams available to the resampling workers.
  seed <- get(".Random.seed", envir = .GlobalEnv)
  for (i in seq_len(iterations)) {
    seed <- parallel::nextRNGStream(seed)
  }
  seed <- parallel::nextRNGStream(seed)
  assign(".Random.seed", seed, envir = .GlobalEnv)

  observed <- result$fa.values
  reference <- result$fa.simr
  if (!is.numeric(observed) || !is.numeric(reference) ||
      length(observed) != ncol(dat) || length(reference) != ncol(dat) ||
      any(!is.finite(observed)) || any(!is.finite(reference))) {
    stop("psych::fa.parallel did not return usable factor eigenvalues in fa.values and fa.simr.")
  }
  list(
    observed_eigenvalues = as.numeric(observed),
    reference_eigenvalues = as.numeric(reference),
    n_factors = as.integer(sum(observed > reference)),
    n_used = as.integer(nrow(dat))
  )
}
