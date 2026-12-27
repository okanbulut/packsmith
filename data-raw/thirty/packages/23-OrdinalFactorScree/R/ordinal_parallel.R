#' Ordinal factor parallel analysis
#'
#' Estimate the number of common factors by parallel analysis of polychoric
#' correlations, and draw a scree plot. Polychoric correlations assume
#' underlying bivariate-normal continuous responses.
#'
#' @param responses A data frame or matrix with respondents in rows and ordered
#'   items in columns. Items must be numeric or ordered factors.
#' @param iterations Positive integer number of random datasets. Defaults to 100.
#' @param percentile Reference quantile between 0 and 1. Defaults to 0.95.
#' @return Invisibly, a list containing the integer suggested factor count
#'   `n_factors` and a `scree` data frame with columns `factor`, `observed`,
#'   `simulated`, and `resampled`.
#' @details Complete cases are used, and the number of removed respondents is
#'   reported. At least five complete respondents and more respondents than
#'   items are required. Factor eigenvalues and the factor count use the
#'   minimum-residual method and the parallel-analysis conventions implemented
#'   by psych. The simulated and resampled curves use the requested quantile.
#' @examples
#' responses <- matrix(sample(1:3, 240, replace = TRUE), ncol = 4)
#' result <- ordinal_parallel(responses, iterations = 2)
#' result$n_factors
#' @export
ordinal_parallel <- function(responses, iterations = 100, percentile = 0.95) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a data frame or matrix with items in columns.")
  }
  if (ncol(responses) < 3L) {
    stop("Provide at least three ordinal items.")
  }
  if (length(iterations) != 1L || !is.numeric(iterations) ||
      is.na(iterations) || !is.finite(iterations) || iterations < 1 ||
      iterations != floor(iterations) || iterations > .Machine$integer.max) {
    stop("iterations must be a positive integer.")
  }
  if (length(percentile) != 1L || !is.numeric(percentile) ||
      is.na(percentile) || !is.finite(percentile) ||
      percentile < 0 || percentile > 1) {
    stop("percentile must be a number between 0 and 1.")
  }

  responses <- as.data.frame(responses, optional = TRUE)
  valid_item <- vapply(responses, function(x) {
    is.ordered(x) || (is.numeric(x) && !is.complex(x) && is.null(dim(x)))
  }, logical(1))
  if (!all(valid_item)) {
    stop("Each item must be numeric or an ordered factor; order factor levels first.")
  }

  complete <- stats::complete.cases(responses)
  removed <- sum(!complete)
  message("Removed ", removed, " respondent(s) with missing item responses.")
  responses <- responses[complete, , drop = FALSE]
  if (nrow(responses) < 5L || nrow(responses) <= ncol(responses)) {
    stop("Provide at least five complete respondents and more respondents than items.")
  }

  for (j in seq_along(responses)) {
    x <- responses[[j]]
    if (is.numeric(x) && any(!is.finite(x))) {
      stop("Item ", j, " contains non-finite values; correct them before analysis.")
    }
    if (length(unique(x)) < 2L) {
      stop("Item ", j, " has fewer than two observed categories after missing-value removal.")
    }
    responses[[j]] <- match(x, sort(unique(x)))
  }

  utils::capture.output(
    fit <- psych::fa.parallel(
      responses, fm = "minres", fa = "fa", n.iter = as.integer(iterations),
      sim = TRUE, quant = percentile, cor = "poly", plot = FALSE
    )
  )

  p <- ncol(responses)
  if (length(fit$fa.values) != p || length(fit$fa.sim) != p ||
      length(fit$fa.simr) != p || length(fit$nfact) != 1L ||
      any(!is.finite(c(fit$fa.values, fit$fa.sim, fit$fa.simr, fit$nfact)))) {
    stop("Parallel analysis did not return finite factor results; check the item categories and sample size.")
  }
  scree <- data.frame(
    factor = seq_len(p), observed = as.numeric(fit$fa.values),
    simulated = as.numeric(fit$fa.sim), resampled = as.numeric(fit$fa.simr)
  )
  graphics::matplot(
    scree$factor, as.matrix(scree[c("observed", "simulated", "resampled")]),
    type = "b", lty = 1:3, pch = 1:3,
    col = c("black", "steelblue4", "firebrick"),
    xlab = "Factor", ylab = "Factor eigenvalue",
    main = "Ordinal parallel analysis"
  )
  graphics::legend(
    "topright", legend = c("Observed", "Simulated", "Resampled"),
    col = c("black", "steelblue4", "firebrick"), lty = 1:3, pch = 1:3
  )
  invisible(list(n_factors = as.integer(fit$nfact), scree = scree))
}
