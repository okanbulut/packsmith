#' EAP scoring with known 2PL item parameters
#'
#' Estimate respondent abilities by expected a posteriori scoring under a
#' locally independent 2PL model with a normal prior. Item parameter
#' uncertainty is not included.
#'
#' @param responses Numeric matrix or data frame with respondents in rows and
#'   items in columns. Responses must be 0, 1, or missing.
#' @param items Data frame with numeric columns a and b, in response-column
#'   order. Discriminations a must be positive.
#' @param prior_mean Numeric prior mean.
#' @param prior_sd Positive numeric prior standard deviation.
#' @param D Positive logistic scaling constant matching the calibration.
#' @param lower Numeric lower integration limit.
#' @param upper Numeric upper integration limit.
#' @param nqp Integer number of quadrature points, at least two.
#' @return A numeric vector of EAP estimates in respondent order, named by
#'   response row names when present. Respondents with no observed responses
#'   receive NA.
#' @examples
#' items <- data.frame(a = stats::runif(4, 0.7, 1.5),
#'                     b = stats::rnorm(4))
#' responses <- matrix(stats::rbinom(12, 1, 0.5), nrow = 3)
#' responses[1, 2] <- NA
#' score_eap_2pl(responses, items)
#' @export
score_eap_2pl <- function(responses, items, prior_mean = 0, prior_sd = 1,
                          D = 1, lower = -4, upper = 4, nqp = 33) {
  if (is.data.frame(responses)) {
    if (!all(vapply(responses, is.numeric, logical(1)))) {
      stop("All response columns must be numeric and coded 0, 1, or NA.")
    }
    responses <- as.matrix(responses)
  } else if (!is.matrix(responses) || !is.numeric(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (any(!is.na(responses) & responses != 0 & responses != 1)) {
    stop("Responses must be coded 0, 1, or NA.")
  }
  if (!is.data.frame(items) || sum(names(items) == "a") != 1L ||
      sum(names(items) == "b") != 1L) {
    stop("items must be a data frame with one column each named a and b.")
  }
  if (nrow(items) != ncol(responses)) {
    stop("items must have one row for each response column, in the same order.")
  }
  if (!is.numeric(items[["a"]]) || !is.numeric(items[["b"]]) ||
      any(!is.finite(items[["a"]])) || any(!is.finite(items[["b"]])) ||
      any(items[["a"]] <= 0)) {
    stop("Item a and b values must be finite numeric values, with a positive.")
  }
  scalar_finite <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x)
  }
  if (!scalar_finite(prior_mean)) {
    stop("prior_mean must be a finite numeric scalar.")
  }
  if (!scalar_finite(prior_sd) || prior_sd <= 0) {
    stop("prior_sd must be a positive finite numeric scalar.")
  }
  if (!scalar_finite(D) || D <= 0) {
    stop("D must be a positive finite numeric scalar.")
  }
  if (!scalar_finite(lower) || !scalar_finite(upper) || lower >= upper) {
    stop("lower and upper must be finite numeric scalars with lower < upper.")
  }
  if (!scalar_finite(nqp) || nqp < 2 || nqp != floor(nqp) ||
      nqp > .Machine$integer.max) {
    stop("nqp must be an integer between 2 and the maximum R integer.")
  }

  estimates <- rep(NA_real_, nrow(responses))
  names(estimates) <- rownames(responses)
  for (i in seq_len(nrow(responses))) {
    observed <- !is.na(responses[i, ])
    if (!any(observed)) next
    item_matrix <- cbind(a = items[["a"]][observed],
                         b = items[["b"]][observed], c = 0, d = 1)
    estimates[i] <- catR::eapEst(
      it = item_matrix, x = as.numeric(responses[i, observed]),
      model = NULL, D = D, priorDist = "norm",
      priorPar = c(prior_mean, prior_sd), lower = lower, upper = upper,
      nqp = as.integer(nqp)
    )
  }
  estimates
}
