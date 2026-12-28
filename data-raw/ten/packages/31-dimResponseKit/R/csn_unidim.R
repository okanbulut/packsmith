#' Conditional nonpositive covariance test
#'
#' Test the conditional nonpositive item covariance condition for binary
#' responses using the CSN resampling method.
#'
#' @details The condition is necessary under the CSN model assumptions, but
#'   satisfying it does not guarantee unidimensionality. Rows with any missing
#'   response are removed before analysis.
#' @param responses A data frame or matrix of binary zero-one item responses,
#'   with respondents in rows.
#' @param replications Positive integer number of resampling replications.
#' @param permutation_fraction Proportion used by the resampling procedure,
#'   greater than zero and at most one.
#' @return A list with numeric statistic and p_value elements and integer
#'   n_used, the number of complete respondents.
#' @examples
#' x <- replicate(5, sample(rep(0:1, 40)))
#' result <- csn_unidim(x, replications = 5)
#' @export
csn_unidim <- function(responses, replications = 400,
                       permutation_fraction = 0.75) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a data frame or matrix.")
  }
  if (ncol(responses) < 3L) {
    stop("responses must contain at least three items.")
  }
  if (length(replications) != 1L || !is.numeric(replications) ||
      is.na(replications) || !is.finite(replications) || replications < 1 ||
      replications != floor(replications) ||
      replications > .Machine$integer.max) {
    stop("replications must be a positive integer.")
  }
  if (length(permutation_fraction) != 1L ||
      !is.numeric(permutation_fraction) || is.na(permutation_fraction) ||
      !is.finite(permutation_fraction) || permutation_fraction <= 0 ||
      permutation_fraction > 1) {
    stop("permutation_fraction must be greater than 0 and at most 1.")
  }

  dat <- as.data.frame(responses)
  valid <- vapply(dat, function(x) is.numeric(x) || is.logical(x), logical(1))
  if (!all(valid)) {
    stop("Each item must contain numeric or logical zero-one responses.")
  }
  dat <- dat[stats::complete.cases(dat), , drop = FALSE]
  if (nrow(dat) < 4L) {
    stop("At least four complete respondents are required.")
  }
  if (any(!vapply(dat, function(x) all(is.finite(x) & x %in% c(0, 1)),
                  logical(1)))) {
    stop("Complete responses must contain only 0 and 1.")
  }
  if (any(vapply(dat, function(x) length(unique(x)) < 2L, logical(1)))) {
    stop("Each item must contain both 0 and 1 after removing missing rows.")
  }
  dat[] <- lapply(dat, as.integer)

  utils::capture.output(result <- sirt::unidim.test.csn(
    dat, RR = as.integer(replications), prop.perm = permutation_fraction,
    progress = FALSE
  ))
  if (!is.numeric(result$stat) || length(result$stat) != 1L ||
      !is.finite(result$stat) || !is.numeric(result$p) ||
      length(result$p) != 1L || !is.finite(result$p)) {
    stop("sirt::unidim.test.csn did not return usable stat and p values.")
  }
  list(
    statistic = as.numeric(result$stat),
    p_value = as.numeric(result$p),
    n_used = as.integer(nrow(dat))
  )
}
