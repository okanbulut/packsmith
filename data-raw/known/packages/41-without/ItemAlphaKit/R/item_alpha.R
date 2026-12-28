#' Raw Cronbach's Alpha and Item Deletion
#'
#' Calculate raw Cronbach's alpha for a questionnaire and after deleting each
#' item, using pairwise-complete covariance estimates.
#'
#' @details Alpha describes internal consistency. Interpreting it as reliability
#'   assumes a suitable common scale, essentially tau-equivalent items, and
#'   uncorrelated errors. Items should already be scored in the same direction.
#'   Pairwise covariance estimates need not form a positive semidefinite matrix;
#'   an alpha with a nonpositive or otherwise undefined total variance is returned
#'   as missing.
#' @param responses A numeric data frame or matrix with respondents in rows and
#'   at least three items in columns. Missing responses are allowed.
#' @return A list containing numeric scalar `overall_alpha` and data frame
#'   `item_deleted`, with columns `item` and `alpha`.
#' @references Cronbach, L. J. (1951). Coefficient alpha and the internal
#'   structure of tests. Psychometrika, 16, 297-334.
#' @examples
#' responses <- matrix(stats::rnorm(40), ncol = 4)
#' responses[1, 1] <- NA_real_
#' item_alpha(responses)
#' @export
item_alpha <- function(responses) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (ncol(responses) < 3L || nrow(responses) < 2L) {
    stop("responses must have at least two respondents and three items.")
  }
  if (is.data.frame(responses)) {
    if (!all(vapply(responses, is.numeric, logical(1)))) {
      stop("Every item in responses must be numeric.")
    }
    responses <- as.matrix(responses)
  }
  if (!is.numeric(responses)) {
    stop("Every item in responses must be numeric.")
  }
  if (any(!is.finite(responses) & !is.na(responses))) {
    stop("Replace infinite responses with valid scores or missing values.")
  }

  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- rep("", ncol(responses))
  unnamed <- is.na(item_names) | !nzchar(item_names)
  item_names[unnamed] <- as.character(which(unnamed))

  covariance <- stats::cov(responses, use = "pairwise.complete.obs")
  if (any(!is.finite(covariance))) {
    stop("A required variance or covariance cannot be estimated; provide at least two usable paired observations for every item pair.")
  }

  # Regularization lets psych handle constant or non-positive-definite items;
  # its effect on raw alpha is removed below.
  scale <- max(abs(covariance))
  if (scale == 0) scale <- 1
  covariance <- covariance / scale
  smallest <- min(eigen(covariance, symmetric = TRUE, only.values = TRUE)$values)
  ridge <- if (smallest < 1e-6) 1e-6 - smallest else 0
  adjusted <- covariance + diag(ridge, ncol(covariance))

  fit <- psych::alpha(adjusted, n.obs = nrow(responses),
                      check.keys = FALSE, delete = FALSE,
                      warnings = FALSE, discrete = FALSE)
  if (is.null(fit$total) || is.null(fit$total$raw_alpha) ||
      is.null(fit$alpha.drop) || is.null(fit$alpha.drop$raw_alpha)) {
    stop("psych::alpha did not return the expected raw alpha results.")
  }
  overall_raw <- fit$total$raw_alpha
  deleted_raw <- fit$alpha.drop$raw_alpha
  if (length(overall_raw) != 1L || length(deleted_raw) != ncol(responses) ||
      any(!is.finite(c(overall_raw, deleted_raw)))) {
    stop("psych::alpha returned invalid raw alpha results.")
  }

  overall <- item_alpha_unadjust(overall_raw, covariance, ridge)
  deleted <- vapply(seq_len(ncol(responses)), function(i) {
    item_alpha_unadjust(deleted_raw[i], covariance[-i, -i, drop = FALSE], ridge)
  }, numeric(1))

  list(overall_alpha = overall,
       item_deleted = data.frame(item = item_names, alpha = deleted,
                                 row.names = NULL))
}

#' Remove the diagonal regularization from raw alpha
#' @noRd
item_alpha_unadjust <- function(alpha, covariance, ridge) {
  total <- sum(covariance)
  if (!is.finite(total) || total <= 0) return(NA_real_)
  value <- alpha * ((total + ncol(covariance) * ridge) / total)
  if (!is.finite(value)) NA_real_ else unname(value)
}
