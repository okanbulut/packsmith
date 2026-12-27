#' Agreement between two raters
#'
#' Calculate percent agreement, Cohen's kappa, and ordinal weighted kappa
#' with confidence intervals for independent subjects.
#'
#' @param ratings A two-column data frame or matrix with one subject per row.
#' @param levels A vector of all possible categories in substantive order.
#' @param weights Ordinal disagreement weighting: "quadratic" or "linear".
#' @param conf_level Confidence level strictly between zero and one.
#' @return A data frame with columns measure, estimate, lower, upper, and n.
#'   Percent agreement and its limits are percentages; kappa results are on
#'   the coefficient scale. Incomplete pairs are removed. Undefined results
#'   are NA with a warning.
#' @details Percent agreement uses an exact binomial interval. Kappa intervals
#'   use the normal approximation and variances from psych::cohen.kappa.
#'   Normal-approximation limits are not constrained to the coefficient range.
#' @examples
#' ratings <- data.frame(rater1 = c(1, 2, 2, 3, 1, 3),
#'                       rater2 = c(1, 2, 3, 3, 2, 3))
#' rater_agreement(ratings, levels = 1:3, weights = "linear")
#' @export
rater_agreement <- function(ratings, levels, weights = "quadratic",
                            conf_level = 0.95) {
  if (!(is.data.frame(ratings) || is.matrix(ratings)) || ncol(ratings) != 2L) {
    stop("ratings must be a two-column data frame or matrix.")
  }
  if (missing(levels) || is.null(levels) || !is.atomic(levels) ||
      !is.null(dim(levels)) || length(levels) == 0L || anyNA(levels)) {
    stop("levels must be a nonempty vector of non-missing categories in order.")
  }
  category_names <- as.character(levels)
  if (anyDuplicated(category_names)) {
    stop("levels must contain distinct categories.")
  }
  weights <- match.arg(weights, c("quadratic", "linear"))
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || !is.finite(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("conf_level must be a single number strictly between 0 and 1.")
  }

  first <- ratings[, 1L]
  second <- ratings[, 2L]
  if (!is.atomic(first) || !is.atomic(second) ||
      !is.null(dim(first)) || !is.null(dim(second))) {
    stop("Each ratings column must be an atomic vector of categories.")
  }
  complete <- !is.na(first) & !is.na(second)
  first <- as.character(first[complete])
  second <- as.character(second[complete])
  n <- length(first)
  result <- data.frame(
    measure = c("percent_agreement", "kappa", "weighted_kappa"),
    estimate = rep(NA_real_, 3L), lower = rep(NA_real_, 3L),
    upper = rep(NA_real_, 3L), n = rep(n, 3L),
    stringsAsFactors = FALSE
  )
  if (n == 0L) {
    warning("No complete rating pairs remain; all estimates and intervals are NA.")
    return(result)
  }
  if (any(!first %in% category_names) || any(!second %in% category_names)) {
    stop("Every complete rating must be included in levels.")
  }

  matches <- sum(first == second)
  agreement_ci <- stats::binom.test(matches, n, conf.level = conf_level)$conf.int
  result$estimate[1L] <- 100 * matches / n
  result$lower[1L] <- 100 * agreement_ci[1L]
  result$upper[1L] <- 100 * agreement_ci[2L]

  # Both marginal distributions concentrated on the same category imply
  # expected agreement of one, so neither kappa is defined.
  if (length(category_names) == 1L ||
      (length(unique(first)) == 1L && length(unique(second)) == 1L &&
       first[1L] == second[1L])) {
    warning("Kappa estimates and intervals are undefined; returning NA.")
    return(result)
  }

  counts <- table(factor(first, levels = category_names),
                  factor(second, levels = category_names))
  fit <- tryCatch(
    psych::cohen.kappa(counts, n.obs = n, alpha = 1 - conf_level,
                       w.exp = if (weights == "linear") 1 else 2),
    error = function(e) NULL
  )
  if (is.null(fit)) {
    warning("Kappa calculation failed; kappa estimates and intervals are NA.")
    return(result)
  }

  estimates <- c(fit$kappa, fit$weighted.kappa)
  variances <- c(fit$var.kappa, fit$var.weighted)
  if (length(estimates) != 2L || length(variances) != 2L ||
      !is.numeric(estimates) || !is.numeric(variances)) {
    warning("Kappa results were unavailable; estimates and intervals are NA.")
    return(result)
  }
  critical <- stats::qnorm((1 + conf_level) / 2)
  undefined <- FALSE
  for (i in seq_len(2L)) {
    row <- i + 1L
    if (is.finite(estimates[i])) {
      result$estimate[row] <- estimates[i]
      if (is.finite(variances[i]) && variances[i] >= 0) {
        margin <- critical * sqrt(variances[i])
        if (is.finite(margin)) {
          result$lower[row] <- estimates[i] - margin
          result$upper[row] <- estimates[i] + margin
        } else {
          undefined <- TRUE
        }
      } else {
        undefined <- TRUE
      }
    } else {
      undefined <- TRUE
    }
  }
  if (undefined) {
    warning("Some kappa estimates or intervals are undefined; returning NA for them.")
  }
  result
}
