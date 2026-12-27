#' Krippendorff's alpha with a bootstrap confidence interval
#'
#' Calculates agreement among raters and a percentile confidence interval
#' by resampling whole rated units.
#'
#' @param ratings A matrix or data frame with units in rows and raters in
#'   columns. Missing ratings are represented by NA.
#' @param level Measurement level: nominal, ordinal, interval, or ratio.
#' @param conf_level Confidence level, strictly between zero and one.
#' @param n_boot Positive integer number of bootstrap replicates.
#' @return A named list containing numeric elements alpha, lower, upper, and
#'   conf_level, and an integer element n_boot.
#' @details Units with fewer than two observed ratings do not contribute to
#'   the estimate. Bootstrap samples retain the missing ratings within each
#'   selected unit. Non-finite bootstrap estimates are omitted from the
#'   percentile interval, with a warning.
#' @examples
#' ratings <- matrix(c(1, 1, 2, 2, 1, 2, 1, NA, 2, 2, 1, 1),
#'                   ncol = 3)
#' rater_alpha(ratings, n_boot = 20)
#' @export
rater_alpha <- function(ratings, level = "nominal", conf_level = 0.95,
                        n_boot = 1000L) {
  if (!is.matrix(ratings) && !is.data.frame(ratings)) {
    stop("ratings must be a matrix or data frame with units in rows.")
  }
  if (length(level) != 1L || is.na(level) || !is.character(level) ||
      !level %in% c("nominal", "ordinal", "interval", "ratio")) {
    stop("level must be one of nominal, ordinal, interval, or ratio.")
  }
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || !is.finite(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("conf_level must be a number strictly between 0 and 1.")
  }
  if (!is.numeric(n_boot) || length(n_boot) != 1L || is.na(n_boot) ||
      !is.finite(n_boot) || n_boot < 1 || n_boot != floor(n_boot) ||
      n_boot > .Machine$integer.max) {
    stop("n_boot must be a positive integer within R's integer range.")
  }
  n_boot <- as.integer(n_boot)

  ratings <- as.matrix(ratings)
  if (!(is.numeric(ratings) && !is.complex(ratings)) &&
      !is.character(ratings)) {
    stop("ratings must contain numeric or character ratings.")
  }
  if (level %in% c("interval", "ratio") && !is.numeric(ratings)) {
    stop("interval and ratio ratings must be numeric.")
  }
  if (is.numeric(ratings) && any(!is.finite(ratings) & !is.na(ratings))) {
    stop("ratings must not contain infinite values; use NA for missing ratings.")
  }

  result <- list(alpha = NA_real_, lower = NA_real_, upper = NA_real_,
                 conf_level = as.numeric(conf_level), n_boot = n_boot)
  if (nrow(ratings) == 0L || ncol(ratings) < 2L) {
    warning("Alpha and its interval cannot be calculated: ratings need units and at least two raters.")
    return(result)
  }

  result$alpha <- rater_alpha_estimate(ratings, level)
  if (!is.finite(result$alpha)) {
    warning("Alpha and its interval could not be calculated from these ratings.")
    return(result)
  }

  estimates <- numeric(n_boot)
  for (i in seq_len(n_boot)) {
    units <- sample.int(nrow(ratings), nrow(ratings), replace = TRUE)
    estimates[i] <- rater_alpha_estimate(ratings[units, , drop = FALSE], level)
  }
  valid <- is.finite(estimates)
  if (!all(valid)) {
    warning(sum(!valid), " bootstrap replicate(s) produced no finite alpha and were omitted.")
  }
  if (!any(valid)) {
    warning("The bootstrap confidence interval could not be calculated.")
    return(result)
  }

  tail_probability <- (1 - conf_level) / 2
  limits <- stats::quantile(estimates[valid],
                            probs = c(tail_probability, 1 - tail_probability),
                            names = FALSE)
  result$lower <- as.numeric(limits[1L])
  result$upper <- as.numeric(limits[2L])
  result
}

#' @noRd
rater_alpha_estimate <- function(ratings, level) {
  tryCatch({
    fit <- suppressWarnings(DMAR::krippendorff_alpha(
      ratings, level = level, ci_method = "none"
    ))
    value <- fit$value[fit$term == "krippendorff_alpha"]
    if (length(value) != 1L || !is.numeric(value) || !is.finite(value)) {
      return(NA_real_)
    }
    as.numeric(value)
  }, error = function(e) NA_real_)
}
