#' Reliable change in pre and post scores
#'
#' Calculate the Jacobson–Truax reliable change index and classify individual
#' changes as improved, unchanged, or deteriorated.
#'
#' @param pre Numeric vector of pre scores.
#' @param post Numeric vector of post scores in the same order as pre.
#' @param reliability Reliability coefficient from 0 inclusive to 1 exclusive.
#' @param reference_sd Positive reference-sample standard deviation. If NULL,
#'   it is estimated from the observed pre scores.
#' @param confidence Two-sided confidence level strictly between 0 and 1.
#' @param higher_is_better Logical; whether higher scores represent improvement.
#' @return A data frame containing pre, post, change,
#'   standard_error_difference, rci, and classification for each person.
#'   Missing score pairs have missing change, rci, and classification.
#' @details The method assumes comparable scores, a suitable reliability
#'   estimate, equal measurement error at both occasions, independent
#'   measurement errors, and approximately normal errors. Values exactly at
#'   either normal threshold are classified as unchanged.
#' @examples
#' pre <- c(40, 50, 60, NA)
#' post <- c(60, 50, 40, 55)
#' reliable_change(pre, post, reliability = 0.5, reference_sd = 10)
#' @export
reliable_change <- function(pre, post, reliability, reference_sd = NULL,
                            confidence = 0.95, higher_is_better = TRUE) {
  if (!is.numeric(pre) || !is.null(dim(pre)) ||
      !is.numeric(post) || !is.null(dim(post))) {
    stop("pre and post must be numeric vectors.")
  }
  if (length(pre) != length(post)) {
    stop("pre and post must have the same length.")
  }
  if (any(!is.finite(pre) & !is.na(pre)) ||
      any(!is.finite(post) & !is.na(post))) {
    stop("pre and post must contain finite scores or missing values.")
  }
  if (!is.numeric(reliability) || length(reliability) != 1L ||
      !is.finite(reliability) || reliability < 0 || reliability >= 1) {
    stop("reliability must be one finite number from 0 inclusive to 1 exclusive.")
  }
  if (!is.null(reference_sd) &&
      (!is.numeric(reference_sd) || length(reference_sd) != 1L ||
       !is.finite(reference_sd) || reference_sd <= 0)) {
    stop("reference_sd must be NULL or one positive finite number.")
  }
  if (!is.numeric(confidence) || length(confidence) != 1L ||
      !is.finite(confidence) || confidence <= 0 || confidence >= 1) {
    stop("confidence must be one finite number strictly between 0 and 1.")
  }
  if (!is.logical(higher_is_better) || length(higher_is_better) != 1L ||
      is.na(higher_is_better)) {
    stop("higher_is_better must be TRUE or FALSE.")
  }

  if (is.null(reference_sd)) {
    observed_pre <- pre[!is.na(pre)]
    if (length(observed_pre) < 2L) {
      stop("At least two observed pre scores are needed to estimate reference_sd.")
    }
    reference_sd <- stats::sd(observed_pre)
    if (!is.finite(reference_sd) || reference_sd <= 0) {
      stop("The observed pre scores must have a positive finite standard deviation.")
    }
  }

  standard_error <- reference_sd * sqrt(2 * (1 - reliability))
  if (!is.finite(standard_error) || standard_error <= 0) {
    stop("The settings must give a positive finite standard error of the difference.")
  }
  threshold <- stats::qnorm((1 - confidence) / 2, lower.tail = FALSE)
  change <- post - pre
  rci <- change / standard_error
  classification <- rep(NA_character_, length(pre))
  observed <- !is.na(pre) & !is.na(post)
  classification[observed] <- "unchanged"
  positive <- observed & rci > threshold
  negative <- observed & rci < -threshold
  classification[positive] <- if (higher_is_better) "improved" else "deteriorated"
  classification[negative] <- if (higher_is_better) "deteriorated" else "improved"

  data.frame(
    pre = pre,
    post = post,
    change = change,
    standard_error_difference = rep(standard_error, length(pre)),
    rci = rci,
    classification = classification,
    row.names = NULL
  )
}
