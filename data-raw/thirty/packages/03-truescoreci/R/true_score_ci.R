#' True Score Confidence Intervals
#'
#' Calculate the classical standard error of measurement and a normal-error
#' interval around each observed score.
#'
#' @details The intervals assume normally distributed, constant measurement
#'   errors and treat reliability and the score standard deviation as known.
#'   They are not regression-adjusted true-score estimates.
#' @param scores Numeric vector of observed test scores. Missing scores are
#'   retained in the result.
#' @param reliability Reliability coefficient between 0 and 1, inclusive.
#' @param score_sd Nonnegative standard deviation of test scores. If NULL, it
#'   is estimated from the nonmissing scores.
#' @param level Confidence level strictly between 0 and 1.
#' @return A data frame with numeric columns score, sem, lower, and upper,
#'   and one row per input score.
#' @examples
#' true_score_ci(c(100, 110, NA), reliability = 0.84, score_sd = 10)
#' @export
true_score_ci <- function(scores, reliability, score_sd = NULL, level = 0.95) {
  if (!is.numeric(scores) || is.complex(scores) || !is.null(dim(scores))) {
    stop("scores must be a numeric vector.")
  }
  if (any(!is.finite(scores) & !is.na(scores))) {
    stop("Nonmissing scores must be finite.")
  }
  if (!is.numeric(reliability) || is.complex(reliability) ||
      length(reliability) != 1L || !is.finite(reliability) ||
      reliability < 0 || reliability > 1) {
    stop("reliability must be a finite number between 0 and 1.")
  }
  if (!is.numeric(level) || is.complex(level) || length(level) != 1L ||
      !is.finite(level) || level <= 0 || level >= 1) {
    stop("level must be a finite number strictly between 0 and 1.")
  }
  if (!is.null(score_sd) &&
      (!is.numeric(score_sd) || is.complex(score_sd) ||
       length(score_sd) != 1L || !is.finite(score_sd) || score_sd < 0)) {
    stop("score_sd must be NULL or a finite nonnegative number.")
  }

  scores <- as.numeric(scores)
  scores[is.na(scores)] <- NA_real_
  if (is.null(score_sd)) {
    if (sum(!is.na(scores)) < 2L) {
      stop("At least two nonmissing scores are required to estimate score_sd.")
    }
    score_sd <- stats::sd(scores, na.rm = TRUE)
    if (!is.finite(score_sd)) {
      stop("The estimated score standard deviation is not finite; supply a finite score_sd.")
    }
  }

  sem <- psychometric::SE.Meas(score_sd, reliability)
  result <- data.frame(
    score = scores,
    sem = rep(as.numeric(sem), length(scores)),
    lower = rep(NA_real_, length(scores)),
    upper = rep(NA_real_, length(scores))
  )
  for (i in which(!is.na(scores))) {
    interval <- psychometric::CI.obs(scores[i], score_sd, reliability, level = level)
    result$lower[i] <- interval$LCL
    result$upper[i] <- interval$UCL
  }
  result
}
