#' Test-retest reliability and agreement
#'
#' Estimates a single-measure intraclass correlation coefficient (ICC) and
#' draws a Bland–Altman plot for paired measurements.
#'
#' @param test Numeric vector of first-occasion scores.
#' @param retest Numeric vector of second-occasion scores in the same participant order.
#' @param icc_type One of "ICC1", "ICC2", or "ICC3". The default is "ICC2".
#' @param conf_level Confidence level for the ICC interval, strictly between 0 and 1.
#' @return Invisibly, a list containing the number of complete pairs and excluded
#'   participants, the ICC type and confidence level, a named ICC estimate and
#'   interval, a data frame of plot points, and named Bland–Altman lines.
#' @details ICC1 uses a one-way random-effects model. ICC2 uses a two-way
#'   random-effects model for absolute agreement. ICC3 uses a two-way model
#'   with fixed occasions for consistency. Bland–Altman differences are test
#'   minus retest; the limits are the mean difference plus or minus 1.96
#'   sample standard deviations. Their usual interpretation assumes that the
#'   differences are approximately normally distributed. Participants with a
#'   missing score on either occasion are excluded from both analyses.
#' @examples
#' test <- c(10, 12, 15, 18, 20, 23)
#' retest <- c(11, 12, 14, 19, 21, 22)
#' result <- test_retest(test, retest)
#' @export
test_retest <- function(test, retest, icc_type = "ICC2", conf_level = 0.95) {
  valid_vector <- function(x) {
    is.numeric(x) && !is.complex(x) && is.null(dim(x))
  }
  if (!valid_vector(test) || !valid_vector(retest)) {
    stop("test and retest must be numeric vectors.", call. = FALSE)
  }
  if (length(test) != length(retest)) {
    stop("test and retest must have the same length.", call. = FALSE)
  }
  if (length(icc_type) != 1L || !is.character(icc_type) ||
      is.na(icc_type) || !icc_type %in% c("ICC1", "ICC2", "ICC3")) {
    stop("icc_type must be one of ICC1, ICC2, or ICC3.", call. = FALSE)
  }
  if (length(conf_level) != 1L || !is.numeric(conf_level) ||
      is.complex(conf_level) || !is.finite(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("conf_level must be a finite number strictly between 0 and 1.", call. = FALSE)
  }
  bad_score <- function(x) {
    is.nan(x) | (!is.na(x) & !is.finite(x))
  }
  if (any(bad_score(test)) || any(bad_score(retest))) {
    stop("Scores must be finite numbers or NA; replace NaN and infinite values.", call. = FALSE)
  }

  keep <- !is.na(test) & !is.na(retest)
  n_excluded <- sum(!keep)
  test <- test[keep]
  retest <- retest[keep]
  n <- length(test)
  if (n < 2L) {
    stop("At least two complete pairs are required.", call. = FALSE)
  }

  point_mean <- (test + retest) / 2
  difference <- test - retest
  mean_difference <- mean(difference)
  spread <- stats::sd(difference)
  limits <- c(mean_difference = mean_difference,
              lower_limit = mean_difference - 1.96 * spread,
              upper_limit = mean_difference + 1.96 * spread)
  if (!all(is.finite(c(point_mean, difference, limits)))) {
    stop("Scores are too large to calculate finite plot statistics; rescale them.", call. = FALSE)
  }

  fit <- tryCatch(
    psych::ICC(cbind(test = test, retest = retest), missing = TRUE,
               alpha = 1 - conf_level, lmer = FALSE, check.keys = FALSE),
    error = function(e) {
      stop("Could not calculate the ICC; check for degenerate or insufficient data: ",
           conditionMessage(e), call. = FALSE)
    }
  )
  row <- match(icc_type, fit$results$type)
  if (is.na(row)) {
    stop("The requested ICC was not returned by psych::ICC.", call. = FALSE)
  }
  icc <- c(estimate = fit$results$ICC[row],
           lower = fit$results[["lower bound"]][row],
           upper = fit$results[["upper bound"]][row])
  if (length(icc) != 3L || !all(is.finite(icc))) {
    stop("The ICC or its confidence interval is not identifiable for these data; check for degenerate measurements.", call. = FALSE)
  }

  points <- data.frame(mean = point_mean, difference = difference)
  BlandAltmanLeh::bland.altman.plot(test, retest, two = 1.96, mode = 1,
                                    graph.sys = "base", conf.int = 0,
                                    silent = TRUE)
  invisible(list(n = n, n_excluded = n_excluded, icc_type = icc_type,
                 conf_level = conf_level, icc = icc, points = points,
                 lines = limits))
}
