#' Screening questionnaire ROC analysis
#'
#' Calculate empirical AUC and all cutoffs maximizing Youden's index for a
#' binary reference outcome. Observations are assumed to be independent.
#'
#' @param score Numeric vector of questionnaire scores.
#' @param outcome Binary vector coded 0 for reference-negative and 1 for
#'   reference-positive.
#' @param direction Either "higher" if higher scores indicate positive status,
#'   or "lower" if lower scores indicate positive status. Defaults to "higher".
#' @return A data frame with one row per optimal cutoff and numeric columns
#'   auc, cutoff, sensitivity, specificity, and youden. Cutoffs are ROC threshold
#'   midpoints; scores at or above a cutoff are positive for "higher", and scores
#'   at or below it are positive for "lower". Infinite cutoffs can represent
#'   classifying everyone or no one as positive.
#' @details Observations missing either score or outcome are removed with a
#'   warning. The score direction is specified in advance rather than selected
#'   from the data.
#' @examples
#' score <- c(0, 2, 1, 3)
#' outcome <- c(0, 0, 1, 1)
#' screen_roc(score, outcome)
#' @export
screen_roc <- function(score, outcome, direction = "higher") {
  if (!is.numeric(score) || !is.null(dim(score))) {
    stop("score must be a numeric vector.", call. = FALSE)
  }
  if (!is.atomic(outcome) || !is.null(dim(outcome)) ||
      !(is.numeric(outcome) || is.logical(outcome) ||
        is.character(outcome) || is.factor(outcome))) {
    stop("outcome must be a binary vector coded 0 and 1.", call. = FALSE)
  }
  if (length(score) != length(outcome)) {
    stop("score and outcome must have the same length.", call. = FALSE)
  }
  if (!is.character(direction) || length(direction) != 1L ||
      is.na(direction) || !direction %in% c("higher", "lower")) {
    stop("direction must be either 'higher' or 'lower'.", call. = FALSE)
  }

  missing <- is.na(score) | is.na(outcome)
  if (any(missing)) {
    warning(sprintf("Removed %d observation(s) with missing score or outcome.",
                    sum(missing)), call. = FALSE)
    score <- score[!missing]
    outcome <- outcome[!missing]
  }
  if (any(!is.finite(score))) {
    stop("Remaining scores must be finite.", call. = FALSE)
  }
  if (is.logical(outcome)) {
    outcome <- as.integer(outcome)
  }
  outcome <- as.character(outcome)
  if (any(!outcome %in% c("0", "1"))) {
    stop("outcome must contain only values coded 0 and 1.", call. = FALSE)
  }
  if (!all(c("0", "1") %in% outcome)) {
    stop("Both outcome classes, 0 and 1, must be present.", call. = FALSE)
  }

  curve <- pROC::roc(response = outcome, predictor = score,
                     levels = c("0", "1"),
                     direction = if (direction == "higher") "<" else ">",
                     percent = FALSE, quiet = TRUE)
  area <- as.numeric(pROC::auc(curve))
  points <- pROC::coords(curve, x = "all",
                         ret = c("threshold", "sensitivity", "specificity"))

  # Compare integer count products so mathematically tied indices remain tied.
  n_positive <- sum(outcome == "1")
  n_negative <- sum(outcome == "0")
  true_positive <- round(points$sensitivity * n_positive)
  true_negative <- round(points$specificity * n_negative)
  index_numerator <- n_negative * true_positive + n_positive * true_negative -
    n_positive * n_negative
  best <- index_numerator == max(index_numerator)

  data.frame(auc = rep(area, sum(best)),
             cutoff = as.numeric(points$threshold[best]),
             sensitivity = as.numeric(points$sensitivity[best]),
             specificity = as.numeric(points$specificity[best]),
             youden = as.numeric(index_numerator[best] /
                                   (n_positive * n_negative)))
}
