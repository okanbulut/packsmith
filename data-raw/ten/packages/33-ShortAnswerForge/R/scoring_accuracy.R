#' Evaluate short-answer scoring accuracy
#'
#' Compares predicted and human scores using agreement, quadratic weighted
#' Cohen's kappa, and numeric error measures. Evaluate on responses not used
#' to train the scorer.
#' @param predicted Numeric vector of predicted scores.
#' @param observed Numeric vector of human scores aligned with predicted.
#' @param score_scale Increasing numeric vector of permitted scores. By default,
#'   the sorted union of non-missing scores is used.
#' @return A list containing a one-row metrics data frame and a confusion matrix
#'   with observed scores in rows and predicted scores in columns.
#' @details Adjacent agreement and quadratic weights use category positions in
#'   the score scale. Error measures use the numeric score differences. Kappa is
#'   missing when its chance-disagreement denominator is zero.
#' @examples
#' scoring_accuracy(c(0, 1, 2, 1), c(0, 2, 2, 1), c(0, 1, 2))
#' @export
scoring_accuracy <- function(predicted, observed, score_scale = NULL) {
  if (!is.numeric(predicted) || !is.null(dim(predicted)) ||
      !is.numeric(observed) || !is.null(dim(observed)) ||
      length(predicted) != length(observed))
    stop("predicted and observed must be aligned numeric vectors.")
  values <- c(predicted[!is.na(predicted)], observed[!is.na(observed)])
  if (any(!is.finite(values))) stop("Non-missing scores must be finite.")
  if (is.null(score_scale)) {
    score_scale <- sort(unique(values))
  } else if (!is.numeric(score_scale) || !is.null(dim(score_scale)) ||
             length(score_scale) == 0L || any(!is.finite(score_scale)) ||
             anyDuplicated(score_scale) || is.unsorted(score_scale, strictly = TRUE)) {
    stop("score_scale must be a nonempty, strictly increasing vector of finite numbers.")
  }
  if (any(!values %in% score_scale))
    stop("Every non-missing score must belong to score_scale.")

  complete <- !is.na(predicted) & !is.na(observed)
  obs <- observed[complete]
  pred <- predicted[complete]
  n <- length(obs)
  k <- length(score_scale)
  obs_index <- match(obs, score_scale)
  pred_index <- match(pred, score_scale)
  labels <- format(score_scale, digits = 17, trim = TRUE)
  confusion <- table(observed = factor(obs_index, levels = seq_len(k), labels = labels),
                     predicted = factor(pred_index, levels = seq_len(k), labels = labels))
  exact <- adjacent <- kappa <- mae <- rmse <- NA_real_
  if (n > 0L) {
    exact <- mean(obs_index == pred_index)
    adjacent <- mean(abs(obs_index - pred_index) <= 1L)
    errors <- pred - obs
    mae <- mean(abs(errors))
    rmse <- sqrt(mean(errors^2))
    if (k > 1L) {
      distances <- outer(seq_len(k), seq_len(k), "-") / (k - 1)
      disagreement <- distances^2
      expected <- outer(rowSums(confusion), colSums(confusion)) / n^2
      if (sum(expected * disagreement) > 0) {
        result <- psych::cohen.kappa(confusion, n.obs = n)
        if (is.null(result$weighted.kappa))
          stop("psych::cohen.kappa did not return weighted.kappa.")
        kappa <- unname(result$weighted.kappa)
      }
    }
  }
  metrics <- data.frame(n_total = length(predicted), n_complete = n,
                        n_excluded = length(predicted) - n,
                        exact_agreement = exact, adjacent_agreement = adjacent,
                        quadratic_weighted_kappa = kappa,
                        mean_absolute_error = mae, root_mean_squared_error = rmse)
  list(metrics = metrics, confusion_matrix = confusion)
}
