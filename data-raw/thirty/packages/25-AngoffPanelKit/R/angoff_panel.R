#' Angoff panel analysis
#'
#' Calculate an Angoff cut score, its standard error across complete judges,
#' and each judge's agreement with the remaining panel.
#'
#' @param ratings Numeric matrix or data frame with judges in rows and items
#'   in columns. Ratings must be between zero and rating_max; missing values
#'   are allowed.
#' @param rating_max Positive finite maximum rating. Use 1 for proportions or
#'   100 for percentages.
#' @return A list containing the cut_score and standard_error in item-score
#'   units, n_complete_judges, complete_judges, and a judges data frame.
#'   The data frame contains judge, n_items, correlation, and rmse. Agreement
#'   compares each judge with the other judges' available item means on the
#'   proportion scale. Judges without row names are identified by row number.
#' @details The cut score assumes equally weighted, dichotomously scored items.
#'   Its standard error treats complete judges as independent, exchangeable
#'   panel members; it does not include uncertainty from items or examinees.
#'   Agreement is not a measure of repeatability over time.
#' @examples
#' ratings <- matrix(stats::runif(12), nrow = 3, ncol = 4)
#' angoff_panel(ratings)
#' @export
angoff_panel <- function(ratings, rating_max = 1) {
  if (!is.numeric(rating_max) || length(rating_max) != 1L ||
      is.na(rating_max) || !is.finite(rating_max) || rating_max <= 0) {
    stop("rating_max must be one positive, finite number.")
  }
  if (!is.matrix(ratings) && !is.data.frame(ratings)) {
    stop("ratings must be a numeric matrix or data frame.")
  }
  if (nrow(ratings) == 0L || ncol(ratings) == 0L) {
    stop("ratings must contain at least one judge and one item.")
  }
  if (is.data.frame(ratings)) {
    numeric_columns <- vapply(ratings, function(x) {
      is.numeric(x) && is.null(dim(x))
    }, logical(1))
    if (!all(numeric_columns)) {
      stop("Every ratings column must be a numeric vector.")
    }
    ratings <- as.matrix(ratings)
  } else if (!is.numeric(ratings)) {
    stop("ratings must contain numeric values.")
  }
  if (any(!is.finite(ratings) & !is.na(ratings)) ||
      any(ratings < 0 | ratings > rating_max, na.rm = TRUE)) {
    stop("Non-missing ratings must be finite and between zero and rating_max.")
  }

  judge_names <- rownames(ratings)
  if (is.null(judge_names)) {
    judge_names <- as.character(seq_len(nrow(ratings)))
  }
  scores <- ratings / rating_max
  complete <- rowSums(is.na(scores)) == 0L
  n_complete <- sum(complete)
  if (n_complete == 0L) {
    stop("At least one judge must have ratings for every item.")
  }

  totals <- rowSums(scores[complete, , drop = FALSE])
  cut_score <- mean(totals)
  standard_error <- if (n_complete >= 2L) {
    stats::sd(totals) / sqrt(n_complete)
  } else {
    NA_real_
  }

  n_judges <- nrow(scores)
  n_items <- integer(n_judges)
  correlation <- rep(NA_real_, n_judges)
  rmse <- rep(NA_real_, n_judges)
  for (i in seq_len(n_judges)) {
    others <- colMeans(scores[-i, , drop = FALSE], na.rm = TRUE)
    comparable <- !is.na(scores[i, ]) & !is.na(others)
    n_items[i] <- sum(comparable)
    if (n_items[i] > 0L) {
      own <- scores[i, comparable]
      panel <- others[comparable]
      rmse[i] <- sqrt(mean((own - panel)^2))
      if (n_items[i] >= 2L && any(own != own[1L]) &&
          any(panel != panel[1L])) {
        correlation[i] <- stats::cor(own, panel)
      }
    }
  }

  list(
    cut_score = cut_score,
    standard_error = standard_error,
    n_complete_judges = as.integer(n_complete),
    complete_judges = judge_names[complete],
    judges = data.frame(
      judge = judge_names,
      n_items = n_items,
      correlation = correlation,
      rmse = rmse,
      stringsAsFactors = FALSE
    )
  )
}
