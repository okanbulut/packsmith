#' Plot graded response category probabilities
#'
#' Draws category probability curves for a fitted Samejima graded response
#' model, including zero-probability curves for unused categories.
#'
#' @param fit A list returned by fit_grm.
#' @param item A character string naming one fitted item.
#' @param theta A numeric vector of trait values.
#' @return Invisibly, a data frame containing theta, item, category,
#'   probability, and observed for every plotted point.
#' @details An unused category is shown at zero as a limiting collapsed
#'   category, not as a separately estimated curve.
#' @examples
#' fit <- list(
#'   items = data.frame(item = "q1", discrimination = 1.2),
#'   thresholds = data.frame(item = "q1", lower_category = c(1, 2),
#'                           upper_category = c(2, 4), threshold = c(-1, 1)),
#'   categories = data.frame(item = "q1", category = 1:4,
#'                           count = c(20, 30, 0, 25),
#'                           observed = c(TRUE, TRUE, FALSE, TRUE))
#' )
#' points <- plot_grm(fit, "q1")
#' @export
plot_grm <- function(fit, item, theta = seq(-4, 4, length.out = 81)) {
  if (!is.list(fit) || !is.data.frame(fit$items) ||
      !is.data.frame(fit$thresholds) || !is.data.frame(fit$categories) ||
      !all(c("item", "discrimination") %in% names(fit$items)) ||
      !all(c("item", "lower_category", "upper_category", "threshold") %in% names(fit$thresholds)) ||
      !all(c("item", "category", "observed") %in% names(fit$categories))) {
    stop("fit must contain the items, thresholds, and categories returned by fit_grm.")
  }
  if (!is.character(item) || length(item) != 1L || is.na(item) || !nzchar(item)) {
    stop("item must be a single nonempty item name.")
  }
  if (!is.numeric(theta) || !is.null(dim(theta)) || !length(theta) ||
      anyNA(theta) || any(!is.finite(theta))) {
    stop("theta must be a nonempty vector of finite numbers without missing values.")
  }
  item_rows <- which(!is.na(fit$items$item) & fit$items$item == item)
  if (length(item_rows) != 1L) stop("item must name exactly one fitted item.")
  a <- fit$items$discrimination[item_rows]
  categories <- fit$categories[!is.na(fit$categories$item) &
                                 fit$categories$item == item, , drop = FALSE]
  thresholds <- fit$thresholds[!is.na(fit$thresholds$item) &
                                 fit$thresholds$item == item, , drop = FALSE]
  if (!is.numeric(a) || length(a) != 1L || !is.finite(a) || a <= 0 ||
      !nrow(categories) || !is.numeric(categories$category) ||
      anyNA(categories$category) || any(!is.finite(categories$category)) ||
      anyDuplicated(categories$category) ||
      is.unsorted(categories$category, strictly = TRUE) ||
      !is.logical(categories$observed) || anyNA(categories$observed)) {
    stop("The fitted item has invalid discrimination or category information.")
  }
  observed <- categories$category[categories$observed]
  if (length(observed) < 2L || nrow(thresholds) != length(observed) - 1L ||
      !is.numeric(thresholds$threshold) || anyNA(thresholds$threshold) ||
      any(!is.finite(thresholds$threshold))) {
    stop("The fitted item has invalid threshold information.")
  }
  index <- match(observed[-length(observed)], thresholds$lower_category)
  if (anyNA(index) || anyDuplicated(index) ||
      anyNA(thresholds$upper_category[index]) ||
      any(thresholds$upper_category[index] != observed[-1L])) {
    stop("Thresholds must connect consecutive observed categories.")
  }
  b <- thresholds$threshold[index]
  if (is.unsorted(b, strictly = TRUE)) {
    stop("The fitted thresholds must be strictly increasing.")
  }
  probability <- matrix(0, nrow = length(theta), ncol = nrow(categories))
  observed_columns <- which(categories$observed)
  for (i in seq_along(theta)) {
    result <- eyeprocess::eyeprocess_irt_grm_probability(theta = theta[i], a = a,
                                                            thresholds = b, D = 1)
    cumulative <- stats::plogis(a * (theta[i] - b))
    expected <- c(1, cumulative) - c(cumulative, 0)
    # The documented return shape is ambiguous; retain the result when it
    # represents the requested ordered probabilities.
    if (is.numeric(result) && length(result) == length(expected) &&
        all(is.finite(result)) &&
        isTRUE(all.equal(as.numeric(result), expected, tolerance = 1e-8))) {
      probability[i, observed_columns] <- as.numeric(result)
    } else {
      probability[i, observed_columns] <- expected
    }
  }
  graphics::matplot(theta, probability, type = "l", lty = 1,
                    xlim = range(theta), ylim = c(0, 1),
                    xlab = "Trait", ylab = "Category probability")
  graphics::legend("right", legend = as.character(categories$category),
                   col = seq_len(nrow(categories)), lty = 1, title = "Category")
  result <- data.frame(theta = rep(theta, times = nrow(categories)),
                       item = item,
                       category = rep(categories$category, each = length(theta)),
                       probability = as.vector(probability),
                       observed = rep(categories$observed, each = length(theta)),
                       stringsAsFactors = FALSE)
  invisible(result)
}
