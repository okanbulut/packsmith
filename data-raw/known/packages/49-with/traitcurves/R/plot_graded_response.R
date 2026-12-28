#' Plot graded response category probabilities
#'
#' Draws category probability curves from Samejima's logistic graded response
#' model and returns the probabilities with their original category labels.
#' @param fit A list containing item_parameters and category_map as returned by
#'   fit_graded_response.
#' @param item A single item name.
#' @param theta A nonempty numeric vector of finite trait values.
#' @return Invisibly, a data frame with item, theta, category,
#'   original_category, and probability columns.
#' @examples
#' fit <- list(
#'   item_parameters = data.frame(item = 'i1', category = 1:3,
#'                                threshold = c(NA, -1, 1),
#'                                discrimination = 1),
#'   category_map = data.frame(item = 'i1', original_category = c('low', 'mid', 'high'),
#'                             fitted_category = 1:3, observed = TRUE))
#' probabilities <- plot_graded_response(fit, 'i1', c(-2, 0, 2))
#' @export
plot_graded_response <- function(fit, item, theta = seq(-4, 4, length.out = 81)) {
  if (!is.list(fit) || !is.data.frame(fit$item_parameters) ||
      !is.data.frame(fit$category_map)) {
    stop("fit must contain item_parameters and category_map data frames.")
  }
  if (!is.character(item) || length(item) != 1L || is.na(item) || !nzchar(item)) {
    stop("item must be one nonempty item name.")
  }
  if (!is.numeric(theta) || !is.null(dim(theta)) || !length(theta) ||
      anyNA(theta) || any(!is.finite(theta))) {
    stop("theta must be a nonempty numeric vector of finite values.")
  }
  params <- fit$item_parameters
  map <- fit$category_map
  if (!all(c("item", "category", "threshold", "discrimination") %in% names(params)) ||
      !all(c("item", "original_category", "fitted_category", "observed") %in% names(map))) {
    stop("fit is missing required parameter or category-map columns.")
  }
  if (anyNA(params$item) || anyNA(map$item)) stop("Item names in fit cannot be missing.")
  p <- params[params$item == item, , drop = FALSE]
  m <- map[map$item == item, , drop = FALSE]
  if (!nrow(p) || !nrow(m)) stop("Item not found in both fitted parameters and category map: ", item)
  if (!is.logical(m$observed) || anyNA(m$observed)) {
    stop("The category map must mark observed categories as TRUE or FALSE.")
  }
  if (any(!m$observed & !is.na(m$fitted_category))) {
    stop("Dropped categories must have missing fitted category numbers.")
  }
  m <- m[m$observed, , drop = FALSE]
  if (!is.numeric(p$category) || !is.numeric(m$fitted_category) ||
      anyNA(p$category) || anyNA(m$fitted_category) ||
      anyDuplicated(p$category) || anyDuplicated(m$fitted_category) ||
      nrow(p) < 2L || nrow(m) != nrow(p) ||
      !setequal(p$category, seq_len(nrow(p))) ||
      !setequal(m$fitted_category, seq_len(nrow(p))) ||
      anyNA(m$original_category) || anyDuplicated(m$original_category)) {
    stop("Retained categories and their original labels must be complete and uniquely numbered from 1.")
  }
  p <- p[order(p$category), , drop = FALSE]
  m <- m[order(m$fitted_category), , drop = FALSE]
  if (!is.numeric(p$threshold) || !is.na(p$threshold[1L]) ||
      anyNA(p$threshold[-1L]) || any(!is.finite(p$threshold[-1L])) ||
      is.unsorted(p$threshold[-1L], strictly = TRUE) ||
      !is.numeric(p$discrimination) || anyNA(p$discrimination) ||
      any(!is.finite(p$discrimination)) || any(p$discrimination <= 0) ||
      any(p$discrimination != p$discrimination[1L])) {
    stop("The item needs a positive discrimination and increasing finite thresholds, with NA for its lowest category.")
  }
  n <- length(theta)
  k <- nrow(p)
  cumulative <- matrix(0, nrow = n, ncol = k + 1L)
  cumulative[, 1L] <- 1
  for (j in 2:k) {
    cumulative[, j] <- psych::logistic(theta, d = p$threshold[j],
                                      a = p$discrimination[1L])
  }
  probabilities <- cumulative[, seq_len(k), drop = FALSE] -
                   cumulative[, seq_len(k) + 1L, drop = FALSE]
  order_theta <- order(theta)
  graphics::matplot(theta[order_theta], probabilities[order_theta, , drop = FALSE],
                    type = "l", lty = 1, col = seq_len(k), ylim = c(0, 1),
                    xlab = "Trait", ylab = "Category probability", main = item)
  graphics::legend("topright", legend = as.character(m$original_category),
                   col = seq_len(k), lty = 1, title = "Category")
  result <- data.frame(item = rep(item, n * k),
                       theta = rep(theta, each = k),
                       category = rep(p$category, times = n),
                       original_category = rep(m$original_category, times = n),
                       probability = as.vector(t(probabilities)),
                       stringsAsFactors = FALSE)
  invisible(result)
}
