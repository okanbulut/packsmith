#' Score Likert subscales and estimate reliability
#'
#' Reverse-code selected items, calculate prorated totals, and estimate raw
#' Cronbach's alpha using pairwise available responses.
#'
#' @param responses A numeric data frame or matrix with respondents in rows
#'   and uniquely named items in columns. Missing responses may be NA.
#' @param subscales A named list of nonempty character vectors of item names.
#' @param reverse Character vector of item names to reverse-code.
#' @param minimum Named numeric vector of permitted minima for reversed items.
#' @param maximum Named numeric vector of permitted maxima for reversed items.
#' @return A list containing a numeric data frame of subscale scores and a
#'   reliability data frame with subscale and alpha columns.
#' @details Proration multiplies the mean of available responses by the
#'   number of items, assuming answered items represent missing items. Alpha
#'   uses pairwise covariances without imputation or item deletion. It is NA
#'   for a single-item subscale, unavailable covariances, or a nonpositive
#'   total variance. Alpha assumes a common construct and its interpretation
#'   as reliability requires appropriate measurement assumptions.
#' @examples
#' responses <- data.frame(a = c(1, 2, NA, 4),
#'                         b = c(4, 3, 2, NA),
#'                         c = c(2, NA, 3, 4))
#' score_subscales(responses, list(first = c("a", "b"),
#'                                 second = c("b", "c")),
#'                 reverse = "b", minimum = c(b = 1), maximum = c(b = 4))
#' @export
score_subscales <- function(responses, subscales, reverse = character(),
                            minimum = NULL, maximum = NULL) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (is.matrix(responses)) {
    if (!is.numeric(responses)) stop("All response columns must be numeric.")
  } else if (!all(vapply(responses, is.numeric, logical(1)))) {
    stop("All response columns must be numeric.")
  }
  item_names <- colnames(responses)
  if (is.null(item_names) || anyNA(item_names) || any(!nzchar(item_names)) ||
      anyDuplicated(item_names)) {
    stop("responses must have unique, nonempty column names.")
  }
  if (!is.list(subscales) || !length(subscales) || is.null(names(subscales)) ||
      anyNA(names(subscales)) || any(!nzchar(names(subscales))) ||
      anyDuplicated(names(subscales))) {
    stop("subscales must be a nonempty list with unique, nonempty names.")
  }
  valid_scale <- vapply(subscales, function(x) {
    is.character(x) && length(x) > 0L && !anyNA(x) &&
      all(nzchar(x)) && !anyDuplicated(x) && all(x %in% item_names)
  }, logical(1))
  if (!all(valid_scale)) {
    stop("Each subscale must contain distinct item names present in responses.")
  }
  if (!is.character(reverse) || anyNA(reverse) || anyDuplicated(reverse) ||
      any(!reverse %in% item_names)) {
    stop("reverse must contain distinct item names present in responses.")
  }
  items <- as.matrix(responses)
  if (any(!is.finite(items) & !is.na(items))) {
    stop("responses must contain only finite numbers or missing values.")
  }
  if (length(reverse)) {
    valid_bounds <- function(x) {
      is.numeric(x) && !is.null(names(x)) && !anyNA(names(x)) &&
        all(nzchar(names(x))) && !anyDuplicated(names(x)) &&
        all(reverse %in% names(x)) && all(is.finite(x[reverse]))
    }
    if (!valid_bounds(minimum) || !valid_bounds(maximum)) {
      stop("Supply finite, uniquely named minimum and maximum values for every reversed item.")
    }
    lo <- unname(minimum[reverse])
    hi <- unname(maximum[reverse])
    if (any(lo >= hi)) stop("Each reversed item's minimum must be less than its maximum.")
    for (j in seq_along(reverse)) {
      x <- items[, reverse[j]]
      if (any(x < lo[j] | x > hi[j], na.rm = TRUE)) {
        stop("Responses for reversed item '", reverse[j], "' are outside its permitted range.")
      }
    }
    if (nrow(items) > 0L) {
      items[, reverse] <- psych::reverse.code(
        keys = rep(-1, length(reverse)), items = items[, reverse, drop = FALSE],
        mini = lo, maxi = hi
      )
    }
  }

  scores <- matrix(NA_real_, nrow = nrow(items), ncol = length(subscales),
                   dimnames = list(rownames(items), names(subscales)))
  alphas <- rep(NA_real_, length(subscales))
  for (i in seq_along(subscales)) {
    x <- items[, subscales[[i]], drop = FALSE]
    k <- ncol(x)
    available <- rowSums(!is.na(x))
    scored <- NULL
    if (nrow(x) >= 3L && k >= 2L && nrow(x) != k &&
        all(colSums(!is.na(x)) >= 2L)) {
      keys <- matrix(1, nrow = k, ncol = 1L,
                     dimnames = list(colnames(x), names(subscales)[i]))
      scored <- suppressWarnings(tryCatch(
        psych::scoreItems(keys, x, totals = FALSE, missing = TRUE,
                          impute = "none", delete = FALSE, digits = 15)$scores,
        error = function(e) NULL
      ))
    }
    if (!is.null(scored) && length(scored) == nrow(x) &&
        all(is.finite(scored[available > 0L]))) {
      values <- as.numeric(scored) * k
    } else {
      values <- rowMeans(x, na.rm = TRUE) * k
    }
    values[available == 0L] <- NA_real_
    scores[, i] <- values

    if (k >= 2L && nrow(x) >= 2L) {
      covariance <- suppressWarnings(tryCatch(
        stats::cov(x, use = "pairwise.complete.obs"),
        error = function(e) NULL
      ))
      if (!is.null(covariance) && all(is.finite(covariance))) {
        total_variance <- sum(covariance)
        if (is.finite(total_variance) && total_variance > 0) {
          alpha <- k / (k - 1) * (1 - sum(diag(covariance)) / total_variance)
          if (is.finite(alpha)) alphas[i] <- alpha
        }
      }
    }
  }
  list(scores = as.data.frame(scores, optional = TRUE),
       reliability = data.frame(subscale = names(subscales), alpha = alphas,
                                row.names = NULL, stringsAsFactors = FALSE))
}
