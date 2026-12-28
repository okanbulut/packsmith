#' Raw Cronbach's alpha and item deletion
#'
#' Calculate raw Cronbach's alpha for a questionnaire and after deleting each
#' item, using pairwise available responses.
#'
#' @param responses A numeric data frame or matrix with people in rows and at
#'   least two already-scored items in uniquely named columns. Missing responses
#'   may be NA or NaN; infinite responses are not allowed.
#' @return A list containing raw_alpha, n_people_missing, and item_deleted. The
#'   last element is a data frame with item, n_missing, and
#'   raw_alpha_if_deleted columns.
#' @details Each variance uses all responses to its item, and each covariance
#'   uses all people who answered both items. No responses are imputed or
#'   reversed. Negative alpha values are retained. Alpha is NA when fewer than
#'   two items remain, a required covariance is unavailable, or the sum of the
#'   covariance matrix is zero. Pairwise covariance matrices need not be
#'   positive semidefinite.
#'
#'   Cronbach's alpha equals reliability only under restrictive assumptions,
#'   including that items measure one trait equally well. It is otherwise
#'   usually too low, although correlated errors can make it too high. A
#'   negative value can indicate an item that needs reverse scoring.
#' @examples
#' responses <- data.frame(
#'   q1 = c(1, 2, 3, 4, 2),
#'   q2 = c(2, NA, 3, 5, 3),
#'   q3 = c(1, 3, 4, 4, 2)
#' )
#' item_drop_alpha(responses)
#' @export
item_drop_alpha <- function(responses) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a numeric data frame or matrix.")
  }
  if (ncol(responses) < 2L) {
    stop("responses must contain at least two items in columns.")
  }
  item_names <- colnames(responses)
  if (is.null(item_names) || anyNA(item_names) ||
      any(!nzchar(trimws(item_names))) || anyDuplicated(item_names)) {
    stop("Give every item a unique, nonempty column name.")
  }
  if (is.data.frame(responses)) {
    numeric_columns <- vapply(responses, function(x) {
      is.numeric(x) && !is.complex(x) && is.null(dim(x))
    }, logical(1))
    if (!all(numeric_columns)) {
      stop("Every item column must be numeric and already scored.")
    }
  } else if (!is.numeric(responses) || is.complex(responses)) {
    stop("responses must contain numeric, already-scored items.")
  }
  responses <- as.matrix(responses)
  if (any(is.infinite(responses))) {
    stop("Replace infinite responses with valid scores or NA.")
  }

  missing <- is.na(responses)
  n_people_missing <- as.integer(sum(rowSums(missing) > 0L))
  n_missing <- as.integer(colSums(missing))
  k <- ncol(responses)

  if (nrow(responses) < 2L) {
    covariances <- matrix(NA_real_, k, k,
                          dimnames = list(item_names, item_names))
  } else {
    covariances <- stats::cov(responses, use = "pairwise.complete.obs")
  }

  raw_alpha <- item_drop_alpha_from_cov(covariances, nrow(responses))
  deleted <- vapply(seq_len(k), function(i) {
    item_drop_alpha_from_cov(covariances[-i, -i, drop = FALSE],
                             nrow(responses))
  }, numeric(1))

  list(
    raw_alpha = raw_alpha,
    n_people_missing = n_people_missing,
    item_deleted = data.frame(
      item = item_names,
      n_missing = n_missing,
      raw_alpha_if_deleted = unname(deleted),
      stringsAsFactors = FALSE
    )
  )
}

#' @noRd
item_drop_alpha_from_cov <- function(covariances, n_people) {
  k <- ncol(covariances)
  if (k < 2L || any(!is.finite(covariances))) {
    return(NA_real_)
  }
  total <- sum(covariances)
  item_variances <- sum(diag(covariances))
  if (!is.finite(total) || !is.finite(item_variances) || total == 0) {
    return(NA_real_)
  }

  # psych also computes statistics requiring an invertible covariance matrix.
  if (k >= 3L && all(diag(covariances) > 0)) {
    eigenvalues <- eigen(covariances, symmetric = TRUE,
                         only.values = TRUE)$values
    if (all(is.finite(eigenvalues)) &&
        min(eigenvalues) > max(eigenvalues) * 1e-10) {
      result <- psych::alpha(covariances, n.obs = n_people,
                             check.keys = FALSE, delete = FALSE,
                             warnings = FALSE, impute = NULL,
                             discrete = FALSE)
      if (is.null(result$total) || is.null(result$total$raw_alpha) ||
          length(result$total$raw_alpha) != 1L ||
          !is.numeric(result$total$raw_alpha)) {
        stop("psych::alpha did not return the expected total raw_alpha.")
      }
      return(unname(result$total$raw_alpha))
    }
  }

  # Two-item, singular, and indefinite pairwise matrices still have a defined
  # raw alpha whenever all required covariances and their sum are available.
  k / (k - 1) * (1 - item_variances / total)
}
