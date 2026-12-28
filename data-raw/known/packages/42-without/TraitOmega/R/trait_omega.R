#' Overall Trait Omega
#'
#' Estimates omega hierarchical and omega total for an item sum using a
#' confirmatory bifactor model.
#'
#' @param responses Numeric data frame or matrix with respondents in rows and
#'   uniquely named items in columns. Reverse-score items before fitting.
#' @param subscales Named list assigning every item to exactly one subscale.
#'   Each subscale must contain at least three items, and at least two
#'   subscales are required.
#' @return A named numeric vector containing omega_hierarchical and
#'   omega_total, using model-implied total-score variance as the denominator.
#' @details The model is fitted by maximum likelihood with full-information
#'   maximum likelihood for missing responses. Respondents with no observed
#'   items are excluded. A warning is issued for negative error variances.
#' @examples
#' n <- 400
#' general <- stats::rnorm(n)
#' groups <- lapply(seq_len(3), function(i) stats::rnorm(n))
#' x <- vapply(seq_len(12), function(i) {
#'   0.5 * general + 0.4 * groups[[ceiling(i / 4)]] +
#'     sqrt(0.59) * stats::rnorm(n)
#' }, numeric(n))
#' colnames(x) <- paste0("item", seq_len(ncol(x)))
#' scales <- list(a = colnames(x)[1:4], b = colnames(x)[5:8],
#'                c = colnames(x)[9:12])
#' trait_omega(x, scales)
#' @export
trait_omega <- function(responses, subscales) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (nrow(responses) == 0L || ncol(responses) == 0L) {
    stop("responses must contain respondents and items.")
  }
  item_names <- colnames(responses)
  if (is.null(item_names) || anyNA(item_names) ||
      any(!nzchar(trimws(item_names))) || anyDuplicated(item_names)) {
    stop("responses must have unique, nonempty column names.")
  }
  if (is.matrix(responses)) {
    if (!is.numeric(responses) || is.complex(responses)) {
      stop("All response columns must be numeric.")
    }
  } else if (!all(vapply(responses, function(x) {
    is.numeric(x) && !is.complex(x)
  }, logical(1)))) {
    stop("All response columns must be numeric.")
  }
  if (!is.list(subscales) || length(subscales) < 2L) {
    stop("subscales must be a named list with at least two subscales.")
  }
  scale_names <- names(subscales)
  if (is.null(scale_names) || anyNA(scale_names) ||
      any(!nzchar(trimws(scale_names))) || anyDuplicated(scale_names)) {
    stop("Subscales must have unique, nonempty names.")
  }
  valid_scales <- vapply(subscales, function(x) {
    is.character(x) && length(x) >= 3L && !anyNA(x) &&
      all(nzchar(trimws(x)))
  }, logical(1))
  if (!all(valid_scales)) {
    stop("Each subscale must contain at least three item names.")
  }
  assigned <- unlist(subscales, use.names = FALSE)
  if (anyDuplicated(assigned) || length(assigned) != length(item_names) ||
      !setequal(assigned, item_names)) {
    stop("Assign every response item to exactly one subscale.")
  }
  x <- as.matrix(responses)
  if (any(!is.finite(x) & !is.na(x))) {
    stop("Responses must not contain infinite values.")
  }
  if (any(colSums(!is.na(x)) == 0L)) {
    stop("Every item must have at least one observed response.")
  }
  if (any(vapply(seq_len(ncol(x)), function(j) {
    length(unique(x[!is.na(x[, j]), j])) < 2L
  }, logical(1)))) {
    stop("Every item must have at least two distinct observed values.")
  }
  x <- x[rowSums(!is.na(x)) > 0L, , drop = FALSE]

  # Internal names avoid model-syntax conflicts with researcher-supplied names.
  internal_items <- paste0("item", seq_along(item_names))
  colnames(x) <- internal_items
  factors <- lapply(subscales, function(items) {
    internal_items[match(items, item_names)]
  })
  names(factors) <- paste0("group", seq_along(factors))
  fit <- DMAR::fa_bifactor(
    data = x, factors = factors, general = "overallTrait",
    estimator = "ML", missing = "fiml", se = "none", output = "fit"
  )
  indices <- DMAR::bifactor_indices(
    fit, general = "overallTrait", denominator = "model_implied"
  )
  required <- c("factor", "omega_H", "omega")
  if (!all(required %in% names(indices))) {
    stop("The bifactor indices did not contain the expected result columns.")
  }
  general_row <- which(indices[["factor"]] == "overallTrait")
  if (length(general_row) != 1L) {
    stop("The bifactor indices did not identify the overall trait uniquely.")
  }
  hierarchical <- indices[["omega_H"]][general_row]
  total <- indices[["omega"]][general_row]
  if (!is.numeric(hierarchical) || !is.numeric(total) ||
      !is.finite(hierarchical) || !is.finite(total)) {
    stop("The fitted model did not produce finite omega estimates.")
  }
  if (length(attr(indices, "improper")) > 0L) {
    warning("The fitted model has negative error variances; interpret omega cautiously.")
  }
  c(omega_hierarchical = as.numeric(hierarchical),
    omega_total = as.numeric(total))
}
