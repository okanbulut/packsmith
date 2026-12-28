#' Overall Trait Omega
#'
#' Estimate hierarchical and total omega for an equally weighted item sum
#' using an orthogonal bifactor model. Responses are treated as continuous.
#'
#' @param data A data frame or matrix of numeric item responses, with named
#'   columns and one respondent per row. Reverse-score items beforehand.
#' @param subscales A named list of character vectors assigning every item
#'   column to exactly one subscale.
#' @return A one-row data frame with numeric columns omega_hierarchical and
#'   omega_total, using the model-implied variance of the item sum.
#' @details Partially missing responses are handled by full-information maximum
#'   likelihood, assuming missingness at random. Respondents with all items
#'   missing are excluded. Hierarchical omega measures the proportion of score
#'   variance attributable to the general factor; total omega includes all
#'   common factors. This unconstrained model requires at least three
#'   subscales, each with at least three items. The function checks convergence,
#'   admissibility, and local identification and stops if these checks fail.
#' @examples
#' n <- 800
#' groups <- rep(seq_len(4), each = 4)
#' general <- stats::rnorm(n)
#' specific <- matrix(stats::rnorm(n * 4), nrow = n)
#' x <- sapply(seq_along(groups), function(i) {
#'   0.6 * general + 0.4 * specific[, groups[i]] +
#'     sqrt(0.48) * stats::rnorm(n)
#' })
#' colnames(x) <- paste0('item', seq_len(ncol(x)))
#' scales <- lapply(seq_len(4), functiong <- function(g) colnames(x)[groups == g])
#' names(scales) <- paste0('scale', seq_len(4))
#' trait_omega(x, scales)
#' @export
trait_omega <- function(data, subscales) {
  if (!is.data.frame(data) && !is.matrix(data)) {
    stop('data must be a numeric matrix or data frame.', call. = FALSE)
  }
  items <- colnames(data)
  if (is.null(items) || !length(items) || anyNA(items) ||
      any(!nzchar(trimws(items))) || anyDuplicated(items)) {
    stop('data must have unique, nonempty item column names.', call. = FALSE)
  }
  if (is.matrix(data)) {
    if (!is.numeric(data)) {
      stop('All item responses must be numeric.', call. = FALSE)
    }
    data <- as.data.frame(data)
  }
  if (!all(vapply(data, function(x) is.numeric(x) && is.null(dim(x)),
                  logical(1)))) {
    stop('All item columns must be numeric vectors.', call. = FALSE)
  }
  if (any(vapply(data, function(x) any(is.infinite(x)), logical(1)))) {
    stop('Item responses must not contain infinite values.', call. = FALSE)
  }
  if (!is.list(subscales) || length(subscales) < 3L) {
    stop('Supply at least three subscales; fewer require an additional identifying assumption.',
         call. = FALSE)
  }
  scale_names <- names(subscales)
  if (is.null(scale_names) || anyNA(scale_names) ||
      any(!nzchar(trimws(scale_names))) || anyDuplicated(scale_names)) {
    stop('Give every subscale a unique, nonempty name.', call. = FALSE)
  }
  if (any(scale_names %in% items)) {
    stop('Subscale names must differ from item names.', call. = FALSE)
  }
  valid_scale <- vapply(subscales, function(x) {
    is.character(x) && length(x) >= 3L && !anyNA(x) &&
      all(nzchar(trimws(x)))
  }, logical(1))
  if (!all(valid_scale)) {
    stop('Each subscale must contain at least three named items.', call. = FALSE)
  }
  assigned <- unlist(subscales, use.names = FALSE)
  if (anyDuplicated(assigned) || length(assigned) != length(items) ||
      !setequal(assigned, items)) {
    stop('Assign every data column to exactly one subscale.', call. = FALSE)
  }
  data <- data[rowSums(!is.na(data)) > 0L, , drop = FALSE]
  if (nrow(data) < 3L || any(vapply(data, function(x) {
    sum(!is.na(x)) < 3L || length(unique(x[!is.na(x)])) < 2L
  }, logical(1)))) {
    stop('Each item needs at least three observed responses and some variation.',
         call. = FALSE)
  }

  general <- 'traitomega_general'
  while (general %in% c(items, scale_names)) general <- paste0(general, '_g')
  fit <- DMAR::fa_bifactor(
    data = data, factors = subscales, general = general,
    estimator = 'ML', missing = 'fiml', se = 'standard', output = 'fit',
    control = list(iter.max = 10000L, rel.tol = 1e-8)
  )
  indices <- DMAR::bifactor_indices(fit, general = general,
                                    denominator = 'model_implied')
  if (!all(c('factor', 'omega', 'omega_H') %in% names(indices))) {
    stop('The bifactor indices did not contain the expected columns.', call. = FALSE)
  }
  if (!all(c('optim', 'ParTable', 'vcov') %in% methods::slotNames(fit))) {
    stop('The fitted model does not expose the information needed for identification checks.',
         call. = FALSE)
  }
  optim <- methods::slot(fit, 'optim')
  if (!isTRUE(optim$converged)) {
    stop('The bifactor model did not converge.', call. = FALSE)
  }
  pars <- methods::slot(fit, 'ParTable')
  if (!all(c('lhs', 'op', 'rhs', 'est') %in% names(pars))) {
    stop('The fitted model parameter table is incomplete.', call. = FALSE)
  }
  get_estimates <- function(lhs, op, rhs) {
    vapply(seq_along(rhs), function(i) {
      at <- which(pars$lhs == lhs[i] & pars$op == op & pars$rhs == rhs[i])
      if (length(at) != 1L || !is.finite(pars$est[at])) {
        stop('The fitted model is missing a finite parameter estimate.', call. = FALSE)
      }
      pars$est[at]
    }, numeric(1))
  }
  p <- length(items)
  group <- rep(scale_names, lengths(subscales))[match(items, assigned)]
  g <- get_estimates(rep(general, p), '=~', items)
  s <- get_estimates(group, '=~', items)
  errors <- get_estimates(items, '~~', items)
  if (any(errors < 0)) {
    stop('The fitted model has negative error variances and is inadmissible.',
         call. = FALSE)
  }

  # The covariance Jacobian must have full column rank at the solution.
  ij <- which(upper.tri(matrix(0, p, p), diag = TRUE), arr.ind = TRUE)
  a <- ij[, 1L]
  b <- ij[, 2L]
  jac <- matrix(0, nrow(ij), 3L * p)
  for (k in seq_len(p)) {
    jac[, k] <- (a == k) * g[b] + (b == k) * g[a]
    same <- group[a] == group[b]
    jac[, p + k] <- same * ((a == k) * s[b] + (b == k) * s[a])
    jac[, 2L * p + k] <- as.numeric(a == k & b == k)
  }
  norms <- sqrt(colSums(jac^2))
  if (any(!is.finite(norms)) || any(norms == 0)) {
    stop('The fitted bifactor model is not locally identified.', call. = FALSE)
  }
  singular <- svd(sweep(jac, 2L, norms, '/'), nu = 0, nv = 0)$d
  if (length(singular) < ncol(jac) || min(singular) <= max(singular) * 1e-7) {
    stop('The fitted bifactor model is not locally identified.', call. = FALSE)
  }

  # The parameter covariance also reflects the missing-data pattern.
  vc <- methods::slot(fit, 'vcov')$vcov
  if (!is.matrix(vc) || !nrow(vc) || nrow(vc) != ncol(vc) ||
      any(!is.finite(vc)) || any(diag(vc) <= 0)) {
    stop('The parameter covariance is unavailable or invalid; check identification and missing-data coverage.',
         call. = FALSE)
  }
  cor_vc <- vc / outer(sqrt(diag(vc)), sqrt(diag(vc)))
  ev <- eigen((cor_vc + t(cor_vc)) / 2, symmetric = TRUE,
              only.values = TRUE)$values
  if (min(ev) <= max(ev) * 1e-9) {
    stop('The parameter covariance is singular or not positive definite; check identification and missing-data coverage.',
         call. = FALSE)
  }
  row <- which(indices$factor == general)
  if (length(row) != 1L || !is.finite(indices$omega_H[row]) ||
      !is.finite(indices$omega[row])) {
    stop('The fitted model did not yield finite general-factor omega indices.',
         call. = FALSE)
  }

  # The measurement table reports omega for the sum of the items as scored.
  measurement <- DMAR::fa_bifactor(
    data = data, factors = subscales, general = general,
    estimator = 'ML', missing = 'fiml', se = 'standard', output = 'measurement',
    control = list(iter.max = 10000L, rel.tol = 1e-8)
  )
  if (!all(c('term', 'estimate') %in% names(measurement))) {
    stop('The measurement table did not contain the expected columns.', call. = FALSE)
  }
  h_row <- which(measurement$term == paste0('omega_H_', general))
  t_row <- which(measurement$term == paste0('omega_', general))
  if (length(h_row) != 1L || length(t_row) != 1L ||
      !is.finite(measurement$estimate[h_row]) ||
      !is.finite(measurement$estimate[t_row])) {
    stop('The measurement table did not contain finite raw-score omega estimates.',
         call. = FALSE)
  }
  data.frame(omega_hierarchical = as.numeric(measurement$estimate[h_row]),
             omega_total = as.numeric(measurement$estimate[t_row]))
}
