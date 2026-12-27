#' Link two forms using Stocking-Lord linking
#'
#' Place new-form 2PL item parameters on a reference-form scale using
#' common-item characteristic curves.
#'
#' @param reference Data frame with columns item, a, and b for the reference form.
#' @param new Data frame with columns item, a, and b for the new form.
#' @param theta Numeric vector of reference-scale ability points. Defaults to
#'   81 equally spaced points from -4 to 4.
#' @return A list containing A, B, anchors, reference, and new. The constants
#'   satisfy theta_reference = A * theta_new + B. The new data frame contains
#'   item, a, and b on the reference scale.
#' @details The method assumes unidimensional, locally independent responses,
#'   a common logistic convention, and invariant common-item parameters.
#'   Ability points are weighted by the standard normal density. Optimization
#'   uses a relative tolerance of 1e-10 and at most 1000 iterations per fit.
#' @examples
#' reference <- data.frame(item = c('i1', 'i2', 'i3'),
#'                         a = c(1, 1.2, 0.8), b = c(-1, 0, 1))
#' new <- data.frame(item = c('i1', 'i2', 'i3', 'i4'),
#'                   a = c(1.1, 1.32, 0.88, 1),
#'                   b = c(-1.2, -0.2, 0.8, 1.2))
#' linked <- link_forms(reference, new)
#' @export
link_forms <- function(reference, new, theta = seq(-4, 4, length.out = 81)) {
  check_form <- function(x, label) {
    if (!is.data.frame(x) || !all(c('item', 'a', 'b') %in% names(x))) {
      stop(label, ' must be a data frame with item, a, and b columns.', call. = FALSE)
    }
    if (anyDuplicated(names(x))) {
      stop(label, ' must not have duplicate column names.', call. = FALSE)
    }
    if (!is.atomic(x$item) || !is.null(dim(x$item))) {
      stop(label, '$item must be a vector of item identifiers.', call. = FALSE)
    }
    ids <- as.character(x$item)
    if (anyNA(ids) || any(!nzchar(trimws(ids)))) {
      stop(label, ' contains missing or empty item identifiers.', call. = FALSE)
    }
    if (anyDuplicated(ids)) {
      stop(label, ' contains duplicate item identifiers.', call. = FALSE)
    }
    if (!is.numeric(x$a) || !is.numeric(x$b) ||
        !is.null(dim(x$a)) || !is.null(dim(x$b)) ||
        any(!is.finite(x$a)) || any(!is.finite(x$b)) || any(x$a <= 0)) {
      stop(label, ' must have finite numeric parameters and positive discriminations.',
           call. = FALSE)
    }
    ids
  }

  ref_ids <- check_form(reference, 'reference')
  new_ids <- check_form(new, 'new')
  if (!is.numeric(theta) || !is.null(dim(theta)) || length(theta) < 2L ||
      any(!is.finite(theta)) || length(unique(theta)) < 2L) {
    stop('theta must contain at least two distinct finite numeric points.', call. = FALSE)
  }
  log_weights <- stats::dnorm(theta, log = TRUE)
  if (!any(is.finite(log_weights))) {
    stop('theta points are too extreme to calculate normal weights.', call. = FALSE)
  }
  weights <- exp(log_weights - max(log_weights))
  weights <- weights / sum(weights)
  if (length(unique(theta[weights > 0])) < 2L) {
    stop('theta must contain at least two distinct points with positive normal weights.',
         call. = FALSE)
  }

  anchors <- ref_ids[ref_ids %in% new_ids]
  if (!length(anchors)) {
    stop('The forms must have at least one common item.', call. = FALSE)
  }
  r <- reference[match(anchors, ref_ids), , drop = FALSE]
  n <- new[match(anchors, new_ids), , drop = FALSE]

  ref_first <- cbind(a1 = r$a, b1 = r$b, a2 = n$a, b2 = n$b)
  new_first <- cbind(a1 = n$a, b1 = n$b, a2 = r$a, b2 = r$b)
  rownames(ref_first) <- rownames(new_first) <- anchors
  fits <- lapply(list(ref_first, new_first), function(pars) {
    sirt::linking_2groups(
      pars = pars, method = 'SL', type = 'asymm', pow = 2,
      Theta = theta, wgt = weights,
      optimizer = 'nlminb',
      control_optimizer = list(iter.max = 1000, eval.max = 2000, rel.tol = 1e-10)
    )
  })

  ref_curve <- rowSums(stats::plogis(outer(theta, r$b, '-') *
                                      rep(r$a, each = length(theta))))
  best_loss <- Inf
  best_fit <- NULL
  A <- B <- NA_real_
  for (fit in fits) {
    p <- fit$par
    if (!is.numeric(p) || length(p) != 2L || any(!is.finite(p))) {
      stop('The linking fit did not return two finite linking parameters.', call. = FALSE)
    }
    candidates <- rbind(c(p[1], p[2]), c(p[2], p[1]))
    candidates <- rbind(candidates,
                        cbind(1 / candidates[, 1],
                              -candidates[, 2] / candidates[, 1]))
    for (i in seq_len(nrow(candidates))) {
      scale <- candidates[i, 1]
      shift <- candidates[i, 2]
      if (!is.finite(scale) || scale <= 0 || !is.finite(shift)) next
      a <- n$a / scale
      b <- scale * n$b + shift
      if (any(!is.finite(a)) || any(!is.finite(b))) next
      curve <- rowSums(stats::plogis(outer(theta, b, '-') *
                                      rep(a, each = length(theta))))
      loss <- sum(weights * (ref_curve - curve)^2)
      if (is.finite(loss) && loss < best_loss) {
        best_loss <- loss
        best_fit <- fit
        A <- unname(scale)
        B <- unname(shift)
      }
    }
  }
  if (is.null(best_fit)) {
    stop('The linking fit did not yield a usable positive scale constant.', call. = FALSE)
  }

  convergence <- best_fit$convergence
  if (is.null(convergence) && is.list(best_fit$opt)) {
    convergence <- best_fit$opt$convergence
  }
  if (is.null(convergence)) {
    warning('The linking fit did not report a convergence status; check the result.',
            call. = FALSE)
  } else if (length(convergence) != 1L || is.na(convergence) || convergence != 0) {
    warning('The linking optimization did not converge; check the result.', call. = FALSE)
  }

  transformed <- new[, c('item', 'a', 'b'), drop = FALSE]
  transformed$a <- new$a / A
  transformed$b <- A * new$b + B
  if (any(!is.finite(transformed$a)) || any(!is.finite(transformed$b))) {
    stop('The linking constants produced non-finite new-form parameters.', call. = FALSE)
  }
  list(A = A, B = B, anchors = anchors, reference = reference, new = transformed)
}
