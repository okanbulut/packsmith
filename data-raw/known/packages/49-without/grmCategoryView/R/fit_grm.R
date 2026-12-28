#' Fit a graded response model
#'
#' Fits Samejima's unidimensional logistic graded response model, removing
#' unobserved categories from estimation.
#'
#' @param responses A numeric data frame or matrix, with people in rows and
#'   named items in columns.
#' @param levels Optional named list giving the allowed numeric values for
#'   every item, in increasing order.
#' @return A list containing item discriminations, thresholds between
#'   consecutive observed categories, and category counts. Unobserved
#'   categories are not separately estimable.
#' @details The model assumes a standard normal trait, local independence,
#'   and missing responses at random. All-missing people are removed. If the
#'   initial fit does not have positive discriminations and ordered thresholds,
#'   the marginal likelihood is optimized under those constraints. Optimization
#'   is limited to 300 iterations; the constrained optimizer uses a projected
#'   gradient tolerance of 1e-6.
#' @examples
#' trait <- stats::rnorm(200)
#' responses <- data.frame(
#'   q1 = findInterval(trait + stats::rlogis(200), c(-1, 0, 1)) + 1,
#'   q2 = findInterval(trait + stats::rlogis(200), c(-1, 0, 1)) + 1,
#'   q3 = findInterval(trait + stats::rlogis(200), c(-1, 0, 1)) + 1
#' )
#' fit <- fit_grm(responses)
#' @export
fit_grm <- function(responses, levels = NULL) {
  if (!is.data.frame(responses) && !is.matrix(responses)) {
    stop("responses must be a numeric data frame or matrix.")
  }
  if (nrow(responses) == 0L || ncol(responses) == 0L) {
    stop("responses must contain people and items.")
  }
  item_names <- colnames(responses)
  if (is.null(item_names) || anyNA(item_names) ||
      any(!nzchar(item_names)) || anyDuplicated(item_names)) {
    stop("Give every item a unique, nonempty column name.")
  }
  if (!all(vapply(seq_len(ncol(responses)), function(i) {
    is.numeric(responses[, i]) && is.null(dim(responses[, i]))
  }, logical(1)))) {
    stop("Every response column must be numeric.")
  }
  x <- as.matrix(responses)
  if (any(!is.finite(x) & !is.na(x))) {
    stop("Responses must be finite numbers or NA.")
  }
  if (!is.null(levels)) {
    if (!is.list(levels) || is.null(names(levels)) ||
        anyNA(names(levels)) || any(!nzchar(names(levels))) ||
        anyDuplicated(names(levels)) ||
        !setequal(names(levels), item_names)) {
      stop("levels must be a uniquely named list with one entry per item.")
    }
    levels <- levels[item_names]
  }

  category_rows <- vector("list", length(item_names))
  observed_values <- vector("list", length(item_names))
  encoded <- matrix(NA_integer_, nrow(x), ncol(x))
  for (j in seq_along(item_names)) {
    values <- x[, j]
    allowed <- if (is.null(levels)) {
      sort(unique(values[!is.na(values)]))
    } else {
      levels[[j]]
    }
    if (!is.numeric(allowed) || !is.null(dim(allowed)) ||
        anyNA(allowed) || any(!is.finite(allowed)) ||
        anyDuplicated(allowed) || is.unsorted(allowed, strictly = TRUE)) {
      stop("Allowed values for item '", item_names[j],
           "' must be distinct finite numbers in increasing order.")
    }
    if (any(!is.na(values) & !(values %in% allowed))) {
      stop("Item '", item_names[j], "' contains responses outside its levels.")
    }
    counts <- tabulate(match(values, allowed), nbins = length(allowed))
    observed <- allowed[counts > 0L]
    if (length(observed) < 2L) {
      stop("Item '", item_names[j], "' must have at least two observed categories.")
    }
    observed_values[[j]] <- observed
    encoded[, j] <- match(values, observed)
    category_rows[[j]] <- data.frame(
      item = item_names[j], category = allowed, count = counts,
      observed = counts > 0L, stringsAsFactors = FALSE
    )
  }

  encoded <- encoded[rowSums(!is.na(encoded)) > 0L, , drop = FALSE]
  internal_names <- paste0("item", seq_along(item_names))
  colnames(encoded) <- internal_names
  model <- ltm::grm(as.data.frame(encoded), constrained = FALSE,
                    IRT.param = TRUE, na.action = NULL,
                    control = list(iter.qN = 300, digits.abbrv = 20))
  if (is.null(model$convergence)) {
    stop("The fitted model does not report its convergence status.")
  }
  if (model$convergence != 0L) {
    warning("The initial graded response model did not converge.")
  }
  if (is.null(model$coefficients)) {
    stop("The fitted model does not contain item coefficients.")
  }
  coefficients <- stats::coef(model)
  parameters <- vector("list", length(item_names))
  valid <- logical(length(item_names))

  for (j in seq_along(item_names)) {
    pars <- grm_item_coefficients(coefficients, internal_names[j])
    raw <- grm_item_coefficients(model$coefficients, internal_names[j])
    n_thresholds <- length(observed_values[[j]]) - 1L
    if (length(pars) != n_thresholds + 1L ||
        length(raw) != n_thresholds + 1L ||
        any(!is.finite(pars)) || any(!is.finite(raw))) {
      stop("Cannot find the expected coefficients for item '", item_names[j], "'.")
    }
    a <- unname(pars[n_thresholds + 1L])
    b <- unname(pars[seq_len(n_thresholds)])
    if (a != 0 && isTRUE(all.equal(as.numeric(pars), as.numeric(raw),
                                    tolerance = 1e-10))) {
      b <- b / a
      if (is.unsorted(b, strictly = TRUE) &&
          !is.unsorted(-b, strictly = TRUE)) {
        b <- -b
      }
    }
    parameters[[j]] <- list(discrimination = a, thresholds = b)
    valid[j] <- is.finite(a) && a > 0 && all(is.finite(b)) &&
      !is.unsorted(b, strictly = TRUE)
  }

  if (!all(valid)) {
    if (is.null(model$GH) || is.null(model$GH$Z) || is.null(model$GH$GHw)) {
      stop("The fitted model does not contain its quadrature points and weights.")
    }
    parameters <- grm_positive_fit(encoded, observed_values, parameters,
                                   model$GH$Z, model$GH$GHw)
  }

  discrimination <- vapply(parameters, function(p) p$discrimination, numeric(1))
  threshold_rows <- vector("list", length(item_names))
  for (j in seq_along(item_names)) {
    observed <- observed_values[[j]]
    threshold_rows[[j]] <- data.frame(
      item = item_names[j], lower_category = observed[-length(observed)],
      upper_category = observed[-1L], threshold = parameters[[j]]$thresholds,
      stringsAsFactors = FALSE
    )
  }
  items <- data.frame(item = item_names, discrimination = discrimination,
                      stringsAsFactors = FALSE)
  thresholds <- do.call(rbind, threshold_rows)
  categories <- do.call(rbind, category_rows)
  rownames(thresholds) <- NULL
  rownames(categories) <- NULL
  list(items = items, thresholds = thresholds, categories = categories)
}

#' @noRd
grm_item_coefficients <- function(coefficients, item) {
  if (is.list(coefficients) && !is.data.frame(coefficients)) {
    if (is.null(names(coefficients)) || !(item %in% names(coefficients))) {
      stop("Cannot find coefficients for fitted item '", item, "'.")
    }
    value <- coefficients[[item]]
    if (is.matrix(value) || is.data.frame(value)) {
      if (nrow(value) == 1L) {
        value <- unlist(value[1L, , drop = TRUE], use.names = TRUE)
      } else if (ncol(value) == 1L) {
        value <- unlist(value[, 1L, drop = TRUE], use.names = TRUE)
      } else {
        stop("Unexpected coefficient layout for fitted item '", item, "'.")
      }
    }
  } else if (is.matrix(coefficients) || is.data.frame(coefficients)) {
    if (is.null(rownames(coefficients)) || !(item %in% rownames(coefficients))) {
      stop("Cannot find coefficients for fitted item '", item, "'.")
    }
    value <- unlist(coefficients[item, , drop = TRUE], use.names = TRUE)
  } else {
    stop("The fitted model returned an unrecognized coefficient layout.")
  }
  if (!is.numeric(value)) {
    stop("The fitted coefficients for item '", item, "' are not numeric.")
  }
  value
}

#' @noRd
grm_positive_fit <- function(x, observed_values, initial, nodes, weights) {
  nodes <- as.numeric(nodes)
  weights <- as.numeric(weights)
  if (!length(nodes) || length(nodes) != length(weights) ||
      any(!is.finite(nodes)) || any(!is.finite(weights)) ||
      any(weights < 0) || sum(weights) <= 0) {
    stop("The fitted model has invalid quadrature points or weights.")
  }
  weights <- weights / sum(weights)
  log_weights <- log(weights)
  sizes <- vapply(observed_values, length, integer(1))
  starts <- vector("list", length(sizes))
  lower <- vector("list", length(sizes))
  upper <- vector("list", length(sizes))

  for (j in seq_along(sizes)) {
    a <- initial[[j]]$discrimination
    b <- initial[[j]]$thresholds
    if (is.finite(a) && a > 0 && all(is.finite(b)) &&
        !is.unsorted(b, strictly = TRUE)) {
      tau <- a * b
    } else {
      a <- 0.6
      counts <- tabulate(x[, j], nbins = sizes[j])
      tau <- stats::qlogis(cumsum(counts)[-sizes[j]] / sum(counts))
    }
    gaps <- diff(tau)
    starts[[j]] <- c(log(a), tau[1L], log(gaps))
    lower[[j]] <- c(-16, -25, rep(-16, length(gaps)))
    upper[[j]] <- c(8, 25, rep(8, length(gaps)))
    starts[[j]] <- pmax(lower[[j]], pmin(upper[[j]], starts[[j]]))
  }
  offsets <- c(0L, cumsum(sizes))
  unpack <- function(par) {
    lapply(seq_along(sizes), function(j) {
      p <- par[(offsets[j] + 1L):offsets[j + 1L]]
      tau <- p[2L]
      if (sizes[j] > 2L) {
        tau <- c(tau, tau + cumsum(exp(p[3L:sizes[j]])))
      }
      list(discrimination = exp(p[1L]), intercepts = tau)
    })
  }
  objective <- function(par) {
    params <- unpack(par)
    log_likelihood <- matrix(rep(log_weights, each = nrow(x)),
                             nrow = nrow(x), ncol = length(nodes))
    for (j in seq_along(sizes)) {
      present <- which(!is.na(x[, j]))
      if (!length(present)) next
      a <- params[[j]]$discrimination
      tau <- params[[j]]$intercepts
      cumulative <- stats::plogis(outer(a * nodes, tau, "-"))
      prob <- matrix(0, nrow = length(nodes), ncol = sizes[j])
      prob[, 1L] <- stats::plogis(tau[1L] - a * nodes)
      if (sizes[j] > 2L) {
        for (k in 2L:(sizes[j] - 1L)) {
          prob[, k] <- cumulative[, k - 1L] - cumulative[, k]
        }
      }
      prob[, sizes[j]] <- cumulative[, sizes[j] - 1L]
      prob <- pmax(prob, .Machine$double.xmin)
      log_likelihood[present, ] <- log_likelihood[present, , drop = FALSE] +
        t(log(prob[, x[present, j], drop = FALSE]))
    }
    maxima <- apply(log_likelihood, 1L, max)
    -sum(maxima + log(rowSums(exp(log_likelihood - maxima))))
  }
  result <- stats::optim(unlist(starts, use.names = FALSE), objective,
                         method = "L-BFGS-B",
                         lower = unlist(lower, use.names = FALSE),
                         upper = unlist(upper, use.names = FALSE),
                         control = list(maxit = 300, factr = 1e7, pgtol = 1e-6))
  if (result$convergence != 0L) {
    warning("The positive-discrimination optimization did not converge.")
  }
  fitted <- unpack(result$par)
  lapply(fitted, function(p) {
    list(discrimination = p$discrimination,
         thresholds = p$intercepts / p$discrimination)
  })
}
