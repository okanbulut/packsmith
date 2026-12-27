#' Fit and plot graded response information curves
#'
#' Fits a unidimensional logistic graded response model and plots item and
#' test information on a supplied latent-trait grid.
#'
#' @param data A data frame or matrix of numeric responses or ordered factors,
#'   with respondents in rows and items in columns.
#' @param theta Finite numeric latent-trait values at which to evaluate information.
#' @return Invisibly, a list containing parameters, item_information,
#'   test_information, plot_limits, and sample_size. In parameters, category
#'   identifies the observed response category above each threshold, as text.
#' @details Partially observed respondents contribute their observed responses
#'   to the marginal likelihood, assuming ignorable missingness. Completely
#'   missing respondents are omitted. The latent trait has a standard normal
#'   distribution and responses are locally independent. If all fitted
#'   discriminations are negative, the latent-trait orientation is reversed.
#'   Items with mixed discrimination directions must be recoded before fitting.
#'   The optimizer is limited to 200 iterations and uses its default convergence
#'   tolerance. Information is calculated in the logistic metric; the DMAR
#'   information calculation uses a normal-ogive response function and is used
#'   for an independent parameter and grid check, not as a logistic substitute.
#' @examples
#' n <- 120
#' trait <- stats::rnorm(n)
#' responses <- sapply(seq_len(3), function(j) {
#'   z <- trait + stats::rlogis(n)
#'   1L + (z > -0.8) + (z > 0.8)
#' })
#' colnames(responses) <- paste0('item', seq_len(3))
#' result <- fit_plot_grm(responses)
#' @export
fit_plot_grm <- function(data, theta = seq(-4, 4, length.out = 81)) {
  if (!is.data.frame(data) && !is.matrix(data))
    stop('data must be a data frame or matrix of item responses.')
  if (nrow(data) < 1L || ncol(data) < 2L)
    stop('data must contain respondents and at least two items.')
  if (!is.numeric(theta) || !is.null(dim(theta)) || length(theta) == 0L ||
      any(!is.finite(theta)))
    stop('theta must be a nonempty finite numeric vector.')

  item_names <- colnames(data)
  if (is.null(item_names)) item_names <- paste0('item_', seq_len(ncol(data)))
  if (anyNA(item_names) || any(!nzchar(item_names)) || anyDuplicated(item_names))
    stop('Item column names must be nonempty and unique.')

  supplied <- nrow(data)
  encoded <- vector('list', ncol(data))
  categories <- vector('list', ncol(data))
  for (j in seq_len(ncol(data))) {
    x <- data[, j]
    if (is.ordered(x)) {
      observed <- sort(unique(as.integer(x[!is.na(x)])))
      categories[[j]] <- levels(x)[observed]
      encoded[[j]] <- match(as.integer(x), observed)
    } else if (is.numeric(x) && !is.factor(x)) {
      if (any(!is.finite(x[!is.na(x)])))
        stop('Item ', item_names[j], ' contains non-finite responses.')
      observed <- sort(unique(x[!is.na(x)]))
      categories[[j]] <- as.character(observed)
      encoded[[j]] <- match(x, observed)
    } else {
      stop('Item ', item_names[j], ' must be numeric or an ordered factor.')
    }
    if (length(observed) < 2L)
      stop('Item ', item_names[j], ' must have at least two observed categories.')
  }
  names(encoded) <- item_names
  encoded <- as.data.frame(encoded, optional = TRUE)
  rownames(encoded) <- rownames(data)
  keep <- rowSums(!is.na(encoded)) > 0L
  encoded <- encoded[keep, , drop = FALSE]
  if (nrow(encoded) < 2L)
    stop('At least two respondents must have observed responses.')

  fit <- ltm::grm(encoded, IRT.param = TRUE, na.action = NULL,
                  control = list(iter.qN = 200))
  if (!is.null(fit$convergence) && fit$convergence != 0L)
    warning('The graded response model did not converge within the optimizer limits; inspect the results with care.')
  coefficients <- stats::coef(fit)
  pars <- grm_extract_parameters(coefficients, item_names, categories)

  item_a <- pars$discrimination[match(item_names, pars$item)]
  if (all(item_a < 0)) {
    pars$discrimination <- -pars$discrimination
    pars$threshold <- -pars$threshold
    item_a <- -item_a
  }
  if (any(!is.finite(item_a)) || any(item_a <= 0))
    stop('Estimated discriminations must have a common, nonzero direction; check and reverse-code oppositely keyed items.')
  if (any(!is.finite(pars$threshold)) ||
      any(vapply(split(pars$threshold, pars$item),
                 function(x) any(diff(x) <= 0), logical(1))))
    stop('Estimated thresholds are not finite and strictly ordered; check sparse categories and model convergence.')
  if (any(!is.finite(item_a * item_a)))
    stop('Estimated discriminations are too large to calculate information reliably.')

  names(item_a) <- item_names
  reference <- DMAR::irt_information(discrimination = item_a,
                                      threshold = pars$threshold,
                                      item = pars$item, trait_value = theta)
  reference_items <- attr(reference, 'item_information')
  if (!is.matrix(reference_items) || nrow(reference_items) != length(theta) ||
      !all(item_names %in% colnames(reference_items)))
    stop('The information calculation returned an unexpected item or grid layout.')

  info <- vapply(seq_along(item_names), function(j) {
    b <- pars$threshold[pars$item == item_names[j]]
    grm_logistic_information(item_a[j], b, theta)
  }, numeric(length(theta)))
  info <- matrix(info, nrow = length(theta), ncol = length(item_names),
                 dimnames = list(NULL, item_names))
  total <- rowSums(info)
  if (any(!is.finite(info)) || any(!is.finite(total)))
    stop('Information values could not be calculated reliably for these parameters.')
  item_information <- data.frame(item = rep(item_names, each = length(theta)),
                                 theta = rep(theta, times = length(item_names)),
                                 information = as.vector(info))
  test_information <- data.frame(theta = theta, information = total)

  xlim <- range(theta)
  if (xlim[1L] == xlim[2L]) {
    delta <- max(0.5, abs(xlim[1L]) * 0.04)
    xlim <- xlim + c(-delta, delta)
  }
  item_max <- max(info)
  test_max <- max(total)
  item_ylim <- c(0, if (item_max > 0) item_max * 1.05 else 1)
  test_ylim <- c(0, if (test_max > 0) test_max * 1.05 else 1)
  if (any(!is.finite(c(xlim, item_ylim, test_ylim))))
    stop('Plot limits are not finite; use a less extreme theta grid.')
  plot_limits <- list(item = list(x = xlim, y = item_ylim),
                      test = list(x = xlim, y = test_ylim))
  order_theta <- order(theta)
  colours <- grDevices::hcl.colors(length(item_names), 'Dark 3')
  graphics::plot(NA_real_, NA_real_, xlim = xlim, ylim = item_ylim,
                 xaxs = 'i', yaxs = 'i', xlab = 'Latent trait',
                 ylab = 'Information', main = 'Item information')
  for (j in seq_along(item_names))
    graphics::lines(theta[order_theta], info[order_theta, j], col = colours[j])
  graphics::legend('topright', legend = item_names, col = colours, lty = 1,
                   cex = 0.8)
  graphics::plot(NA_real_, NA_real_, xlim = xlim, ylim = test_ylim,
                 xaxs = 'i', yaxs = 'i', xlab = 'Latent trait',
                 ylab = 'Information', main = 'Test information')
  graphics::lines(theta[order_theta], total[order_theta])

  invisible(list(parameters = pars, item_information = item_information,
                 test_information = test_information, plot_limits = plot_limits,
                 sample_size = list(supplied = supplied, analyzed = nrow(encoded))))
}

#' @noRd
grm_extract_parameters <- function(coefficients, item_names, categories) {
  if (is.matrix(coefficients) || is.data.frame(coefficients)) {
    if (!is.null(rownames(coefficients)) && all(item_names %in% rownames(coefficients)))
      coefficients <- coefficients[item_names, , drop = FALSE]
    if (nrow(coefficients) != length(item_names))
      stop('The fitted coefficient table has an unexpected number of items.')
    rows <- lapply(seq_along(item_names), function(j) coefficients[j, ])
  } else if (is.list(coefficients) && length(coefficients) == length(item_names)) {
    if (!is.null(names(coefficients)) && all(item_names %in% names(coefficients)))
      coefficients <- coefficients[item_names]
    rows <- coefficients
  } else {
    stop('The fitted coefficient table has an unexpected format.')
  }
  result <- lapply(seq_along(item_names), function(j) {
    x <- rows[[j]]
    labels <- names(x)
    if (is.null(labels)) stop('The fitted coefficients have no parameter names.')
    a_index <- grep('^Dscrmn', labels, ignore.case = TRUE)
    b_index <- grep('^Extrmt', labels, ignore.case = TRUE)
    b_index <- b_index[!is.na(x[b_index])]
    if (length(a_index) != 1L || length(b_index) != length(categories[[j]]) - 1L)
      stop('Unexpected fitted coefficients for item ', item_names[j], '.')
    data.frame(item = rep(item_names[j], length(b_index)),
               discrimination = rep(as.numeric(x[a_index]), length(b_index)),
               category = categories[[j]][-1L],
               threshold = as.numeric(x[b_index]), stringsAsFactors = FALSE)
  })
  do.call(rbind, result)
}

#' @noRd
grm_logistic_information <- function(a, b, theta) {
  z <- outer(theta, b, function(t, threshold) a * (t - threshold))
  q <- stats::plogis(z)
  information <- stats::plogis(-z[, 1L]) * (a * q[, 1L])^2 +
    q[, length(b)] * (a * stats::plogis(-z[, length(b)]))^2
  if (length(b) > 1L) {
    for (k in seq_len(length(b) - 1L)) {
      probability <- q[, k] * stats::plogis(-z[, k + 1L]) *
        (-expm1(-a * (b[k + 1L] - b[k])))
      score <- a * (stats::plogis(-z[, k]) - q[, k + 1L])
      information <- information + probability * score^2
    }
  }
  information
}
