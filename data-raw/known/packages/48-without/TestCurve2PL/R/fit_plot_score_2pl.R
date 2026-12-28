#' Fit, plot, and score a two-parameter logistic model
#'
#' Fits a unidimensional 2PL model by marginal maximum likelihood, plots item
#' characteristic curves, and computes maximum a posteriori person scores.
#'
#' @param responses Numeric matrix or data frame with people in rows and items
#'   in columns. Entries must be 0, 1, or NA.
#' @param theta_grid Strictly increasing finite numeric ability values at which
#'   to evaluate the curves.
#' @return Invisibly, a list containing item_parameters, person_scores, curves,
#'   and plot_limits. Standard errors use local posterior curvature. Entirely
#'   missing rows have missing scores and standard errors.
#' @details The model assumes locally independent responses, a standard normal
#'   ability distribution, and ignorable missingness. The first item's
#'   discrimination is oriented positively. Model fitting uses at most 1000
#'   iterations with relative tolerance 1e-6. Person scores are refined to a
#'   Newton-step tolerance of 1e-8, with at most 100 refinement iterations.
#' @examples
#' n <- 150
#' ability <- stats::rnorm(n)
#' slopes <- c(0.8, 1.1, 1.3, 0.9)
#' difficulties <- c(-1, -0.3, 0.4, 1)
#' probabilities <- sapply(seq_along(slopes), function(j) {
#'   stats::plogis(slopes[j] * (ability - difficulties[j]))
#' })
#' responses <- matrix(stats::runif(length(probabilities)) < probabilities,
#'                     nrow = n) * 1
#' result <- fit_plot_score_2pl(responses)
#' @export
fit_plot_score_2pl <- function(responses, theta_grid = seq(-4, 4, length.out = 101)) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (is.data.frame(responses) &&
      !all(vapply(responses, is.numeric, logical(1)))) {
    stop("Every response column must be numeric and contain only 0, 1, or NA.")
  }
  responses <- as.matrix(responses)
  if (!is.numeric(responses) || nrow(responses) == 0L || ncol(responses) < 3L) {
    stop("responses must be numeric, with at least one row and three item columns.")
  }
  if (any(!is.na(responses) & (!is.finite(responses) | !(responses %in% c(0, 1))))) {
    stop("Response entries must be 0, 1, or NA.")
  }
  if (!is.numeric(theta_grid) || length(theta_grid) < 2L ||
      any(!is.finite(theta_grid)) || any(diff(theta_grid) <= 0)) {
    stop("theta_grid must contain at least two strictly increasing finite numbers.")
  }
  valid_items <- vapply(seq_len(ncol(responses)), function(j) {
    observed <- responses[, j][!is.na(responses[, j])]
    length(unique(observed)) == 2L
  }, logical(1))
  if (any(!valid_items)) {
    stop("Every item must have observed responses in both categories 0 and 1; check column(s): ",
         paste(which(!valid_items), collapse = ", "), ".")
  }

  n_items <- ncol(responses)
  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- paste0("Item", seq_len(n_items))
  empty_names <- is.na(item_names) | !nzchar(item_names)
  item_names[empty_names] <- paste0("Item", which(empty_names))
  colnames(responses) <- paste0("Item", seq_len(n_items))
  observed_rows <- rowSums(!is.na(responses)) > 0L
  fitting_data <- responses[observed_rows, , drop = FALSE]

  fit <- psychotools::nplmodel(fitting_data, type = "2PL", vcov = FALSE,
                              maxit = 1000, reltol = 1e-6)
  if (is.null(fit$code)) stop("The fitted model did not provide a convergence code.")
  if (length(fit$code) != 1L || is.na(fit$code) || fit$code != 0) {
    warning("The 2PL model fitting did not report convergence; inspect the data and estimates.")
  }
  if (is.null(fit$coefficients)) {
    stop("The fitted model did not provide item coefficients.")
  }
  coefficients <- stats::coef(fit)
  if (!is.numeric(coefficients) || length(coefficients) != 2L * n_items) {
    stop("The fitted model did not provide the expected slopes and intercepts.")
  }
  discrimination <- unname(coefficients[2L * seq_len(n_items) - 1L])
  intercept <- unname(coefficients[2L * seq_len(n_items)])
  if (any(!is.finite(discrimination)) || any(!is.finite(intercept)) ||
      any(discrimination == 0)) {
    stop("The model returned non-finite coefficients or a zero discrimination; difficulty cannot be calculated.")
  }
  if (discrimination[1L] < 0) discrimination <- -discrimination
  difficulty <- -intercept / discrimination
  if (any(!is.finite(difficulty))) stop("The fitted item difficulties are not finite.")

  irf <- function(theta, ii, a, b) {
    p <- stats::plogis(a[ii] * (theta - b[ii]))
    cbind(1 - p, p)
  }
  initial <- sirt::IRT.mle(as.data.frame(fitting_data), irffct = irf,
                           arg.list = list(a = discrimination, b = difficulty),
                           type = "MAP", mu = 0, sigma = 1, maxiter = 200,
                           convP = 1e-8, maxval = 100, progress = FALSE)
  if (is.null(initial$est) || is.null(initial$se) ||
      length(initial$est) != nrow(fitting_data) ||
      length(initial$se) != nrow(fitting_data) ||
      any(!is.finite(initial$est))) {
    stop("Person estimation did not return finite initial scores and the expected score fields.")
  }
  refined <- lapply(seq_len(nrow(fitting_data)), function(i) {
    refine_2pl_score(fitting_data[i, ], discrimination, difficulty, initial$est[i])
  })
  if (any(!vapply(refined, function(x) x$converged, logical(1)))) {
    warning("At least one person score did not converge within 100 refinement iterations.")
  }
  theta <- se <- rep(NA_real_, nrow(responses))
  theta[observed_rows] <- vapply(refined, function(x) x$theta, numeric(1))
  se[observed_rows] <- vapply(refined, function(x) x$se, numeric(1))

  probabilities <- vapply(seq_along(discrimination), function(j) {
    stats::plogis(discrimination[j] * (theta_grid - difficulty[j]))
  }, numeric(length(theta_grid)))
  limits <- list(xlim = range(theta_grid), ylim = c(0, 1))
  graphics::matplot(theta_grid, probabilities, type = "l", lty = 1,
                    col = seq_along(discrimination), xlim = limits$xlim,
                    ylim = limits$ylim, xlab = "Ability", ylab = "Probability")
  result <- list(
    item_parameters = data.frame(item = item_names, discrimination = discrimination,
                                 difficulty = difficulty, row.names = NULL),
    person_scores = data.frame(row = seq_len(nrow(responses)), theta = theta, se = se),
    curves = data.frame(item = rep(item_names, each = length(theta_grid)),
                        theta = rep(theta_grid, times = length(item_names)),
                        probability = as.vector(probabilities)),
    plot_limits = limits
  )
  invisible(result)
}

#' @noRd
refine_2pl_score <- function(response, discrimination, difficulty, theta) {
  observed <- !is.na(response)
  y <- response[observed]
  a <- discrimination[observed]
  b <- difficulty[observed]
  converged <- FALSE
  for (iteration in seq_len(100L)) {
    p <- stats::plogis(a * (theta - b))
    information <- 1 + sum(a^2 * p * (1 - p))
    step <- (sum(a * (y - p)) - theta) / information
    if (!is.finite(step) || !is.finite(information)) {
      stop("Person score refinement encountered non-finite information; check the fitted item parameters.")
    }
    if (abs(step) <= 1e-8) {
      converged <- TRUE
      break
    }
    theta <- theta + max(-3, min(3, step))
  }
  p <- stats::plogis(a * (theta - b))
  information <- 1 + sum(a^2 * p * (1 - p))
  list(theta = theta, se = 1 / sqrt(information), converged = converged)
}
