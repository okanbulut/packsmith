#' Fit an Explanatory Polytomous IRT Model
#'
#' Fits an explanatory item response model using the mixed-effects
#' Metropolis-Hastings Robbins-Monro method in mirt.
#'
#' @param responses Numeric matrix or data frame with persons in rows and items
#'   in columns. Observed responses must be nonnegative integers; missing
#'   responses are coded as NA.
#' @param person_covariates Data frame of person covariates aligned with the
#'   response rows, or NULL.
#' @param item_covariates Data frame of item covariates aligned with the
#'   response columns, or NULL.
#' @param model Latent trait model specification accepted by mirt.
#' @param itemtype Item response model name, or one name per item. The default
#'   is the graded response model.
#' @param fixed Right-sided formula for fixed effects on item responses.
#' @param random Random-effect formula or list of formulas for item responses,
#'   or NULL.
#' @param latent_regression Right-sided formula for person covariate effects on
#'   latent traits.
#' @param latent_random Random-effect formula or list of formulas for latent
#'   traits, or NULL.
#' @return A list with coefficients, containing the parameter estimates returned
#'   by mirt, and fit, a one-row data frame with numeric columns log_likelihood,
#'   AIC and BIC.
#' @details Missing responses contribute through the observed-response
#'   likelihood under an ignorable-missingness assumption. Persons with no
#'   observed responses are removed with a warning. Covariates must not be
#'   missing, including in rows belonging to removed persons. The default
#'   graded model assumes ordered categories, conditional independence, and a
#'   normally distributed latent trait. Identification constraints are imposed
#'   by mirt; covariate effects must also be identifiable under the chosen
#'   specification. Estimation uses a tolerance of 0.001 and at most 500 cycles.
#'   The likelihood and information criteria may be stochastic approximations.
#' @examples
#' n <- 40
#' theta <- stats::rnorm(n)
#' responses <- sapply(seq_len(3), function(j) {
#'   z <- theta + stats::rnorm(n)
#'   as.integer(z > -0.5) + as.integer(z > 0.5)
#' })
#' colnames(responses) <- paste0("item", seq_len(ncol(responses)))
#' \dontrun{
#' result <- fit_explanatory_irt(responses)
#' result$fit
#' }
#' @export
fit_explanatory_irt <- function(responses, person_covariates = NULL,
                                item_covariates = NULL, model = 1,
                                itemtype = "graded", fixed = ~1,
                                random = NULL, latent_regression = ~1,
                                latent_random = NULL) {
  if (is.data.frame(responses)) {
    if (!all(vapply(responses, is.numeric, logical(1)))) {
      stop("Every response column must be numeric.", call. = FALSE)
    }
    responses <- as.matrix(responses)
  }
  if (!is.matrix(responses) || !is.numeric(responses)) {
    stop("responses must be a numeric matrix or data frame.", call. = FALSE)
  }
  if (nrow(responses) == 0L || ncol(responses) == 0L) {
    stop("responses must contain at least one person and one item.", call. = FALSE)
  }
  observed <- !is.na(responses)
  if (any(!is.finite(responses[observed])) ||
      any(responses[observed] < 0) ||
      any(responses[observed] != floor(responses[observed]))) {
    stop("Observed responses must be finite nonnegative integers.", call. = FALSE)
  }
  if (!is.null(person_covariates)) {
    if (!is.data.frame(person_covariates) ||
        nrow(person_covariates) != nrow(responses)) {
      stop("person_covariates must be a data frame with one row per person.",
           call. = FALSE)
    }
    if (anyNA(person_covariates)) {
      stop("person_covariates must not contain missing values.", call. = FALSE)
    }
  }
  if (!is.null(item_covariates)) {
    if (!is.data.frame(item_covariates) ||
        nrow(item_covariates) != ncol(responses)) {
      stop("item_covariates must be a data frame with one row per item.",
           call. = FALSE)
    }
    if (anyNA(item_covariates)) {
      stop("item_covariates must not contain missing values.", call. = FALSE)
    }
  }
  if (!is.character(itemtype) || anyNA(itemtype) ||
      !(length(itemtype) %in% c(1L, ncol(responses))) ||
      any(!nzchar(itemtype))) {
    stop("itemtype must contain one model name or one name per item.",
         call. = FALSE)
  }
  if (!inherits(fixed, "formula") || length(fixed) != 2L) {
    stop("fixed must be a right-sided formula.", call. = FALSE)
  }
  if (!inherits(latent_regression, "formula") ||
      length(latent_regression) != 2L) {
    stop("latent_regression must be a right-sided formula.", call. = FALSE)
  }
  valid_random <- function(x) {
    is.null(x) || (inherits(x, "formula") && length(x) == 2L) ||
      (is.list(x) && all(vapply(x, function(y) {
        inherits(y, "formula") && length(y) == 2L
      }, logical(1))))
  }
  if (!valid_random(random) || !valid_random(latent_random)) {
    stop("Random effects must be right-sided formulas or lists of formulas.",
         call. = FALSE)
  }

  keep <- rowSums(observed) > 0L
  if (any(!keep)) {
    warning(sum(!keep), " person(s) with all responses missing were removed.",
            call. = FALSE)
    responses <- responses[keep, , drop = FALSE]
    if (!is.null(person_covariates)) {
      person_covariates <- person_covariates[keep, , drop = FALSE]
    }
  }
  if (nrow(responses) == 0L) {
    stop("No persons with observed responses remain.", call. = FALSE)
  }
  categories <- apply(responses, 2L, function(x) length(unique(x[!is.na(x)])))
  if (any(categories < 2L)) {
    stop("Each item must have at least two observed response categories.",
         call. = FALSE)
  }

  fitted <- mirt::mixedmirt(
    data = responses, covdata = person_covariates, model = model,
    fixed = fixed, random = random, itemtype = itemtype,
    lr.fixed = latent_regression, lr.random = latent_random,
    itemdesign = item_covariates, TOL = 0.001, verbose = FALSE,
    technical = list(NCYCLES = 500L, SEtol = 1e-4)
  )
  if (!"OptimInfo" %in% methods::slotNames(fitted)) {
    stop("The fitted mirt object has no OptimInfo slot to check convergence.",
         call. = FALSE)
  }
  optim_info <- methods::slot(fitted, "OptimInfo")
  if (is.null(optim_info$converged)) {
    stop("The fitted mirt object has no convergence status in OptimInfo.",
         call. = FALSE)
  }
  if (!isTRUE(optim_info$converged)) {
    warning("The model did not converge within 500 cycles at tolerance 0.001.",
            call. = FALSE)
  }

  coef.MixedClass <- function(object, ...) {
    generic <- methods::getGeneric("coef", mustFind = TRUE,
                                   where = asNamespace("mirt"))
    method <- methods::selectMethod("coef", "MixedClass", fdef = generic)
    method(object, ...)
  }
  coefficients <- stats::coef(fitted)
  if (!is.list(coefficients)) {
    stop("mirt did not return the expected list of parameter estimates.",
         call. = FALSE)
  }

  logLik.MixedClass <- function(object, ...) {
    generic <- methods::getGeneric("logLik", mustFind = TRUE,
                                   where = asNamespace("mirt"))
    method <- methods::selectMethod("logLik", "MixedClass", fdef = generic)
    method(object, ...)
  }
  criterion <- function(object, name) {
    if (!"Fit" %in% methods::slotNames(object)) {
      stop("The fitted mirt object has no Fit slot.", call. = FALSE)
    }
    fit_info <- methods::slot(object, "Fit")
    value <- fit_info[[name]]
    if (is.null(value)) {
      stop("The fitted mirt object has no ", name, " value in its Fit slot.",
           call. = FALSE)
    }
    value
  }
  AIC.MixedClass <- function(object, ..., k = 2) {
    if (!identical(as.numeric(k), 2)) {
      stop("Only the standard AIC penalty is available.", call. = FALSE)
    }
    criterion(object, "AIC")
  }
  BIC.MixedClass <- function(object, ...) {
    criterion(object, "BIC")
  }
  fit <- data.frame(
    log_likelihood = as.numeric(stats::logLik(fitted)),
    AIC = as.numeric(stats::AIC(fitted)),
    BIC = as.numeric(stats::BIC(fitted))
  )
  if (nrow(fit) != 1L || any(!is.finite(as.matrix(fit)))) {
    stop("The fitted model did not provide finite likelihood and fit criteria.",
         call. = FALSE)
  }
  list(coefficients = coefficients, fit = fit)
}
