#' Compare Logistic IRT Models
#'
#' Fit unidimensional 1PL, 2PL, and 3PL models by marginal maximum
#' likelihood and select a model using an information criterion.
#'
#' @param responses A numeric or logical matrix or data frame with respondents
#'   in rows and items in columns, coded 0, 1, or NA.
#' @param criterion Either "BIC" or "AIC"; defaults to "BIC".
#' @return A list containing comparison and tests data frames, the name of the
#'   best_model, and an item_parameters data frame. The tests data frame has a
#'   boundary attribute identifying the test with a boundary null hypothesis.
#' @details Models assume locally independent binary responses and a normally
#'   distributed latent trait. Complete-case analysis also requires suitable
#'   assumptions about missingness. Likelihood-ratio p-values are nominal
#'   chi-square approximations; the 2PL versus 3PL approximation is flagged
#'   because guessing parameters are on the boundary under the null. Exact
#'   information-criterion ties select the simpler model. Estimation uses a
#'   relative tolerance of 1e-5 and at most 500 iterations.
#' @examples
#' x <- matrix(stats::rbinom(900, 1, 0.5), ncol = 6)
#' tryCatch(compare_pl_models(x), error = function(e) message(conditionMessage(e)))
#' @export
compare_pl_models <- function(responses, criterion = "BIC") {
  if (!is.character(criterion) || length(criterion) != 1L ||
      is.na(criterion) || !criterion %in% c("BIC", "AIC")) {
    stop("criterion must be either 'BIC' or 'AIC'.", call. = FALSE)
  }
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame.", call. = FALSE)
  }
  if (is.data.frame(responses)) {
    valid_columns <- vapply(responses, function(x) {
      is.atomic(x) && is.null(dim(x)) &&
        typeof(x) %in% c("integer", "double", "logical")
    }, logical(1))
    if (!all(valid_columns)) {
      stop("All response columns must be numeric or logical, not factors or text.",
           call. = FALSE)
    }
  } else if (!typeof(responses) %in% c("integer", "double", "logical")) {
    stop("responses must contain numeric or logical values.", call. = FALSE)
  }
  x <- as.matrix(responses)
  if (ncol(x) < 4L) {
    stop("Supply at least four binary items.", call. = FALSE)
  }
  if (any(!is.na(x) & !(x %in% c(0, 1)))) {
    stop("Responses must be coded 0, 1, or NA.", call. = FALSE)
  }
  if (is.null(colnames(x))) {
    colnames(x) <- paste0("item", seq_len(ncol(x)))
  } else if (anyNA(colnames(x)) || any(!nzchar(colnames(x))) ||
             anyDuplicated(colnames(x))) {
    stop("Item names must be nonempty and unique.", call. = FALSE)
  }
  complete <- stats::complete.cases(x)
  removed <- sum(!complete)
  message(removed, " respondent(s) removed due to missing responses.")
  x <- x[complete, , drop = FALSE]
  if (nrow(x) < 30L || nrow(x) <= 3L * ncol(x)) {
    stop("Too few complete respondents: supply at least 30 and more than three per item.",
         call. = FALSE)
  }
  if (any(colSums(x) == 0 | colSums(x) == nrow(x))) {
    stop("Each item must have both 0 and 1 responses among complete cases.",
         call. = FALSE)
  }
  storage.mode(x) <- "double"

  models <- c("1PL", "2PL", "3PL")
  fits <- lapply(models, function(model) {
    fit <- tryCatch(
      psychotools::nplmodel(x, type = model, vcov = FALSE,
                            maxit = 500, reltol = 1e-5),
      error = function(e) {
        stop(model, " fit failed: ", conditionMessage(e), call. = FALSE)
      }
    )
    if (length(fit$code) != 1L || is.na(fit$code) || fit$code != 0) {
      warning(model, " fit did not converge within the fitting controls.",
              call. = FALSE)
      stop("Cannot compare models when a fit has not converged.", call. = FALSE)
    }
    if (length(fit$items) != ncol(x) || !all(fit$items)) {
      stop(model, " fit did not retain every item.", call. = FALSE)
    }
    coefficients <- stats::coef(fit)
    if (!length(coefficients) || any(!is.finite(coefficients))) {
      stop(model, " fit returned invalid coefficients.", call. = FALSE)
    }
    fit
  })
  names(fits) <- models

  log_likelihood <- vapply(fits, function(fit) {
    as.numeric(stats::logLik(fit))
  }, numeric(1))
  degrees <- vapply(fits, function(fit) {
    as.numeric(attr(stats::logLik(fit), "df"))
  }, numeric(1))
  aic <- vapply(fits, stats::AIC, numeric(1))
  bic <- vapply(fits, stats::BIC, numeric(1))
  if (any(!is.finite(c(log_likelihood, degrees, aic, bic))) ||
      any(diff(degrees) <= 0)) {
    stop("Fits returned invalid likelihoods, degrees of freedom, or criteria.",
         call. = FALSE)
  }
  comparison <- data.frame(model = models, log_likelihood = unname(log_likelihood),
                           df = unname(degrees), AIC = unname(aic),
                           BIC = unname(bic))
  statistics <- 2 * diff(log_likelihood)
  tolerance <- 1e-5 * pmax(1, abs(log_likelihood[-1L]),
                           abs(log_likelihood[-length(log_likelihood)]))
  if (any(statistics < -tolerance)) {
    stop("A larger model has a substantially lower likelihood; refit before comparing.",
         call. = FALSE)
  }
  if (any(statistics < 0)) {
    warning("A small negative likelihood-ratio statistic was rounded to zero.",
            call. = FALSE)
    statistics <- pmax(statistics, 0)
  }
  test_df <- diff(degrees)
  tests <- data.frame(smaller_model = models[-length(models)],
                      larger_model = models[-1L],
                      statistic = unname(statistics), df = unname(test_df),
                      p_value = unname(stats::pchisq(statistics, df = test_df,
                                                    lower.tail = FALSE)))
  attr(tests, "boundary") <- c(FALSE, TRUE)
  message("Likelihood-ratio p-values are nominal; the 2PL versus 3PL null is on a boundary.")

  best_model <- models[which.min(comparison[[criterion]])]
  item_matrix <- tryCatch({
    coef_generic <- methods::getGeneric("coef", where = asNamespace("mirt"))
    coef_generic(fits[[best_model]]$mirt, IRTpars = TRUE, simplify = TRUE)$items
  }, error = function(e) {
    stop("Could not extract item parameters: ", conditionMessage(e), call. = FALSE)
  })
  if (!is.matrix(item_matrix) ||
      !all(c("a", "b", "g") %in% colnames(item_matrix)) ||
      is.null(rownames(item_matrix)) ||
      !setequal(rownames(item_matrix), colnames(x))) {
    stop("The fitted model returned unexpected item parameters.", call. = FALSE)
  }
  item_matrix <- item_matrix[colnames(x), , drop = FALSE]
  if (any(!is.finite(item_matrix[, c("a", "b", "g"), drop = FALSE]))) {
    stop("The fitted model returned non-finite item parameters.", call. = FALSE)
  }
  item_parameters <- data.frame(
    item = colnames(x), discrimination = unname(item_matrix[, "a"]),
    difficulty = unname(item_matrix[, "b"]),
    guessing = if (best_model == "3PL") unname(item_matrix[, "g"]) else 0,
    row.names = NULL
  )
  list(comparison = comparison, tests = tests, best_model = best_model,
       item_parameters = item_parameters)
}
