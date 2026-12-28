#' Fit a categorical one-factor model
#'
#' Fits a locally independent one-factor confirmatory factor model using
#' WLSMV for binary or ordinal responses.
#'
#' @param responses A matrix or data frame with at least four numeric or
#'   ordered-factor items in columns and respondents in rows.
#' @return A list containing fit, a named numeric vector of fit measures;
#'   loadings, a data frame of item names and unstandardized loadings; and
#'   n_complete, the number of complete respondents.
#' @details Respondents with missing responses are removed. All loadings are
#'   freely estimated and the factor variance is fixed to one. The chi-square,
#'   degrees of freedom, p-value, CFI, and RMSEA use the scaled measures
#'   reported by lavaan; SRMR is the ordinary SRMR. Loading signs are subject
#'   to the arbitrary orientation of the latent factor.
#' @examples
#' f <- stats::rnorm(300)
#' x <- replicate(5, as.integer(0.8 * f + stats::rnorm(300) > 0))
#' result <- one_factor_fit(x)
#' @export
one_factor_fit <- function(responses) {
  prepared <- .one_factor_fit_input(responses)
  x <- prepared$data
  item_names <- names(x)
  model <- paste("latent_factor =~", paste(item_names, collapse = " + "))
  fitted <- lavaan::cfa(model, data = x, ordered = item_names,
                        estimator = "WLSMV", std.lv = TRUE)
  if (!isTRUE(lavaan::lavInspect(fitted, "converged"))) {
    stop("The one-factor model did not converge; inspect the response categories and sample size.")
  }
  measures <- c("chisq.scaled", "df.scaled", "pvalue.scaled",
                "cfi.scaled", "rmsea.scaled", "srmr")
  fit <- lavaan::fitMeasures(fitted, fit.measures = measures)
  if (!is.numeric(fit) || !all(measures %in% names(fit))) {
    stop("lavaan did not return all requested scaled fit measures and SRMR.")
  }
  fit <- fit[measures]
  names(fit) <- c("chi_square", "df", "p_value", "cfi", "rmsea", "srmr")
  estimates <- lavaan::parameterEstimates(fitted)
  if (!all(c("lhs", "op", "rhs", "est") %in% names(estimates))) {
    stop("lavaan did not return the expected parameter estimate columns.")
  }
  loads <- estimates[estimates$lhs == "latent_factor" & estimates$op == "=~",
                     , drop = FALSE]
  index <- match(item_names, loads$rhs)
  if (anyNA(index) || anyDuplicated(loads$rhs) || !is.numeric(loads$est)) {
    stop("lavaan did not return one loading for each item.")
  }
  list(fit = fit,
       loadings = data.frame(item = prepared$item_names,
                             loading = loads$est[index],
                             stringsAsFactors = FALSE),
       n_complete = nrow(x))
}

#' @noRd
.one_factor_fit_input <- function(responses) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame.")
  }
  if (ncol(responses) < 4L) stop("Provide at least four items.")
  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- paste0("item", seq_len(ncol(responses)))
  if (anyNA(item_names) || any(!nzchar(item_names)) || anyDuplicated(item_names)) {
    stop("Item column names must be nonempty and unique.")
  }
  x <- as.data.frame(responses, optional = TRUE)
  valid <- vapply(x, function(z) is.numeric(z) || is.ordered(z), logical(1))
  if (!all(valid)) stop("Each item must be numeric or an ordered factor.")
  x <- x[stats::complete.cases(x), , drop = FALSE]
  if (nrow(x) < 4L) stop("At least four complete respondents are required.")
  for (j in seq_along(x)) {
    z <- x[[j]]
    if (is.ordered(z)) z <- as.integer(z)
    if (any(!is.finite(z))) stop("Numeric responses must be finite.")
    categories <- sort(unique(z))
    if (length(categories) < 2L) {
      stop("Every item must have at least two observed categories among complete respondents.")
    }
    x[[j]] <- match(z, categories)
  }
  names(x) <- paste0("item", seq_along(x))
  list(data = x, item_names = item_names)
}
