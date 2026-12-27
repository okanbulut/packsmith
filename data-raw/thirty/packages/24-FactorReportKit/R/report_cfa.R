#' Report a Confirmatory Factor Analysis
#'
#' Fit a continuous-indicator confirmatory factor model by maximum likelihood
#' and summarize its fit, standardized loadings, and factor-level statistics.
#'
#' @param data A data frame of numeric indicator responses, with one row per person.
#' @param model A character string specifying the model in lavaan syntax.
#' @param missing Either "listwise" or "fiml". The default is "listwise".
#' @return A list containing a named numeric vector `fit_indices`, a data frame
#'   `loadings`, and a data frame `factors` with AVE and composite reliability.
#' @details Listwise deletion removes rows missing any model variable. FIML
#'   uses available responses under a missing-at-random assumption and removes
#'   rows with no observed model variables. AVE is the mean squared standardized
#'   loading. Composite reliability uses model-implied indicator covariances.
#'   For cross-loading models, semTools' default definition treats all common
#'   factors contributing to a composite as sources of true-score variance.
#'   Unavailable statistics are returned as NA with a warning. A model that
#'   fails to converge raises an error.
#' @examples
#' n <- 200
#' eta <- stats::rnorm(n)
#' dat <- data.frame(
#'   x1 = 0.8 * eta + stats::rnorm(n, sd = 0.6),
#'   x2 = 0.7 * eta + stats::rnorm(n, sd = 0.7),
#'   x3 = 0.9 * eta + stats::rnorm(n, sd = 0.5),
#'   x4 = 0.6 * eta + stats::rnorm(n, sd = 0.8)
#' )
#' result <- report_cfa(dat, 'f =~ x1 + x2 + x3 + x4')
#' @export
report_cfa <- function(data, model, missing = "listwise") {
  if (!is.data.frame(data) || nrow(data) < 2L) {
    stop("data must be a data frame with at least two rows.", call. = FALSE)
  }
  if (is.null(names(data)) || anyNA(names(data)) ||
      any(!nzchar(names(data))) || anyDuplicated(names(data))) {
    stop("data must have unique, nonempty column names.", call. = FALSE)
  }
  if (!is.character(model) || length(model) != 1L || is.na(model) ||
      !nzchar(trimws(model))) {
    stop("model must be one nonempty lavaan model string.", call. = FALSE)
  }
  if (!is.character(missing) || length(missing) != 1L || is.na(missing) ||
      !missing %in% c("listwise", "fiml")) {
    stop("missing must be either 'listwise' or 'fiml'.", call. = FALSE)
  }

  partable <- tryCatch(
    lavaan::lavaanify(model, model.type = "cfa", auto = TRUE),
    error = function(e) stop("Could not parse model: ", conditionMessage(e),
                             call. = FALSE)
  )
  latent <- unique(partable$lhs[partable$op == "=~"])
  variable_rows <- partable$op %in% c("=~", "~", "~~", "~1", "~*~")
  candidates <- c(partable$lhs[variable_rows], partable$rhs[variable_rows])
  variables <- unique(candidates[!is.na(candidates) & nzchar(candidates) &
                                   !candidates %in% c(latent, "1")])
  if (!length(variables)) {
    stop("The model must specify at least one observed variable.", call. = FALSE)
  }
  absent <- setdiff(variables, names(data))
  if (length(absent)) {
    stop("Model variables not found in data: ", paste(absent, collapse = ", "),
         call. = FALSE)
  }
  nonnumeric <- variables[!vapply(data[variables], is.numeric, logical(1))]
  if (length(nonnumeric)) {
    stop("Model variables must be numeric: ", paste(nonnumeric, collapse = ", "),
         call. = FALSE)
  }
  has_infinite <- vapply(data[variables], function(x) any(is.infinite(x)), logical(1))
  if (any(has_infinite)) {
    stop("Replace infinite responses with valid values or NA: ",
         paste(variables[has_infinite], collapse = ", "), call. = FALSE)
  }

  observed <- !is.na(data[variables])
  keep <- if (missing == "listwise") rowSums(observed) == length(variables) else rowSums(observed) > 0L
  analysis_data <- data[keep, variables, drop = FALSE]
  if (nrow(analysis_data) < 2L) {
    stop("Fewer than two usable rows remain after applying the missing-data rule.",
         call. = FALSE)
  }

  fit <- lavaan::cfa(model, data = analysis_data, estimator = "ML",
                     missing = if (missing == "fiml") "ml" else "listwise",
                     fixed.x = FALSE)
  if (!isTRUE(lavaan::lavInspect(fit, "converged"))) {
    stop("The CFA model did not converge; check the model and data.", call. = FALSE)
  }
  invisible(base::summary(fit))

  index_names <- c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr")
  fit_indices <- stats::setNames(rep(NA_real_, length(index_names)), index_names)
  indices <- tryCatch(lavaan::fitMeasures(fit, fit.measures = index_names),
                      error = function(e) NULL)
  if (is.null(indices)) {
    for (name in index_names) {
      value <- tryCatch(lavaan::fitMeasures(fit, fit.measures = name),
                        error = function(e) NULL)
      if (length(value) == 1L && is.finite(value)) fit_indices[name] <- value
    }
  } else {
    common <- intersect(index_names, names(indices))
    fit_indices[common] <- as.numeric(indices[common])
  }
  fit_indices[!is.finite(fit_indices)] <- NA_real_
  if (anyNA(fit_indices)) {
    warning("Unavailable fit indices: ",
            paste(names(fit_indices)[is.na(fit_indices)], collapse = ", "),
            call. = FALSE)
  }

  standardized <- lavaan::standardizedSolution(fit, type = "std.all")
  selected <- standardized$op == "=~"
  loadings <- data.frame(
    factor = as.character(standardized$lhs[selected]),
    indicator = as.character(standardized$rhs[selected]),
    standardized_loading = as.numeric(standardized$est.std[selected]),
    stringsAsFactors = FALSE
  )
  if (any(!is.finite(loadings$standardized_loading))) {
    loadings$standardized_loading[!is.finite(loadings$standardized_loading)] <- NA_real_
    warning("Some standardized loadings are unavailable.", call. = FALSE)
  }

  factor_names <- lavaan::lavNames(fit, type = "lv")
  factors <- data.frame(factor = factor_names, ave = rep(NA_real_, length(factor_names)),
                        composite_reliability = rep(NA_real_, length(factor_names)),
                        stringsAsFactors = FALSE)
  ave <- tryCatch(DMAR::average_variance_extracted(fit = fit),
                  error = function(e) {
                    warning("AVE could not be computed: ", conditionMessage(e),
                            call. = FALSE)
                    NULL
                  })
  if (!is.null(ave)) {
    factors$ave <- as.numeric(ave$ave[match(factors$factor, ave$factor)])
  }
  reliability <- tryCatch(
    semTools::compRelSEM(fit, obs.var = FALSE, dropSingle = FALSE, simplify = FALSE),
    error = function(e) {
      warning("Composite reliability could not be computed: ", conditionMessage(e),
              call. = FALSE)
      NULL
    }
  )
  if (is.list(reliability) && !is.null(names(reliability))) {
    for (i in seq_along(factors$factor)) {
      value <- reliability[[factors$factor[i]]]
      if (is.numeric(value) && length(value) == 1L) {
        factors$composite_reliability[i] <- as.numeric(value)
      }
    }
  } else if (is.numeric(reliability) && !is.null(names(reliability))) {
    factors$composite_reliability <- as.numeric(reliability[match(factors$factor, names(reliability))])
  }
  for (column in c("ave", "composite_reliability")) {
    factors[[column]][!is.finite(factors[[column]])] <- NA_real_
    if (anyNA(factors[[column]])) {
      warning("Unavailable ", column, " for: ",
              paste(factors$factor[is.na(factors[[column]])], collapse = ", "),
              call. = FALSE)
    }
  }
  list(fit_indices = fit_indices, loadings = loadings, factors = factors)
}
