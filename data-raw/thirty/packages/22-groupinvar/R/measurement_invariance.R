#' Compare Measurement Invariance Across Groups
#'
#' Fit configural, metric, and scalar multi-group confirmatory factor models
#' for continuous indicators and compare their fit indices.
#'
#' @param data A data frame containing the indicators and grouping variable.
#' @param model A character string specifying the factor structure in lavaan syntax.
#' @param group A character string naming the grouping variable.
#' @return A data frame with one row per model and columns model, cfi, rmsea,
#'   delta_cfi, and delta_rmsea. Changes are the current index minus the
#'   preceding index; the configural changes are missing.
#' @details Models use maximum likelihood with full-information maximum
#'   likelihood for missing indicator responses. Rows with a missing group or
#'   no observed indicators are excluded. The optimizer is limited to 10,000
#'   iterations with a relative tolerance of 1e-10.
#' @examples
#' n <- 160
#' g <- rep(c("A", "B"), each = n / 2)
#' f <- stats::rnorm(n)
#' dat <- data.frame(
#'   group = g,
#'   x1 = f + stats::rnorm(n),
#'   x2 = f + stats::rnorm(n),
#'   x3 = f + stats::rnorm(n),
#'   x4 = f + stats::rnorm(n)
#' )
#' dat$x1[1:5] <- NA
#' measurement_invariance(dat, "factor =~ x1 + x2 + x3 + x4", "group")
#' @export
measurement_invariance <- function(data, model, group) {
  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("data must be a nonempty data frame.", call. = FALSE)
  }
  if (anyDuplicated(names(data))) {
    stop("data must have unique column names.", call. = FALSE)
  }
  if (!is.character(model) || length(model) != 1L || is.na(model) ||
      !nzchar(trimws(model))) {
    stop("model must be a nonempty character string in lavaan syntax.", call. = FALSE)
  }
  if (!is.character(group) || length(group) != 1L || is.na(group) ||
      !nzchar(group) || !group %in% names(data)) {
    stop("group must name a column in data.", call. = FALSE)
  }

  partable <- tryCatch(
    lavaan::lavaanify(model, auto = FALSE),
    error = function(e) stop("Could not parse model: ", conditionMessage(e), call. = FALSE)
  )
  measurement <- partable$op == "=~"
  latent <- unique(partable$lhs[measurement])
  indicators <- setdiff(unique(partable$rhs[measurement]), latent)
  if (!length(indicators)) {
    stop("model must specify at least one observed indicator using =~.", call. = FALSE)
  }
  absent <- setdiff(indicators, names(data))
  if (length(absent)) {
    stop("Indicators missing from data: ", paste(absent, collapse = ", "), call. = FALSE)
  }
  if (group %in% indicators) {
    stop("The grouping variable cannot also be an indicator.", call. = FALSE)
  }
  numeric_indicators <- vapply(data[indicators], is.numeric, logical(1))
  if (!all(numeric_indicators)) {
    stop("Indicators must be numeric continuous variables: ",
         paste(indicators[!numeric_indicators], collapse = ", "), call. = FALSE)
  }
  if (any(vapply(data[indicators], function(x) any(is.infinite(x)), logical(1)))) {
    stop("Indicators must not contain infinite values; use NA for missing responses.",
         call. = FALSE)
  }

  keep <- !is.na(data[[group]]) &
    rowSums(!is.na(data[indicators])) > 0L
  data <- data[keep, , drop = FALSE]
  if (length(unique(data[[group]])) < 2L) {
    stop("At least two groups with observed indicators are required.", call. = FALSE)
  }

  restrictions <- list(character(), "loadings", c("loadings", "intercepts"))
  labels <- c("configural", "metric", "scalar")
  indices <- matrix(NA_real_, nrow = length(labels), ncol = 2L,
                    dimnames = list(NULL, c("cfi", "rmsea")))
  for (i in seq_along(labels)) {
    fit <- lavaan::cfa(
      model = model, data = data, group = group,
      estimator = "ML", missing = "ml", meanstructure = TRUE,
      group.equal = restrictions[[i]],
      control = list(iter.max = 10000L, rel.tol = 1e-10)
    )
    if (!isTRUE(lavaan::lavInspect(fit, "converged"))) {
      warning(labels[i], " model did not converge.", call. = FALSE)
      stop("Cannot compute fit indices for the nonconverged model.", call. = FALSE)
    }
    measures <- lavaan::fitMeasures(fit, c("cfi", "rmsea"))
    indices[i, ] <- unname(measures[c("cfi", "rmsea")])
  }

  data.frame(
    model = labels,
    cfi = indices[, "cfi"],
    rmsea = indices[, "rmsea"],
    delta_cfi = c(NA_real_, diff(indices[, "cfi"])),
    delta_rmsea = c(NA_real_, diff(indices[, "rmsea"]))
  )
}
