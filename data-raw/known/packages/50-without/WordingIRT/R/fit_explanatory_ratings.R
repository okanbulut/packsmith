#' Fit an explanatory cumulative-logit rating model
#'
#' Fits a proportional-odds item response model with common ordered thresholds
#' and independent normal person and item intercepts.
#'
#' @param data Long-format data frame with one row per person-item response.
#' @param response Name of an ordered-factor response column. Its levels define
#'   the complete category order.
#' @param person Name of the person identifier column.
#' @param item Name of the item identifier column.
#' @param predictors One-sided formula for numeric and factor predictors.
#' @param iter Total sampling iterations per chain, including warmup.
#' @param chains Number of sampling chains.
#' @return A list containing data frames named coefficients, thresholds,
#'   random_effect_sd, and sample, and an integer named divergences. Parameter
#'   summaries contain posterior medians, 95 percent equal-tailed intervals,
#'   R-hat, and bulk effective sample size.
#' @details Rows missing a response, identifier, or predictor are omitted.
#'   Unobserved response levels are retained. Item effects are assumed
#'   independent of the wording predictors. Coefficients use the contrasts
#'   produced by the model matrix. Threshold estimates correspond to its
#'   zero-valued predictor vector. Default brms priors are used. The rstan
#'   backend is required for sampling diagnostics.
#' @examples
#' d <- expand.grid(person_id = 1:4, item_id = 1:3)
#' d$group <- factor(d$person_id %% 2)
#' d$wording <- d$item_id %% 2
#' d$rating <- ordered(sample(1:3, nrow(d), replace = TRUE), levels = 1:3)
#' if (FALSE) {
#'   result <- fit_explanatory_ratings(
#'     d, "rating", "person_id", "item_id", ~ group + wording
#'   )
#' }
#' @export
fit_explanatory_ratings <- function(data, response, person, item, predictors,
                                    iter = 2000, chains = 4) {
  if (!is.data.frame(data) || anyDuplicated(names(data))) {
    stop("data must be a data frame with unique column names.")
  }
  valid_name <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  }
  if (!valid_name(response) || !valid_name(person) || !valid_name(item)) {
    stop("response, person, and item must each be a single column name.")
  }
  if (anyDuplicated(c(response, person, item))) {
    stop("response, person, and item must name distinct columns.")
  }
  if (!inherits(predictors, "formula") || length(predictors) != 2L) {
    stop("predictors must be a one-sided formula.")
  }
  valid_count <- function(x, minimum) {
    is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) &&
      x >= minimum && x == floor(x) && x <= .Machine$integer.max
  }
  if (!valid_count(iter, 4L) || !valid_count(chains, 1L)) {
    stop("iter must be an integer of at least 4 and chains a positive integer.")
  }
  term_info <- stats::terms(predictors, data = data)
  if (attr(term_info, "intercept") != 1L ||
      length(attr(term_info, "offset")) > 0L) {
    stop("predictors must include an intercept and must not contain offsets.")
  }
  predictor_vars <- all.vars(predictors)
  needed <- unique(c(response, person, item, predictor_vars))
  absent <- setdiff(needed, names(data))
  if (length(absent)) {
    stop("Columns not found in data: ", paste(absent, collapse = ", "), ".")
  }
  if (!is.ordered(data[[response]])) {
    stop("The response must be an ordered factor with the intended category levels.")
  }
  if (response %in% predictor_vars) {
    stop("The response column must not also be a predictor.")
  }
  for (v in predictor_vars) {
    x <- data[[v]]
    if (!(is.numeric(x) || is.factor(x)) || is.matrix(x)) {
      stop("Predictor column '", v, "' must be numeric or a factor.")
    }
  }
  for (v in c(person, item)) {
    x <- data[[v]]
    if (!is.atomic(x) || is.matrix(x)) {
      stop("Identifier column '", v, "' must be an atomic vector or factor.")
    }
  }

  n_input <- nrow(data)
  keep <- stats::complete.cases(data[, needed, drop = FALSE])
  used <- data[keep, , drop = FALSE]
  n_used <- nrow(used)
  if (!n_used) stop("No complete rows remain after omitting missing values.")
  if (length(unique(used[[response]])) < 2L) {
    stop("At least two response categories must be observed in complete rows.")
  }
  if (anyDuplicated(used[, c(person, item), drop = FALSE])) {
    stop("Each person-item pair must have at most one complete response.")
  }
  if (length(unique(used[[person]])) < 2L ||
      length(unique(used[[item]])) < 2L) {
    stop("At least two persons and two items are required.")
  }
  for (v in predictor_vars) {
    if (is.factor(used[[v]])) {
      used[[v]] <- droplevels(used[[v]])
      if (nlevels(used[[v]]) < 2L) {
        stop("Predictor '", v, "' must have at least two observed levels.")
      }
    } else if (any(!is.finite(used[[v]]))) {
      stop("Numeric predictor '", v, "' must be finite in complete rows.")
    }
  }

  frame <- stats::model.frame(predictors, data = used, na.action = stats::na.fail,
                              drop.unused.levels = FALSE)
  design <- stats::model.matrix(term_info, data = frame)
  if (nrow(design) != n_used || any(!is.finite(design))) {
    stop("The predictor formula must produce one finite design row per response.")
  }
  intercept <- match("(Intercept)", colnames(design))
  if (is.na(intercept)) stop("The predictor design must contain an intercept.")
  design <- design[, -intercept, drop = FALSE]
  if (ncol(design) && anyDuplicated(colnames(design))) {
    stop("The predictor formula produces duplicate design column names.")
  }
  if (qr(cbind(1, design))$rank < ncol(design) + 1L) {
    stop("The predictor design is rank deficient; remove redundant predictors.")
  }

  fit_data <- data.frame(WIRTresponse = used[[response]],
                         WIRTperson = factor(used[[person]]),
                         WIRTitem = factor(used[[item]]))
  design_names <- colnames(design)
  internal_names <- if (ncol(design)) paste0("WIRTx", seq_len(ncol(design))) else character()
  for (j in seq_along(internal_names)) {
    fit_data[[internal_names[j]]] <- design[, j]
  }
  rhs <- 1
  for (name in internal_names) rhs <- call("+", rhs, as.name(name))
  person_term <- call("(", call("|", 1, as.name("WIRTperson")))
  item_term <- call("(", call("|", 1, as.name("WIRTitem")))
  rhs <- call("+", call("+", rhs, person_term), item_term)
  model_formula <- stats::as.formula(call("~", as.name("WIRTresponse"), rhs),
                                     env = environment(predictors))
  warmup <- floor(iter / 2)
  available_cores <- parallel::detectCores()
  if (is.na(available_cores) || available_cores < 1L) available_cores <- 1L
  fit <- brms::brm(model_formula, data = fit_data,
                   family = brms::cumulative(link = "logit", threshold = "flexible"),
                   iter = as.integer(iter), chains = as.integer(chains),
                   cores = min(as.integer(chains), available_cores),
                   warmup = warmup, thin = 1, algorithm = "sampling",
                   backend = "rstan", drop_unused_levels = FALSE)
  fit_summary <- summary(fit, robust = TRUE)
  fixed <- fit_summary[["fixed"]]
  random <- fit_summary[["random"]]
  if (is.null(fixed) || is.null(random)) {
    stop("The brms summary does not contain fixed and random parameter summaries.")
  }
  required_cols <- c("Estimate", "l-95% CI", "u-95% CI", "Rhat", "Bulk_ESS")
  check_table <- function(x, label) {
    if (is.null(dim(x)) || is.null(rownames(x)) ||
        !all(required_cols %in% colnames(x))) {
      stop("The brms summary is missing expected columns or row names for ", label, ".")
    }
  }
  check_table(fixed, "fixed effects")
  make_table <- function(x, rows, labels) {
    if (!all(rows %in% rownames(x))) {
      stop("The brms summary is missing expected parameters: ",
           paste(setdiff(rows, rownames(x)), collapse = ", "), ".")
    }
    values <- x[rows, required_cols, drop = FALSE]
    data.frame(parameter = labels, estimate = as.numeric(values[, 1L]),
               lower = as.numeric(values[, 2L]), upper = as.numeric(values[, 3L]),
               rhat = as.numeric(values[, 4L]), ess = as.numeric(values[, 5L]),
               row.names = NULL, stringsAsFactors = FALSE)
  }
  coefficients <- make_table(fixed, internal_names, design_names)
  threshold_rows <- paste0("Intercept[", seq_len(nlevels(used[[response]]) - 1L), "]")
  thresholds <- make_table(fixed, threshold_rows,
                           paste0("threshold[", seq_along(threshold_rows), "]"))
  person_summary <- random[["WIRTperson"]]
  item_summary <- random[["WIRTitem"]]
  check_table(person_summary, "person effects")
  check_table(item_summary, "item effects")
  random_effect_sd <- rbind(make_table(person_summary, "sd(Intercept)", "person"),
                            make_table(item_summary, "sd(Intercept)", "item"))
  rownames(random_effect_sd) <- NULL

  stan_fit <- fit[["fit"]]
  if (!isS4(stan_fit) || !("sim" %in% methods::slotNames(stan_fit))) {
    stop("The rstan fit does not contain the expected sampler diagnostics.")
  }
  sim <- methods::slot(stan_fit, "sim")
  samples <- sim[["samples"]]
  if (!is.list(samples) || length(samples) != chains) {
    stop("The rstan fit does not contain sampler diagnostics for every chain.")
  }
  divergences <- 0
  for (chain in samples) {
    sampler <- attr(chain, "sampler_params")
    if (is.list(sampler) && "divergent__" %in% names(sampler)) {
      divergent <- sampler[["divergent__"]]
    } else if (!is.null(dim(sampler)) &&
               "divergent__" %in% colnames(sampler)) {
      divergent <- sampler[, "divergent__"]
    } else {
      stop("The rstan sampler diagnostics do not contain divergent__.")
    }
    if (length(divergent) == iter) {
      divergent <- divergent[seq.int(warmup + 1L, iter)]
    } else if (length(divergent) != iter - warmup) {
      stop("The rstan divergence diagnostics have an unexpected number of iterations.")
    }
    if (anyNA(divergent) || any(!divergent %in% c(0, 1))) {
      stop("The rstan divergence diagnostics contain invalid values.")
    }
    divergences <- divergences + sum(divergent)
  }
  list(coefficients = coefficients, thresholds = thresholds,
       random_effect_sd = random_effect_sd,
       sample = data.frame(n_input = n_input, n_used = n_used,
                           n_omitted = n_input - n_used),
       divergences = as.integer(divergences))
}
