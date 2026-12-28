#' Fit an explanatory polytomous response model
#'
#' Reformats ordered responses and fits an explanatory item response model
#' using the generalized linear mixed model framework.
#'
#' @param data A long-format data frame with one row per person-item response.
#' @param id Name of the person identifier column.
#' @param item Name of the item identifier column.
#' @param response Name of the integer-coded response column. Observed categories
#'   must be consecutive and start at zero.
#' @param formula A model formula using resp for the binary response, step for
#'   the category-step factor, and person_id and item_id for identifiers.
#' @return A list containing fixed_effects, random_effects, log_likelihood,
#'   converged, n_responses, and n_missing_responses. The counts refer to the
#'   original response rows.
#' @details Missing responses are removed before reformatting. Missing
#'   identifiers or formula variables in the remaining rows are errors. The
#'   formula controls the fixed and random effects of the fitted model.
#' @examples
#' persons <- data.frame(person = rep(seq_len(30), each = 3),
#'                       item = rep(seq_len(3), 30))
#' persons$person_feature <- rep(stats::rnorm(30), each = 3)
#' persons$item_feature <- rep(c(-1, 0, 1), 30)
#' persons$score <- sample(0:2, nrow(persons), replace = TRUE)
#' fit <- fit_poly_explanatory(
#'   persons, "person", "item", "score",
#'   resp ~ 0 + step + item_feature + person_feature + (1 | person_id)
#' )
#' fit$fixed_effects
#' @export
fit_poly_explanatory <- function(data, id, item, response, formula) {
  if (!is.data.frame(data) || anyDuplicated(names(data)))
    stop("data must be a data frame with unique column names.")
  cols <- c(id, item, response)
  if (length(cols) != 3L || anyNA(cols) || !is.character(cols) ||
      any(!nzchar(cols)) || anyDuplicated(cols) ||
      !all(cols %in% names(data)))
    stop("id, item, and response must name three distinct columns in data.")
  if (!inherits(formula, "formula") || length(formula) != 3L ||
      !identical(formula[[2L]], as.name("resp")))
    stop("formula must be a two-sided formula with resp on the left-hand side.")
  if ("." %in% all.names(formula[[3L]], functions = FALSE))
    stop("Specify formula variables explicitly rather than using '.'.")

  reserved <- c("person_id", "item_id", "resp", "step",
                "polycategory", "polyresponse", "polyitem")
  allowed <- c(person_id = id, item_id = item, resp = response)
  for (nm in intersect(reserved, names(data))) {
    if (!nm %in% names(allowed) || !identical(unname(allowed[nm]), nm))
      stop("Column name '", nm, "' is reserved for reformatting; rename it.")
  }

  missing_response <- is.na(data[[response]])
  n_missing <- as.integer(sum(missing_response))
  data <- data[!missing_response, , drop = FALSE]
  n_responses <- as.integer(nrow(data))
  if (!n_responses) stop("There are no non-missing responses to fit.")
  if (anyNA(data[[id]]) || anyNA(data[[item]]))
    stop("Person and item identifiers must not be missing in retained rows.")

  y <- data[[response]]
  if (is.factor(y)) y <- as.character(y)
  if (is.character(y)) {
    if (any(!grepl("^[0-9]+$", y)))
      stop("Response categories must be non-negative integers starting at zero.")
    y <- as.numeric(y)
  }
  if (!is.numeric(y) || any(!is.finite(y)) || any(y < 0) ||
      any(y != floor(y)))
    stop("Response categories must be non-negative integers starting at zero.")
  categories <- sort(unique(y))
  if (length(categories) < 2L || categories[1L] != 0 ||
      any(diff(categories) != 1))
    stop("At least two consecutive response categories starting at zero are required.")

  names(data)[match(cols, names(data))] <- c("person_id", "item_id", "resp")
  data$resp <- factor(y, levels = categories, ordered = TRUE)
  variables <- unique(all.vars(formula[[3L]]))
  original_variables <- setdiff(variables, "step")
  absent <- setdiff(original_variables, names(data))
  if (length(absent))
    stop("Formula variables not found in data: ", paste(absent, collapse = ", "), ".")
  for (nm in original_variables) {
    if (anyNA(data[[nm]]))
      stop("Formula variable '", nm, "' is missing in a retained row.")
  }

  expanded <- eirm::polyreformat(data = data, id.var = "person_id",
                                long.format = FALSE, var.name = "item_id",
                                val.name = "resp")
  required <- c("polycategory", "polyresponse")
  if (!is.data.frame(expanded) || !all(required %in% names(expanded)))
    stop("polyreformat did not return the expected polycategory and polyresponse columns.")
  expanded$step <- factor(expanded$polycategory)
  expanded$resp <- expanded$polyresponse
  if (is.factor(expanded$resp)) expanded$resp <- as.character(expanded$resp)
  if (is.character(expanded$resp)) {
    if (any(!is.na(expanded$resp) & !expanded$resp %in% c("0", "1")))
      stop("polyreformat returned unexpected binary response values.")
    expanded$resp <- as.numeric(expanded$resp)
  }
  if (!is.numeric(expanded$resp) || any(!is.na(expanded$resp) &
                                        !expanded$resp %in% c(0, 1)))
    stop("polyreformat returned unexpected binary response values.")
  expanded <- expanded[!is.na(expanded$resp), , drop = FALSE]
  if (!nrow(expanded)) stop("No binary responses remain after reformatting.")
  for (nm in unique(c("person_id", "item_id", variables))) {
    if (!nm %in% names(expanded) || anyNA(expanded[[nm]]))
      stop("Reformatted formula variable or identifier '", nm, "' is missing.")
  }

  fit <- eirm::eirm(formula = formula, data = expanded, na.action = "na.fail")
  model <- polyexplainr_find_model(fit)
  if (is.null(model))
    stop("The eirm result does not contain a named fitted merMod model.")
  needed <- c("theta", "cnms", "optinfo")
  if (!all(needed %in% methods::slotNames(model)))
    stop("The fitted model does not contain the expected variance or convergence information.")

  coefficients <- stats::coef(summary(model))
  if (!is.matrix(coefficients) ||
      !all(c("Estimate", "Std. Error") %in% colnames(coefficients)))
    stop("The fitted model summary lacks fixed-effect estimates or standard errors.")
  fixed <- data.frame(term = rownames(coefficients),
                      estimate = as.numeric(coefficients[, "Estimate"]),
                      standard_error = as.numeric(coefficients[, "Std. Error"]),
                      row.names = NULL, stringsAsFactors = FALSE)

  theta <- methods::slot(model, "theta")
  cnms <- methods::slot(model, "cnms")
  if (!is.list(cnms) || is.null(names(cnms)) || any(!nzchar(names(cnms))))
    stop("The fitted model lacks named random-effect terms.")
  random <- data.frame(group = character(), term = character(),
                       variance = numeric(), stringsAsFactors = FALSE)
  position <- 1L
  for (i in seq_along(cnms)) {
    terms <- cnms[[i]]
    p <- length(terms)
    count <- p * (p + 1L) / 2L
    indices <- seq.int(position, length.out = count)
    if (!p || max(indices) > length(theta))
      stop("The fitted model has inconsistent random-effect parameters.")
    chol <- matrix(0, p, p)
    chol[lower.tri(chol, diag = TRUE)] <- theta[indices]
    random <- rbind(random, data.frame(group = names(cnms)[i], term = terms,
                                      variance = rowSums(chol^2),
                                      stringsAsFactors = FALSE))
    position <- position + count
  }
  if (position - 1L != length(theta))
    stop("The fitted model has inconsistent random-effect parameters.")

  info <- methods::slot(model, "optinfo")
  if (is.null(info$conv) || is.null(info$conv$opt))
    stop("The fitted model does not contain an optimizer convergence status.")
  messages <- info$conv$lme4$messages
  if (length(messages))
    messages <- messages[!grepl("^boundary \\(singular\\) fit", messages)]
  converged <- all(info$conv$opt == 0) && !length(messages)
  if (is.na(converged)) stop("The optimizer convergence status is missing.")
  if (!converged)
    warning("The model optimizer did not converge; inspect the model specification and data.")

  list(fixed_effects = fixed, random_effects = random,
       log_likelihood = as.numeric(stats::logLik(model)), converged = converged,
       n_responses = n_responses, n_missing_responses = n_missing)
}

#' @noRd
polyexplainr_find_model <- function(x, depth = 0L) {
  if (inherits(x, "merMod")) return(x)
  if (!is.list(x) || depth >= 4L || is.null(names(x))) return(NULL)
  for (nm in names(x)) {
    if (is.na(nm) || !nzchar(nm)) next
    found <- polyexplainr_find_model(x[[nm]], depth + 1L)
    if (!is.null(found)) return(found)
  }
  NULL
}
