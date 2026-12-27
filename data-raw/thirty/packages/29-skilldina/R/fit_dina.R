#' Fit a DINA skill mastery model
#'
#' Fits a deterministic inputs, noisy and gate (DINA) model and reports
#' marginal mastery probabilities for each person and skill.
#'
#' @param responses Person-by-item matrix or data frame of binary responses.
#'   Missing responses may be coded as NA.
#' @param q_matrix Item-by-skill matrix or data frame of binary requirements.
#'   Its rows must be in the same order as the response columns.
#' @return A list containing item_parameters, mastery, and convergence.
#'   Mastery is classified at a marginal probability of 0.5. People without
#'   observed responses have missing mastery probabilities and classifications.
#' @details The model assumes local independence given skills and requires all
#'   skills specified for an item to be mastered for its ideal response.
#'   Results depend on an appropriate and informative Q-matrix. Partially
#'   missing responses are omitted from the person's likelihood. Estimation
#'   uses a parameter-change tolerance of 0.001, a relative deviance tolerance
#'   of 0.00001, and at most 500 iterations.
#' @examples
#' q <- rbind(c(1, 0), c(1, 0), c(0, 1), c(0, 1),
#'            c(1, 1), c(1, 1))
#' skills <- matrix(sample(0:1, 240, replace = TRUE), ncol = 2)
#' responses <- matrix(0, nrow = nrow(skills), ncol = nrow(q))
#' for (j in seq_len(nrow(q))) {
#'   ideal <- rowSums(sweep(skills, 2, q[j, ], "*")) == sum(q[j, ])
#'   responses[, j] <- as.integer(stats::runif(nrow(skills)) <
#'                                 ifelse(ideal, 0.9, 0.2))
#' }
#' result <- fit_dina(responses, q)
#' @export
fit_dina <- function(responses, q_matrix) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame.", call. = FALSE)
  }
  if (!is.matrix(q_matrix) && !is.data.frame(q_matrix)) {
    stop("q_matrix must be a matrix or data frame.", call. = FALSE)
  }
  responses <- as.matrix(responses)
  q_matrix <- as.matrix(q_matrix)
  if (!(is.numeric(responses) || is.logical(responses)) ||
      !(is.numeric(q_matrix) || is.logical(q_matrix))) {
    stop("responses and q_matrix must contain numeric or logical 0/1 values.",
         call. = FALSE)
  }
  if (nrow(responses) == 0L || ncol(responses) == 0L ||
      nrow(q_matrix) == 0L || ncol(q_matrix) == 0L) {
    stop("Provide at least one person, item, and skill.", call. = FALSE)
  }
  if (ncol(responses) != nrow(q_matrix)) {
    stop("The number of response columns must equal the number of Q-matrix rows.",
         call. = FALSE)
  }
  if (any(!is.na(responses) & !(responses %in% c(0, 1)))) {
    stop("Observed responses must be 0 or 1.", call. = FALSE)
  }
  if (anyNA(q_matrix) || any(!(q_matrix %in% c(0, 1)))) {
    stop("q_matrix must contain only 0 and 1, with no missing values.",
         call. = FALSE)
  }
  if (any(colSums(!is.na(responses)) == 0L)) {
    stop("Every item must have at least one observed response.", call. = FALSE)
  }

  people <- dina_names(rownames(responses), nrow(responses), "person")
  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- rownames(q_matrix)
  items <- dina_names(item_names, ncol(responses), "item")
  skills <- dina_names(colnames(q_matrix), ncol(q_matrix), "skill")
  observed <- rowSums(!is.na(responses)) > 0L

  classes <- as.matrix(expand.grid(rep(list(c(0, 1)), ncol(q_matrix)),
                                   KEEP.OUT.ATTRS = FALSE))
  colnames(classes) <- skills
  fit <- CDM::din(data = responses[observed, , drop = FALSE],
                  q.matrix = q_matrix, skillclasses = classes,
                  rule = "DINA", conv.crit = 0.001, dev.crit = 1e-5,
                  maxit = 500, progress = FALSE)
  if (!isTRUE(fit$converged)) {
    warning("DINA estimation did not report convergence within the specified tolerances and iteration limit.",
            call. = FALSE)
  }
  posterior <- as.matrix(fit$posterior)
  if (nrow(posterior) != sum(observed) || ncol(posterior) != nrow(classes)) {
    stop("The fitted model returned unexpected posterior dimensions.", call. = FALSE)
  }
  probabilities <- matrix(NA_real_, nrow(responses), ncol(q_matrix))
  probabilities[observed, ] <- posterior %*% classes
  values <- as.vector(t(probabilities))

  list(
    item_parameters = data.frame(
      item = items,
      guess = dina_item_estimate(fit, "guess", length(items)),
      slip = dina_item_estimate(fit, "slip", length(items)),
      stringsAsFactors = FALSE
    ),
    mastery = data.frame(
      person = rep(people, each = length(skills)),
      skill = rep(skills, times = length(people)),
      mastery_probability = values,
      mastered = as.integer(values >= 0.5),
      stringsAsFactors = FALSE
    ),
    convergence = list(converged = fit$converged, control = fit$control,
                       parameter_tolerance = 0.001,
                       deviance_tolerance = 1e-5, max_iterations = 500L)
  )
}

#' @noRd
dina_names <- function(x, n, prefix) {
  fallback <- paste0(prefix, seq_len(n))
  if (is.null(x)) return(fallback)
  missing <- is.na(x) | !nzchar(x)
  x[missing] <- fallback[missing]
  x
}

#' @noRd
dina_item_estimate <- function(fit, parameter, n) {
  value <- fit[[parameter]]
  if (is.numeric(value) && is.null(dim(value)) && length(value) == n) {
    return(as.numeric(value))
  }
  if (is.matrix(value) || is.data.frame(value)) {
    names_lower <- tolower(colnames(value))
    candidates <- c(parameter, "est", "estimate")
    index <- match(candidates, names_lower, nomatch = 0L)
    index <- index[index > 0L]
    if (length(index) > 0L) {
      result <- value[, index[1L]]
      if (is.numeric(result) && length(result) == n) return(as.numeric(result))
    }
  }
  if (!is.null(fit$item) && parameter %in% colnames(fit$item)) {
    result <- fit$item[, parameter]
    if (is.numeric(result) && length(result) == n) return(as.numeric(result))
  }
  stop(paste("Could not extract item", parameter, "estimates from the fitted model."),
       call. = FALSE)
}
