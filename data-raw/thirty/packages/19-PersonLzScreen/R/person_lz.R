#' Screen Person Fit With the Standardized Log-Likelihood
#'
#' Calculate the lz person-fit statistic and flag unusually low values.
#'
#' @details The statistic assumes a suitable fitted IRT model and locally
#'   independent binary responses. The normal cutoff is approximate,
#'   especially when abilities are estimated. Missing responses are omitted
#'   separately for each person.
#' @param responses A numeric or logical matrix or data frame of binary
#'   responses, with respondents in rows and items in columns. Missing values
#'   are allowed.
#' @param item_params A data frame of estimated IRT item parameters, in the
#'   same order as the response columns.
#' @param theta A numeric vector of estimated abilities, one per respondent.
#' @param model An optional character string identifying the IRT model.
#' @param D A positive numeric IRT scaling constant.
#' @param critical A numeric lower cutoff for flagging.
#' @return A data frame with columns person, n_answered, lz, and flagged.
#'   The last two are missing when no items were answered or the model-implied
#'   variance is zero.
#' @examples
#' sim <- tirt::sim_irt(
#'   n_people = 40,
#'   item_structure = list(list(model = "2PL", n_items = 6))
#' )
#' fit <- tirt::binary_irt(
#'   sim$resp, model = "2PL", method = "EM",
#'   control = list(max_iter = 5, verbose = FALSE)
#' )
#' ability_column <- if ("theta" %in% names(fit$person_params)) {
#'   "theta"
#' } else {
#'   "ability"
#' }
#' result <- person_lz(sim$resp, fit$item_params,
#'                     fit$person_params[[ability_column]], model = "2PL")
#' @export
person_lz <- function(responses, item_params, theta, model = NULL, D = 1,
                      critical = -1.96) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame of binary responses.")
  }
  if (nrow(responses) < 1L || ncol(responses) < 1L) {
    stop("responses must contain at least one respondent and one item.")
  }
  if (is.data.frame(responses)) {
    valid_columns <- vapply(responses, function(x) {
      (is.numeric(x) && !is.complex(x)) || is.logical(x)
    }, logical(1))
    if (!all(valid_columns)) {
      stop("Each response column must be numeric or logical, with values 0, 1, or NA.")
    }
  } else if (!((is.numeric(responses) && !is.complex(responses)) ||
               is.logical(responses))) {
    stop("responses must contain numeric or logical values 0, 1, or NA.")
  }
  values <- as.matrix(responses)
  if (any(!is.na(values) & !(values %in% c(0, 1)))) {
    stop("responses must contain only 0, 1, or NA.")
  }
  if (!is.data.frame(item_params) || nrow(item_params) != ncol(values)) {
    stop("item_params must be a data frame with one row per response column, in item order.")
  }
  if (!is.numeric(theta) || is.complex(theta) || length(theta) != nrow(values) ||
      any(!is.finite(theta))) {
    stop("theta must contain one finite numeric ability estimate per respondent.")
  }
  if (!is.null(model) &&
      (!is.character(model) || length(model) != 1L || is.na(model) ||
       !nzchar(trimws(model)))) {
    stop("model must be NULL or a nonempty character string.")
  }
  if (!is.numeric(D) || is.complex(D) || length(D) != 1L ||
      !is.finite(D) || D <= 0) {
    stop("D must be a single positive finite number.")
  }
  if (!is.numeric(critical) || is.complex(critical) ||
      length(critical) != 1L || !is.finite(critical)) {
    stop("critical must be a single finite number.")
  }

  n_answered <- rowSums(!is.na(values))
  fit <- tirt::person_fit(
    data = as.data.frame(values, optional = TRUE),
    item_params = item_params, theta = theta, critical = critical,
    model = model, D = D
  )
  lz <- fit$lz
  lz[n_answered == 0L | !is.finite(lz)] <- NA_real_
  result <- data.frame(
    person = seq_len(nrow(values)),
    n_answered = n_answered,
    lz = lz,
    flagged = lz < critical
  )
  person_names <- rownames(values)
  if (!is.null(person_names) && !anyNA(person_names) &&
      !anyDuplicated(person_names) && all(nzchar(person_names))) {
    rownames(result) <- person_names
  }
  result
}
