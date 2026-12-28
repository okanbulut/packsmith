#' Fit a Rasch model to dichotomous responses
#'
#' Estimates person abilities and item difficulties by joint maximum likelihood.
#' Observed responses are used without imputation.
#' @param responses A numeric matrix or data frame with people in rows and items
#'   in columns. Responses must be 0, 1, or missing.
#' @return A list containing data frames named items and persons, in the original
#'   column and row order. Entirely missing items and persons receive missing
#'   estimates. Extreme scores are treated by the defaults of sirt::rasch.jml.
#' @details Person abilities are centered to have mean zero over the finite
#'   estimates. Item difficulties are shifted by the same amount. The model
#'   assumes local independence and equal item discrimination. Estimation uses
#'   a global convergence tolerance of 1e-6 and at most 100 iterations.
#' @examples
#' ability <- stats::rnorm(50)
#' difficulty <- seq(-1, 1, length.out = 8)
#' probability <- stats::plogis(outer(ability, difficulty, "-"))
#' answers <- matrix(stats::rbinom(length(probability), 1, probability),
#'                   nrow = length(ability))
#' answers[1, 1] <- NA
#' result <- fit_rasch(answers)
#' @export
fit_rasch <- function(responses) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (is.data.frame(responses) &&
      !all(vapply(responses, function(x) is.numeric(x) && !is.complex(x),
                  logical(1)))) {
    stop("Every column of responses must be numeric and coded 0, 1, or NA.")
  }
  if (is.matrix(responses) &&
      (!is.numeric(responses) || is.complex(responses))) {
    stop("responses must be numeric and coded 0, 1, or NA.")
  }
  x <- as.matrix(responses)
  if (nrow(x) == 0L || ncol(x) == 0L) {
    stop("responses must contain at least one person and one item.")
  }
  if (any(!is.na(x) & x != 0 & x != 1) || any(is.nan(x))) {
    stop("Responses must be coded 0, 1, or NA.")
  }

  person_ids <- rownames(x)
  item_ids <- colnames(x)
  if (is.null(person_ids)) person_ids <- as.character(seq_len(nrow(x)))
  if (is.null(item_ids)) item_ids <- as.character(seq_len(ncol(x)))
  persons <- data.frame(person = person_ids, ability = NA_real_,
                        stringsAsFactors = FALSE)
  items <- data.frame(item = item_ids, difficulty = NA_real_,
                      stringsAsFactors = FALSE)

  keep_person <- rowSums(!is.na(x)) > 0L
  keep_item <- colSums(!is.na(x)) > 0L
  dat <- x[keep_person, keep_item, drop = FALSE]
  if (nrow(dat) < 2L || ncol(dat) < 2L) {
    stop("At least two people and two items with observed responses are needed.")
  }

  observed <- !is.na(dat)
  scores <- rowSums(dat, na.rm = TRUE)
  counts <- rowSums(observed)
  informative <- scores > 0 & scores < counts
  if (sum(informative) < 2L) {
    stop("At least two people need both correct and incorrect observed responses for the default MLE fit.")
  }
  fit_observed <- observed[informative, , drop = FALSE]
  if (any(colSums(fit_observed) == 0L)) {
    stop("Every fitted item needs a response from a person with both correct and incorrect answers.")
  }
  connected <- rep(FALSE, ncol(dat))
  connected[1L] <- TRUE
  repeat {
    reached_people <- rowSums(fit_observed[, connected, drop = FALSE]) > 0L
    reached_items <- colSums(fit_observed[reached_people, , drop = FALSE]) > 0L
    if (identical(connected, reached_items)) break
    connected <- reached_items
  }
  if (!all(connected)) {
    stop("The responses of non-extreme people must connect all fitted items.")
  }

  internal_people <- as.character(seq_len(nrow(dat)))
  internal_items <- paste0("item_", seq_len(ncol(dat)))
  rownames(dat) <- internal_people
  colnames(dat) <- internal_items
  fit <- sirt::rasch.jml(as.data.frame(dat), center = "persons",
                         glob.conv = 1e-6, jmliter = 100, progress = FALSE)

  if (!is.null(fit$converged) && is.logical(fit$converged) &&
      length(fit$converged) == 1L && !is.na(fit$converged)) {
    if (!fit$converged) warning("The Rasch fit did not converge.")
  } else if (!is.null(fit$iter) && is.numeric(fit$iter) &&
             length(fit$iter) == 1L && is.finite(fit$iter)) {
    if (fit$iter >= 100) {
      warning("The Rasch fit may not have converged within 100 iterations.")
    }
  } else {
    warning("The Rasch fit did not report a recognizable convergence status; check convergence before interpreting the estimates.")
  }

  if (is.null(fit$item) || is.null(fit$item$itemdiff) ||
      !is.numeric(fit$item$itemdiff)) {
    stop("sirt::rasch.jml did not return numeric item difficulties named itemdiff.")
  }
  if (length(fit$item$itemdiff) != ncol(dat)) {
    stop("The number of fitted item difficulties does not match the input items.")
  }
  b <- fit$item$itemdiff

  if (is.null(fit$person) || is.null(fit$person$theta) ||
      !is.numeric(fit$person$theta)) {
    stop("sirt::rasch.jml did not return numeric person abilities named theta.")
  }
  if (is.null(fit$person$person)) {
    stop("sirt::rasch.jml did not return person identifiers named person.")
  }
  fitted_ids <- as.character(fit$person$person)
  person_index <- match(fitted_ids, internal_people)
  if (anyNA(person_index) || anyDuplicated(person_index) ||
      length(person_index) != length(fit$person$theta)) {
    stop("Could not match the fitted person identifiers to the input people.")
  }
  theta <- rep(NA_real_, nrow(dat))
  theta[person_index] <- fit$person$theta

  finite_theta <- is.finite(theta)
  if (!any(finite_theta)) {
    stop("The fit returned no finite person abilities; check the response data.")
  }
  shift <- mean(theta[finite_theta])
  theta <- theta - shift
  b <- b - shift
  persons$ability[keep_person] <- theta
  items$difficulty[keep_item] <- b
  list(items = items, persons = persons)
}
