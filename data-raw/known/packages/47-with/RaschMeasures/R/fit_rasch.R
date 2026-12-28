#' Fit a Rasch Model
#'
#' Estimates dichotomous Rasch item difficulties by marginal maximum likelihood
#' and person abilities by weighted likelihood.
#'
#' @param responses Numeric matrix or data frame with people in rows and items
#'   in columns. Responses must be 0, 1, or NA for an unobserved response.
#' @return A list with an items data frame containing item and difficulty, and
#'   a persons data frame containing person and ability. Item difficulties have
#'   mean zero, and abilities use the same centered scale. People with no
#'   observed responses have missing abilities.
#' @details The model assumes normally distributed abilities, unidimensionality,
#'   and conditional independence of responses. Missing responses are excluded
#'   from calibration and scoring. Each item must have both observed outcomes.
#'   Calibration uses at most 1000 iterations, with a deviance tolerance of
#'   0.00001 and a parameter tolerance of 0.0001. Scoring uses at most 200
#'   iterations and a tolerance of 0.000001.
#' @examples
#' ability <- stats::rnorm(80)
#' difficulty <- c(-1, -0.4, 0.4, 1)
#' probability <- stats::plogis(outer(ability, difficulty, "-"))
#' responses <- matrix(as.numeric(stats::runif(length(probability)) < probability),
#'                     nrow = length(ability))
#' responses[1, ] <- 0
#' responses[2, ] <- 1
#' responses[3, 1] <- NA
#' fit <- fit_rasch(responses)
#' fit$items
#' @export
fit_rasch <- function(responses) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.", call. = FALSE)
  }
  if (nrow(responses) < 1L || ncol(responses) < 1L) {
    stop("responses must contain at least one person and one item.", call. = FALSE)
  }
  if (is.data.frame(responses) &&
      !all(vapply(responses, is.numeric, logical(1)))) {
    stop("Every response column must be numeric and contain only 0, 1, or NA.",
         call. = FALSE)
  }
  x <- as.matrix(responses)
  if (!is.numeric(x) || any(is.nan(x)) ||
      any(!is.finite(x[!is.na(x)])) ||
      any(!x[!is.na(x)] %in% c(0, 1))) {
    stop("responses must contain only numeric 0, 1, or NA values.", call. = FALSE)
  }

  people <- rownames(x)
  items <- colnames(x)
  if (is.null(people)) people <- as.character(seq_len(nrow(x)))
  if (is.null(items)) items <- as.character(seq_len(ncol(x)))

  zeros <- colSums(x == 0, na.rm = TRUE)
  ones <- colSums(x == 1, na.rm = TRUE)
  bad <- which(zeros == 0 | ones == 0)
  if (length(bad)) {
    stop("Each item must have both observed 0 and 1 responses; check item(s): ",
         paste(items[bad], collapse = ", "), ".", call. = FALSE)
  }

  observed <- rowSums(!is.na(x)) > 0
  dat <- as.data.frame(x[observed, , drop = FALSE])
  names(dat) <- paste0("item_", seq_len(ncol(dat)))
  rownames(dat) <- NULL

  max_iterations <- 1000L
  model <- sirt::rasch.mml2(dat = dat, distribution.trait = "normal",
                            irtmodel = "raschtype", use.freqpatt = FALSE,
                            glob.conv = 1e-5, parm.conv = 1e-4,
                            mmliter = max_iterations, progress = FALSE)
  if (is.null(model$iter) || !is.numeric(model$iter) ||
      length(model$iter) != 1L || !is.finite(model$iter)) {
    stop("Calibration did not return a usable iteration count.", call. = FALSE)
  }
  if (model$iter >= max_iterations) {
    warning("Rasch calibration reached its iteration limit and may not have converged.",
            call. = FALSE)
    stop("Rasch calibration failed to converge.", call. = FALSE)
  }
  if (is.null(model$item) || is.null(model$item$b)) {
    stop("Calibration did not return item difficulty estimates in item$b.",
         call. = FALSE)
  }
  b <- model$item$b
  if (!is.numeric(b) || length(b) != ncol(x) || any(!is.finite(b))) {
    stop("Calibration returned invalid item difficulty estimates.", call. = FALSE)
  }
  b <- as.numeric(b) - mean(b)

  scored <- sirt::wle.rasch(dat = dat, b = b, conv = 1e-6,
                             maxit = 200, progress = FALSE)
  if (is.null(scored$theta) || !is.numeric(scored$theta) ||
      length(scored$theta) != nrow(dat)) {
    stop("Weighted likelihood scoring did not return one theta per person.",
         call. = FALSE)
  }
  theta <- as.numeric(scored$theta)
  if (any(!is.finite(theta))) {
    warning("Weighted likelihood scoring returned non-finite estimates.",
            call. = FALSE)
    stop("Weighted likelihood scoring failed.", call. = FALSE)
  }

  # Check the weighted score because the scoring result has no iteration count.
  response_matrix <- as.matrix(dat)
  mask <- !is.na(response_matrix)
  response_matrix[!mask] <- 0
  p <- stats::plogis(outer(theta, b, "-"))
  information <- p * (1 - p) * mask
  total_information <- rowSums(information)
  score <- rowSums((response_matrix - p) * mask) +
    0.5 * rowSums(information * (1 - 2 * p)) / total_information
  if (any(!is.finite(score)) || any(abs(score) > 1e-3, na.rm = TRUE)) {
    warning("Some weighted likelihood estimates may not have converged.",
            call. = FALSE)
  }

  abilities <- rep(NA_real_, nrow(x))
  abilities[observed] <- theta
  list(items = data.frame(item = items, difficulty = b,
                          stringsAsFactors = FALSE),
       persons = data.frame(person = people, ability = abilities,
                            stringsAsFactors = FALSE))
}
