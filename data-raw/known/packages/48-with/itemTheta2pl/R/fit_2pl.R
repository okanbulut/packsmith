#' Fit a two-parameter logistic model
#'
#' Fits a unidimensional two-parameter logistic model by marginal maximum
#' likelihood with a standard normal ability distribution. The logistic
#' metric does not use the 1.7 constant.
#'
#' @param responses Numeric matrix or data frame of binary item responses,
#'   with named item columns. Missing responses may be NA.
#' @return A list containing item_parameters, a data frame with columns item,
#'   a, and b, and n_used, the number of people with observed responses.
#' @examples
#' ability <- stats::rnorm(300)
#' p <- stats::plogis(outer(ability, c(-1, -0.5, 0, 0.5, 1), "-"))
#' x <- matrix(stats::rbinom(length(p), 1, p), nrow = length(ability))
#' colnames(x) <- paste0("item", seq_len(ncol(x)))
#' fit <- fit_2pl(x)
#' fit$item_parameters
#' @export
fit_2pl <- function(responses) {
  x <- fit_2pl_responses(responses)
  used <- rowSums(!is.na(x)) > 0L
  if (!any(used)) stop("At least one person must have an observed response.")
  x <- x[used, , drop = FALSE]
  if (any(colSums(!is.na(x)) == 0L)) {
    stop("Every item must have at least one observed response.")
  }
  if (ncol(x) < 3L) stop("At least three items are needed to estimate a 2PL model.")
  if (any(colSums(x == 0, na.rm = TRUE) == 0L |
          colSums(x == 1, na.rm = TRUE) == 0L)) {
    stop("Each item must have at least one observed 0 and one observed 1.")
  }

  fit <- psychotools::nplmodel(x, type = "2PL", vcov = FALSE,
                               maxit = 500, reltol = 1e-5)
  if (is.null(fit$code) || length(fit$code) != 1L || is.na(fit$code)) {
    stop("The fitted model did not report a convergence code.")
  }
  if (fit$code != 0L) {
    warning("The 2PL fit did not converge within the optimizer's limits.", call. = FALSE)
    stop("The 2PL model could not be estimated reliably.")
  }
  if (is.null(fit$items) || length(fit$items) != ncol(x) ||
      anyNA(fit$items) || !all(fit$items)) {
    stop("The fitted model did not retain every response item.")
  }

  co <- stats::coef(fit)
  difficulty <- psychotools::itempar(fit)
  n_items <- ncol(x)
  if (!is.numeric(co) || length(co) != 2L * n_items ||
      any(!is.finite(co))) {
    stop("The fitted model did not provide two finite coefficients per item.")
  }
  if (!is.numeric(difficulty) || length(difficulty) != n_items ||
      any(!is.finite(difficulty))) {
    stop("The fitted model did not provide a finite difficulty for every item.")
  }
  if (!is.null(names(difficulty)) &&
      setequal(names(difficulty), colnames(x)) &&
      !anyDuplicated(names(difficulty))) {
    difficulty <- difficulty[match(colnames(x), names(difficulty))]
  }
  difficulty <- as.numeric(difficulty)

  first <- seq_len(n_items)
  second <- n_items + first
  odd <- 2L * first - 1L
  even <- 2L * first
  layouts <- list(list(a = first, d = second), list(a = odd, d = even),
                  list(a = second, d = first), list(a = even, d = odd))
  chosen <- NULL
  for (layout in layouts) {
    candidate_a <- as.numeric(co[layout$a])
    candidate_d <- as.numeric(co[layout$d])
    if (any(abs(candidate_a) < 1e-8)) next
    candidate_b <- -candidate_d / candidate_a
    if (isTRUE(all.equal(candidate_b, difficulty, tolerance = 1e-7,
                         check.attributes = FALSE))) {
      chosen <- layout
      break
    }
  }
  if (is.null(chosen)) {
    stop("The fitted slopes and intercepts could not be matched to the item difficulties.")
  }
  a <- as.numeric(co[chosen$a])
  d <- as.numeric(co[chosen$d])
  b <- -d / a
  if (sum(a < 0) > sum(a > 0)) {
    a <- -a
    b <- -b
  }
  if (any(!is.finite(b))) stop("The fitted item difficulties are not finite.")
  list(item_parameters = data.frame(item = colnames(x), a = a, b = b,
                                    row.names = NULL),
       n_used = sum(used))
}

#' @noRd
fit_2pl_responses <- function(responses) {
  if (is.data.frame(responses)) {
    if (!all(vapply(responses, is.numeric, logical(1)))) {
      stop("All response columns must be numeric.")
    }
    responses <- as.matrix(responses)
  }
  if (!is.matrix(responses) || !is.numeric(responses) || is.complex(responses)) {
    stop("Responses must be a numeric matrix or data frame.")
  }
  nm <- colnames(responses)
  if (ncol(responses) == 0L || is.null(nm) || anyNA(nm) ||
      any(!nzchar(nm)) || anyDuplicated(nm)) {
    stop("Response columns must have unique, nonempty item names.")
  }
  if (any(is.nan(responses)) || any(!is.na(responses) &
      !(responses %in% c(0, 1)))) {
    stop("Responses must be coded 0, 1, or NA.")
  }
  responses
}
