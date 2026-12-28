#' Score people using EAP under the two-parameter logistic model
#'
#' Computes posterior means and standard deviations using a standard normal
#' prior and 33 quadrature points from -4 to 4. The logistic metric does not
#' use the 1.7 constant. All-correct and all-incorrect response patterns have
#' finite EAP estimates that shrink toward zero.
#'
#' @param responses Numeric matrix or data frame of binary responses with
#'   named item columns. Missing responses may be NA.
#' @param item_parameters Data frame with item, a, and b columns. Its item
#'   names must match the response columns.
#' @return A data frame with person, theta, and se columns in input row order.
#'   People without observed responses have missing estimates and errors.
#' @examples
#' pars <- data.frame(item = c("A", "B"), a = c(1, 1.5), b = c(-1, 0.5))
#' x <- rbind(c(1, 0), c(1, 1), c(NA, 0))
#' colnames(x) <- c("A", "B")
#' score_people(x, pars)
#' @export
score_people <- function(responses, item_parameters) {
  x <- score_2pl_responses(responses)
  p <- score_2pl_parameters(item_parameters)
  if (ncol(x) != nrow(p) || !setequal(colnames(x), p$item)) {
    stop("Response column names must match the item parameter names exactly.")
  }
  p <- p[match(colnames(x), p$item), , drop = FALSE]
  person <- rownames(x)
  if (is.null(person)) person <- as.character(seq_len(nrow(x)))
  estimates <- rep(NA_real_, nrow(x))
  errors <- rep(NA_real_, nrow(x))
  for (i in seq_len(nrow(x))) {
    observed <- !is.na(x[i, ])
    if (!any(observed)) next
    informative <- observed & p$a != 0
    if (!any(informative)) {
      grid <- seq(-4, 4, length.out = 33)
      w <- stats::dnorm(grid)
      w <- w / sum(w)
      estimates[i] <- sum(grid * w)
      errors[i] <- sqrt(sum((grid - estimates[i])^2 * w))
      next
    }
    a <- p$a[informative]
    b <- p$b[informative]
    answers <- as.numeric(x[i, informative])
    reversed <- a < 0
    answers[reversed] <- 1 - answers[reversed]
    it <- cbind(a = abs(a), b = b, c = 0, d = 1)
    estimates[i] <- catR::eapEst(it, answers, D = 1, priorDist = "norm",
                                 priorPar = c(0, 1), lower = -4, upper = 4,
                                 nqp = 33)
    errors[i] <- catR::eapSem(estimates[i], it, answers, D = 1,
                              priorDist = "norm", priorPar = c(0, 1),
                              lower = -4, upper = 4, nqp = 33)
    if (!is.finite(estimates[i]) || !is.finite(errors[i])) {
      stop("EAP scoring produced a non-finite result; check the item parameters and response pattern.")
    }
  }
  data.frame(person = person, theta = estimates, se = errors, row.names = NULL)
}

#' @noRd
score_2pl_responses <- function(responses) {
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

#' @noRd
score_2pl_parameters <- function(item_parameters) {
  if (!is.data.frame(item_parameters) ||
      !all(c("item", "a", "b") %in% names(item_parameters)) ||
      anyDuplicated(names(item_parameters)) || nrow(item_parameters) == 0L) {
    stop("item_parameters must be a nonempty data frame with unique item, a, and b columns.")
  }
  item <- as.character(item_parameters$item)
  if (anyNA(item) || any(!nzchar(item)) || anyDuplicated(item)) {
    stop("Item names must be unique and nonempty.")
  }
  a <- item_parameters$a
  b <- item_parameters$b
  if (!is.numeric(a) || is.complex(a) || !is.null(dim(a)) ||
      !is.numeric(b) || is.complex(b) || !is.null(dim(b)) ||
      any(!is.finite(a)) || any(!is.finite(b))) {
    stop("Item discriminations and difficulties must be finite numeric values.")
  }
  data.frame(item = item, a = a, b = b, row.names = NULL)
}
