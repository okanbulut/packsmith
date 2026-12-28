#' Plot two-parameter logistic item curves
#'
#' Draws item characteristic curves on a shared ability scale using the
#' logistic metric without the 1.7 constant.
#'
#' @param item_parameters Data frame with item, a, and b columns.
#' @param theta Numeric vector of ability values at which to draw the curves.
#' @return Invisibly, a data frame with item, theta, and probability columns.
#' @examples
#' pars <- data.frame(item = c("A", "B"), a = c(1, 1.5), b = c(-1, 0.5))
#' curves <- plot_item_curves(pars, theta = seq(-3, 3, length.out = 21))
#' @export
plot_item_curves <- function(item_parameters, theta = seq(-4, 4, length.out = 101)) {
  p <- plot_2pl_parameters(item_parameters)
  if (!is.numeric(theta) || is.complex(theta) || !is.null(dim(theta)) ||
      length(theta) == 0L || any(!is.finite(theta))) {
    stop("theta must be a nonempty numeric vector of finite ability values.")
  }
  probs <- vapply(seq_len(nrow(p)), function(i) {
    stats::plogis(p$a[i] * (theta - p$b[i]))
  }, numeric(length(theta)))
  probs <- matrix(probs, nrow = length(theta), ncol = nrow(p))
  graphics::matplot(theta, probs, type = "l", lty = 1, col = seq_len(nrow(p)),
                    xlab = "Ability", ylab = "Probability of a correct response",
                    ylim = c(0, 1))
  graphics::legend("topleft", legend = p$item, col = seq_len(nrow(p)),
                   lty = 1, bty = "n")
  invisible(data.frame(item = rep(p$item, each = length(theta)),
                       theta = rep(theta, times = nrow(p)),
                       probability = as.vector(probs), row.names = NULL))
}

#' @noRd
plot_2pl_parameters <- function(item_parameters) {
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
