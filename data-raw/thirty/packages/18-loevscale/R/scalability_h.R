#' Loevinger Scalability Coefficients
#'
#' Calculate Loevinger's item and scale scalability coefficients for ordered
#' item responses using Mokken scale analysis.
#'
#' @param responses A numeric data frame or matrix with respondents in rows and
#'   at least two dichotomous or polytomous items in columns. Higher values
#'   should indicate more of the measured trait.
#' @return A list containing item_h, a named numeric vector of item
#'   coefficients, and scale_h, a single numeric scale coefficient.
#' @details Respondents with a missing response on any item are removed.
#'   Interpretation assumes ordered responses, unidimensionality, local
#'   independence, and monotonicity; these assumptions are not tested.
#' @examples
#' responses <- data.frame(
#'   item1 = sample(rep(c(0L, 1L), 30)),
#'   item2 = sample(rep(c(0L, 1L), 30)),
#'   item3 = sample(rep(c(0L, 1L), 30))
#' )
#' scalability_h(responses)
#' @export
scalability_h <- function(responses) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (ncol(responses) < 2L) {
    stop("responses must contain at least two item columns.")
  }
  if (is.data.frame(responses)) {
    numeric_columns <- vapply(responses, function(x) {
      is.numeric(x) && !is.complex(x) && is.null(dim(x))
    }, logical(1))
    if (!all(numeric_columns)) {
      stop("All item columns must contain numeric responses.")
    }
  } else if (!is.numeric(responses) || is.complex(responses)) {
    stop("responses must contain numeric responses.")
  }

  responses <- as.matrix(responses)
  responses <- responses[stats::complete.cases(responses), , drop = FALSE]
  if (nrow(responses) < 2L) {
    stop("At least two respondents with complete responses are required.")
  }
  if (any(!is.finite(responses))) {
    stop("Complete responses must contain only finite values.")
  }
  if (any(vapply(seq_len(ncol(responses)), function(i) {
    length(unique(responses[, i])) < 2L
  }, logical(1)))) {
    stop("Each item must have at least two distinct values among complete responses.")
  }

  item_names <- colnames(responses)
  if (is.null(item_names)) {
    item_names <- paste0("item", seq_len(ncol(responses)))
  } else {
    missing_names <- is.na(item_names) | !nzchar(item_names)
    item_names[missing_names] <- paste0("item", which(missing_names))
  }
  colnames(responses) <- item_names

  coefficients <- mokken::coefH(responses, se = FALSE, nice.output = FALSE)
  item_h <- as.numeric(coefficients$Hi)
  names(item_h) <- item_names
  list(item_h = item_h, scale_h = unname(as.numeric(coefficients$H)[1L]))
}
