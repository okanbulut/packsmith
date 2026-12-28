#' Reverse score selected items
#'
#' Reverse numeric item scores using specified minimum and maximum possible scores.
#' @param data A data frame containing numeric item responses.
#' @param items A character vector of item names to reverse.
#' @param minimum A numeric vector of minimum possible scores named by item.
#' @param maximum A numeric vector of maximum possible scores named by item.
#' @details The transformation is minimum plus maximum minus the response. It assumes equally spaced numeric categories and does not check whether observed responses fall within the specified range.
#' @return A data frame with the selected items reversed and other columns unchanged.
#' @examples
#' responses <- data.frame(a = c(1, 3, NA), b = c(2, 4, 1))
#' reverse_items(responses, c('a', 'b'), c(a = 1, b = 1), c(a = 5, b = 5))
#' @export
reverse_items <- function(data, items, minimum, maximum) {
  if (!is.data.frame(data) || anyDuplicated(names(data)) || anyNA(names(data)) ||
      any(!nzchar(names(data)))) {
    stop('data must be a data frame with unique, nonempty column names.')
  }
  if (!is.character(items) || !length(items) || anyNA(items) ||
      any(!nzchar(items)) || anyDuplicated(items) || any(!items %in% names(data))) {
    stop('items must contain unique names of existing columns.')
  }
  if (any(!vapply(data[items], function(x) is.numeric(x) && is.null(dim(x)), logical(1)))) {
    stop('Selected items must be numeric vectors.')
  }
  check_bounds <- function(x, label) {
    if (!is.numeric(x) || is.null(names(x)) || anyNA(names(x)) ||
        any(!nzchar(names(x))) || anyDuplicated(names(x)) ||
        any(!items %in% names(x)) || any(!is.finite(x[items]))) {
      stop(label, ' must have a finite numeric value named for each selected item.')
    }
  }
  check_bounds(minimum, 'minimum')
  check_bounds(maximum, 'maximum')
  if (any(minimum[items] > maximum[items])) stop('Each minimum must not exceed its maximum.')
  if (nrow(data)) {
    values <- as.matrix(data[items])
    reversed <- psych::reverse.code(rep(-1, length(items)), values,
                                    mini = unname(minimum[items]),
                                    maxi = unname(maximum[items]))
    if (!is.matrix(reversed) || !identical(dim(reversed), dim(values))) {
      stop('psych::reverse.code returned an unexpected result shape.')
    }
    for (j in seq_along(items)) data[[items[j]]] <- reversed[, j]
  }
  data
}
