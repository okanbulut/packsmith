#' Screen response patterns
#'
#' Calculate longest identical-response runs and intra-individual response variability.
#' @param data A data frame containing numeric item responses.
#' @param items A character vector of items in presentation order.
#' @details Missing responses break runs. Variability is the sample standard deviation of answered items and assumes comparable numeric scales. Neither index alone establishes careless responding.
#' @return A data frame with row, n_answered, longest_run and irv. Longest run is NA for entirely missing rows; irv is NA for rows with fewer than two answers.
#' @examples
#' responses <- data.frame(a = c(1, 2, NA), b = c(1, NA, 3),
#'                         c = c(2, 2, NA))
#' screen_response_patterns(responses, c('a', 'b', 'c'))
#' @export
screen_response_patterns <- function(data, items) {
  if (!is.data.frame(data) || anyDuplicated(names(data)) || anyNA(names(data)) ||
      any(!nzchar(names(data)))) {
    stop('data must be a data frame with unique, nonempty column names.')
  }
  if (!is.character(items) || !length(items) || anyNA(items) ||
      any(!nzchar(items)) || anyDuplicated(items) || any(!items %in% names(data))) {
    stop('items must contain unique names of existing columns in presentation order.')
  }
  if (any(!vapply(data[items], function(x) is.numeric(x) && is.null(dim(x)), logical(1)))) {
    stop('Selected items must be numeric vectors.')
  }
  values <- as.matrix(data[items])
  if (any(!is.finite(values) & !is.na(values))) {
    stop('Selected items must not contain infinite responses.')
  }
  n <- nrow(data)
  answered <- rowSums(!is.na(values))
  longest <- rep(NA_integer_, n)
  for (i in which(answered > 0L)) {
    runs <- rle(values[i, ])
    longest[i] <- max(runs$lengths[!is.na(runs$values)])
  }
  variability <- rep(NA_real_, n)
  eligible <- which(answered >= 2L)
  if (length(eligible)) {
    result <- careless::irv(values[eligible, , drop = FALSE], na.rm = TRUE, split = FALSE)
    if (!is.numeric(result) || length(result) != length(eligible)) {
      stop('careless::irv returned an unexpected result; expected one numeric value per eligible row.')
    }
    variability[eligible] <- result
  }
  data.frame(row = seq_len(n), n_answered = answered, longest_run = longest,
             irv = variability, row.names = rownames(data))
}
