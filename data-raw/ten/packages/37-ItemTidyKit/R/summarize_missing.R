#' Summarize missing responses
#'
#' Count missing responses and calculate percentages by item and respondent.
#' @param data A data frame containing item responses.
#' @param items A character vector naming the items to summarize.
#' @details Item percentages use all rows as the denominator; respondent percentages use the selected items. An item percentage is NA when there are no rows.
#' @return A list containing items and respondents data frames. Each contains n_missing and pct_missing, alongside item names or row numbers respectively.
#' @examples
#' responses <- data.frame(a = c(1, NA, 2), b = c(NA, 1, 2))
#' summarize_missing(responses, c('a', 'b'))
#' @export
summarize_missing <- function(data, items) {
  if (!is.data.frame(data) || anyDuplicated(names(data)) || anyNA(names(data)) ||
      any(!nzchar(names(data)))) {
    stop('data must be a data frame with unique, nonempty column names.')
  }
  if (!is.character(items) || !length(items) || anyNA(items) ||
      any(!nzchar(items)) || anyDuplicated(items) || any(!items %in% names(data))) {
    stop('items must contain unique names of existing columns.')
  }
  if (any(!vapply(data[items], function(x) is.atomic(x) && is.null(dim(x)), logical(1)))) {
    stop('Selected item columns must be atomic vectors.')
  }
  n <- nrow(data)
  if (!n) {
    return(list(
      items = data.frame(item = items, n_missing = integer(length(items)),
                         pct_missing = rep(NA_real_, length(items))),
      respondents = data.frame(row = integer(), n_missing = integer(), pct_missing = numeric())
    ))
  }
  selected <- as.data.frame(data[items])
  item_summary <- naniar::miss_var_summary(selected, order = FALSE)
  case_summary <- naniar::miss_case_summary(selected, order = FALSE)
  if (!all(c('variable', 'n_miss') %in% names(item_summary))) {
    stop('naniar::miss_var_summary did not return variable and n_miss columns.')
  }
  if (!all(c('case', 'n_miss') %in% names(case_summary))) {
    stop('naniar::miss_case_summary did not return case and n_miss columns.')
  }
  item_index <- match(items, item_summary$variable)
  case_index <- match(seq_len(n), case_summary$case)
  if (anyNA(item_index) || anyNA(case_index) ||
      nrow(item_summary) != length(items) || nrow(case_summary) != n) {
    stop('naniar summaries did not return one result per selected item and row.')
  }
  item_counts <- item_summary$n_miss[item_index]
  case_counts <- case_summary$n_miss[case_index]
  list(
    items = data.frame(item = items, n_missing = item_counts,
                       pct_missing = 100 * item_counts / n),
    respondents = data.frame(row = seq_len(n), n_missing = case_counts,
                             pct_missing = 100 * case_counts / length(items),
                             row.names = rownames(data))
  )
}
