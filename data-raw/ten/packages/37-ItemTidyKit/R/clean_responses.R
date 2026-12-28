#' Clean item responses
#'
#' Recode designated missing codes and audit responses outside allowed values.
#' @param data A data frame containing responses and optional other variables.
#' @param allowed A named list of allowed response values by item.
#' @param missing_codes An optional named list of missing-response codes by item.
#' @param invalid_to_na Whether to replace invalid responses with NA.
#' @details Missing codes take precedence over allowed values. Comparisons use R's usual matching rules. Audit values are represented as character strings, and reasons are missing_code or invalid.
#' @return A list containing the cleaned data frame and an audit data frame with row, item, value and reason columns.
#' @examples
#' responses <- data.frame(a = c(1, 9, 4, NA), b = c(2, 1, 8, 2))
#' clean_responses(responses, list(a = 1:3, b = 1:2),
#'                 list(a = 9), invalid_to_na = TRUE)
#' @export
clean_responses <- function(data, allowed, missing_codes = NULL, invalid_to_na = FALSE) {
  if (!is.data.frame(data) || anyDuplicated(names(data)) || anyNA(names(data)) ||
      any(!nzchar(names(data)))) {
    stop('data must be a data frame with unique, nonempty column names.')
  }
  check_codes <- function(x, label) {
    if (!is.list(x) || is.data.frame(x)) stop(label, ' must be a named list.')
    if (length(x) && (is.null(names(x)) || anyNA(names(x)) ||
                      any(!nzchar(names(x))) || anyDuplicated(names(x)))) {
      stop(label, ' must have unique, nonempty item names.')
    }
    if (any(!vapply(x, function(z) is.atomic(z) && is.null(dim(z)), logical(1)))) {
      stop(label, ' entries must be atomic vectors.')
    }
  }
  check_codes(allowed, 'allowed')
  if (is.null(missing_codes)) missing_codes <- list()
  check_codes(missing_codes, 'missing_codes')
  if (!is.logical(invalid_to_na) || length(invalid_to_na) != 1L || is.na(invalid_to_na)) {
    stop('invalid_to_na must be TRUE or FALSE.')
  }
  items <- union(names(allowed), names(missing_codes))
  if (any(!items %in% names(data))) stop('All named items must be columns of data.')
  if (any(!vapply(data[items], function(x) is.atomic(x) && is.null(dim(x)), logical(1)))) {
    stop('Checked item columns must be atomic vectors.')
  }
  audit_parts <- list()
  for (item in items) {
    x <- data[[item]]
    missing <- !is.na(x) & x %in% missing_codes[[item]]
    invalid <- rep(FALSE, length(x))
    if (item %in% names(allowed)) {
      invalid <- !is.na(x) & !missing & !(x %in% allowed[[item]])
    }
    flagged <- which(missing | invalid)
    if (length(flagged)) {
      audit_parts[[length(audit_parts) + 1L]] <- data.frame(
        row = flagged, item = rep(item, length(flagged)),
        value = as.character(x[flagged]),
        reason = ifelse(missing[flagged], 'missing_code', 'invalid'),
        stringsAsFactors = FALSE
      )
    }
    x[missing | (invalid & invalid_to_na)] <- NA
    data[[item]] <- x
  }
  audit <- data.frame(row = integer(), item = character(), value = character(),
                      reason = character(), stringsAsFactors = FALSE)
  if (length(audit_parts)) {
    audit <- do.call(rbind, audit_parts)
    audit <- audit[order(audit$row, match(audit$item, items)), , drop = FALSE]
    rownames(audit) <- NULL
  }
  list(data = data, audit = audit)
}
