#' Count common action patterns
#'
#' Counts contiguous action patterns across independent respondent sequences,
#' ignoring the time between actions.
#'
#' @param sequences A list of character vectors, one ordered action sequence per respondent.
#' @param n Positive integer pattern lengths to count. Defaults to 1, 2, and 3.
#' @return A data frame with pattern length, a list-column of action patterns,
#'   occurrence counts, respondent counts, and respondent proportions, sorted
#'   by decreasing occurrences. Respondents with no observed actions are
#'   excluded from the proportion denominator.
#' @details An NA action breaks a sequence: patterns cannot contain or cross it.
#' @examples
#' sequences <- list(c("open", "edit", "open", "edit"),
#'                   c("open", NA_character_, "edit"))
#' common_patterns(sequences, n = 1:2)
#' @export
common_patterns <- function(sequences, n = 1:3) {
  if (!is.list(sequences) || is.data.frame(sequences) ||
      any(!vapply(sequences, function(x) is.character(x) && is.null(dim(x)), logical(1)))) {
    stop("sequences must be a list of character vectors, one per respondent.")
  }
  if (!is.numeric(n) || !length(n) || anyNA(n) || any(!is.finite(n)) ||
      any(n <= 0 | n != floor(n) | n > .Machine$integer.max)) {
    stop("n must contain one or more positive integer pattern lengths.")
  }
  n <- unique(as.integer(n))
  actions <- unique(unlist(sequences, use.names = FALSE))
  actions <- actions[!is.na(actions)]
  denominator <- sum(vapply(sequences, function(x) any(!is.na(x)), logical(1)))
  keys <- character()
  respondent_keys <- character()

  for (i in seq_along(sequences)) {
    x <- sequences[[i]]
    ids <- match(x, actions)
    for (size in n) {
      if (length(x) < size) next
      for (start in seq_len(length(x) - size + 1L)) {
        window <- ids[seq.int(start, length.out = size)]
        if (anyNA(window)) next
        key <- paste(c(size, window), collapse = ",")
        keys <- c(keys, key)
        respondent_keys <- c(respondent_keys, paste(i, key, sep = ":"))
      }
    }
  }

  if (!length(keys)) {
    return(data.frame(n = integer(), pattern = I(list()),
                      occurrences = integer(), respondents = integer(),
                      proportion = numeric()))
  }
  occurrences <- base::table(keys)
  respondents <- base::table(keys[!duplicated(respondent_keys)])
  pattern_keys <- names(occurrences)
  parts <- strsplit(pattern_keys, ",", fixed = TRUE)
  patterns <- lapply(parts, function(x) actions[as.integer(x[-1L])])
  result <- data.frame(
    n = vapply(parts, function(x) as.integer(x[1L]), integer(1)),
    pattern = I(patterns),
    occurrences = as.integer(occurrences),
    respondents = as.integer(respondents[pattern_keys]),
    proportion = as.integer(respondents[pattern_keys]) / denominator
  )
  result <- result[order(-result$occurrences), , drop = FALSE]
  rownames(result) <- NULL
  result
}
