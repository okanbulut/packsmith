#' Classical Test Item Analysis
#'
#' Calculate item difficulty, corrected item–rest point-biserial correlation,
#' and extreme-group discrimination for binary responses.
#'
#' @param responses A numeric matrix or data frame with students in rows and
#'   at least two items in columns. Values must be 1, 0, or NA.
#' @param group_pct Fraction of eligible students in each extreme group;
#'   greater than 0 and at most 0.5. Defaults to 0.27.
#' @return A data frame with one row per item and columns item, n_answered,
#'   difficulty, n_correlation, item_rest_correlation, n_upper, n_lower,
#'   upper_proportion, lower_proportion, and discrimination.
#' @details Students are ranked by the proportion correct among their answered
#'   items, assuming these proportions are reasonably comparable across different
#'   numbers of answers. Ties are broken by input row order. The rest score is
#'   the mean of the answered items other than the item being analyzed. Each
#'   extreme group has at least one student when at least two are eligible.
#'   Counts for the extreme groups refer to students who answered that item.
#' @examples
#' responses <- matrix(sample(c(0, 1, NA), 40, replace = TRUE),
#'                     nrow = 10, ncol = 4)
#' item_analysis(responses)
#' @export
item_analysis <- function(responses, group_pct = 0.27) {
  if (is.data.frame(responses)) {
    numeric_columns <- vapply(responses, function(x) {
      typeof(x) %in% c("integer", "double") && is.null(dim(x))
    }, logical(1))
    if (!all(numeric_columns)) {
      stop("All response columns must be numeric vectors containing 0, 1, or NA.")
    }
    responses <- as.matrix(responses)
  } else if (!is.matrix(responses) ||
             !typeof(responses) %in% c("integer", "double")) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (ncol(responses) < 2L) {
    stop("responses must contain at least two item columns.")
  }
  if (any(!is.na(responses) & responses != 0 & responses != 1)) {
    stop("Response values must be 0, 1, or NA.")
  }
  if (length(group_pct) != 1L ||
      !typeof(group_pct) %in% c("integer", "double") ||
      !is.finite(group_pct) || group_pct <= 0 || group_pct > 0.5) {
    stop("group_pct must be a single number greater than 0 and at most 0.5.")
  }

  n_items <- ncol(responses)
  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- paste0("Item", seq_len(n_items))

  # Use unique internal names to preserve even duplicated input item names.
  internal_names <- paste0("Item", seq_len(n_items))
  difficulty_input <- responses
  colnames(difficulty_input) <- internal_names
  if (nrow(difficulty_input) == 0L) {
    difficulty_input <- matrix(NA_real_, nrow = 1L, ncol = n_items,
                               dimnames = list(NULL, internal_names))
  }
  difficulty_result <- mcqAnalysis::item_difficulty(
    difficulty_input, key = rep(1, n_items), na.rm = TRUE
  )
  positions <- match(internal_names, names(difficulty_result))
  if (!is.numeric(difficulty_result) || anyNA(positions)) {
    stop("mcqAnalysis::item_difficulty did not return a named numeric value for each item.")
  }
  difficulty <- unname(difficulty_result[positions])
  n_answered <- colSums(!is.na(responses))
  difficulty[n_answered == 0L] <- NA_real_

  answered_per_student <- rowSums(!is.na(responses))
  total_correct <- rowSums(responses, na.rm = TRUE)
  eligible <- which(answered_per_student > 0L)
  lower <- upper <- integer(0)
  if (length(eligible) >= 2L) {
    scores <- total_correct[eligible] / answered_per_student[eligible]
    ranked <- eligible[order(scores, eligible)]
    group_size <- max(1L, floor(group_pct * length(eligible)))
    lower <- head(ranked, group_size)
    upper <- tail(ranked, group_size)
  }

  n_correlation <- integer(n_items)
  correlations <- rep(NA_real_, n_items)
  n_upper <- n_lower <- integer(n_items)
  upper_proportion <- lower_proportion <- rep(NA_real_, n_items)

  for (j in seq_len(n_items)) {
    item <- responses[, j]
    pairs <- which(!is.na(item) & answered_per_student >= 2L)
    n_correlation[j] <- length(pairs)
    if (length(pairs) >= 2L) {
      item_values <- item[pairs]
      rest <- (total_correct[pairs] - item_values) /
        (answered_per_student[pairs] - 1L)
      if (length(unique(item_values)) > 1L && length(unique(rest)) > 1L) {
        correlations[j] <- stats::cor(item_values, rest)
      }
    }

    upper_values <- item[upper]
    lower_values <- item[lower]
    n_upper[j] <- sum(!is.na(upper_values))
    n_lower[j] <- sum(!is.na(lower_values))
    if (n_upper[j] > 0L) upper_proportion[j] <- mean(upper_values, na.rm = TRUE)
    if (n_lower[j] > 0L) lower_proportion[j] <- mean(lower_values, na.rm = TRUE)
  }

  data.frame(
    item = item_names,
    n_answered = n_answered,
    difficulty = difficulty,
    n_correlation = n_correlation,
    item_rest_correlation = correlations,
    n_upper = n_upper,
    n_lower = n_lower,
    upper_proportion = upper_proportion,
    lower_proportion = lower_proportion,
    discrimination = upper_proportion - lower_proportion,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}
