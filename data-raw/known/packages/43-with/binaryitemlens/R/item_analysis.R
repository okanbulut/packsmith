#' Classical analysis of binary test items
#'
#' Calculates item difficulty, corrected item–rest correlations, and
#' high-minus-low group differences for binary responses.
#'
#' @param responses A matrix or data frame with students in rows and at least
#'   two items in columns. Entries must be 0, 1, or missing.
#' @param group_share A number strictly between 0 and 0.5 specifying the
#'   share of ranked students initially selected for each extreme group.
#' @return A data frame with one row per item and columns item, n_answered,
#'   difficulty, n_correlation, item_rest_correlation, n_low, n_high,
#'   low_proportion, high_proportion, and high_minus_low. Group counts include
#'   only students who answered the item.
#' @details Difficulty is the proportion correct among observed responses.
#'   The corrected correlation uses students who answered the item and at
#'   least one other item, and sums their observed answers to the other items.
#'   It is missing when the correlation is undefined. Students with no observed
#'   responses are excluded from group ranking. Ranking uses observed total
#'   scores and assumes they are sufficiently comparable across students even
#'   when the numbers of answered items differ. Each group initially contains
#'   the ceiling of the requested share times the number ranked; all students
#'   tied at its boundary are included. Groups may overlap. Missing answers
#'   are excluded from group proportions, which are missing when no group
#'   member answered the item.
#' @examples
#' responses <- matrix(sample(c(0, 1, NA), 60, replace = TRUE),
#'                     nrow = 15, ncol = 4)
#' colnames(responses) <- paste0("Item", 1:4)
#' item_analysis(responses, group_share = 0.27)
#' @export
item_analysis <- function(responses, group_share) {
  if (missing(group_share) || length(group_share) != 1L ||
      !is.numeric(group_share) || is.complex(group_share) ||
      is.na(group_share) || !is.finite(group_share) ||
      group_share <= 0 || group_share >= 0.5) {
    stop("group_share must be one number strictly between 0 and 0.5.")
  }
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a matrix or data frame.")
  }
  if (ncol(responses) < 2L) {
    stop("responses must contain at least two item columns.")
  }
  if (is.data.frame(responses)) {
    valid_columns <- vapply(responses, function(x) {
      (is.numeric(x) || is.logical(x)) && !is.complex(x) &&
        is.null(dim(x))
    }, logical(1))
    if (!all(valid_columns)) {
      stop("Each response column must contain numeric or logical 0, 1, or NA values.")
    }
    responses <- as.matrix(responses)
  } else if ((!is.numeric(responses) && !is.logical(responses)) ||
             is.complex(responses)) {
    stop("responses must contain numeric or logical 0, 1, or NA values.")
  }
  if (any(!is.na(responses) & responses != 0 & responses != 1)) {
    stop("responses may contain only 0, 1, or NA.")
  }

  n_items <- ncol(responses)
  item_names <- colnames(responses)
  if (is.null(item_names)) item_names <- rep("", n_items)
  unnamed <- is.na(item_names) | item_names == ""
  item_names[unnamed] <- paste0("Item", which(unnamed))

  observed <- !is.na(responses)
  n_answered <- colSums(observed)
  n_observed <- rowSums(observed)
  totals <- rowSums(responses, na.rm = TRUE)
  difficulty <- rep(NA_real_, n_items)
  eligible <- which(n_answered > 0L)
  if (length(eligible) > 0L) {
    input <- responses[n_observed > 0L, eligible, drop = FALSE]
    input_names <- paste0("item_", eligible)
    colnames(input) <- input_names
    values <- mcqAnalysis::item_difficulty(
      input, key = rep(1, length(eligible)), na.rm = TRUE
    )
    if (is.null(names(values)) || !all(input_names %in% names(values))) {
      stop("mcqAnalysis::item_difficulty did not return the expected named item results.")
    }
    difficulty[eligible] <- unname(values[input_names])
  }

  n_correlation <- integer(n_items)
  correlations <- rep(NA_real_, n_items)
  n_low <- n_high <- integer(n_items)
  low_proportion <- high_proportion <- rep(NA_real_, n_items)
  low_group <- high_group <- rep(FALSE, nrow(responses))
  ranked <- which(n_observed > 0L)
  if (length(ranked) > 0L) {
    group_size <- ceiling(group_share * length(ranked))
    ordered_scores <- sort(totals[ranked])
    low_boundary <- ordered_scores[group_size]
    high_boundary <- ordered_scores[length(ranked) - group_size + 1L]
    low_group[ranked] <- totals[ranked] <= low_boundary
    high_group[ranked] <- totals[ranked] >= high_boundary
  }

  for (j in seq_len(n_items)) {
    usable <- observed[, j] & n_observed > 1L
    n_correlation[j] <- sum(usable)
    if (n_correlation[j] >= 2L) {
      item_score <- responses[usable, j]
      rest_score <- totals[usable] - item_score
      if (length(unique(item_score)) > 1L &&
          length(unique(rest_score)) > 1L) {
        correlations[j] <- stats::cor(item_score, rest_score)
      }
    }
    low_answered <- low_group & observed[, j]
    high_answered <- high_group & observed[, j]
    n_low[j] <- sum(low_answered)
    n_high[j] <- sum(high_answered)
    if (n_low[j] > 0L) {
      low_proportion[j] <- mean(responses[low_answered, j])
    }
    if (n_high[j] > 0L) {
      high_proportion[j] <- mean(responses[high_answered, j])
    }
  }

  data.frame(
    item = item_names,
    n_answered = unname(n_answered),
    difficulty = difficulty,
    n_correlation = n_correlation,
    item_rest_correlation = correlations,
    n_low = n_low,
    n_high = n_high,
    low_proportion = low_proportion,
    high_proportion = high_proportion,
    high_minus_low = high_proportion - low_proportion,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}
