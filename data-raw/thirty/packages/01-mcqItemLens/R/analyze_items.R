#' Analyze multiple-choice test items
#'
#' Calculate classical item difficulty, upper-lower discrimination, corrected
#' point-biserial correlations, and flags for weak items.
#'
#' @param responses A matrix or data frame with respondents in rows and items
#'   in columns. Entries are selected answer options.
#' @param key A vector of correct answers in item order.
#' @param group_pct Proportion of respondents in each extreme-score group;
#'   greater than zero and at most 0.5.
#' @param difficulty_range Lower and upper acceptable difficulty limits,
#'   inclusive, between zero and one.
#' @param min_discrimination Minimum acceptable upper-lower discrimination.
#' @param min_point_biserial Minimum acceptable corrected point-biserial.
#' @return A data frame with columns item, n, difficulty, upper_lower,
#'   point_biserial, and weak. A weak flag is missing when no available measure
#'   triggers a flag and at least one required measure is undefined.
#' @details Respondents missing any response are removed from all calculations.
#'   Items have equal weight. Extreme-group selection and ties are handled by
#'   mcqAnalysis. The point-biserial correlates each item with the sum of the
#'   other item scores.
#' @examples
#' responses <- matrix(sample(c("A", "B", "C"), 120, replace = TRUE),
#'                     nrow = 30, ncol = 4)
#' analyze_items(responses, c("A", "B", "C", "A"))
#' @export
analyze_items <- function(responses, key, group_pct = 0.27,
                          difficulty_range = c(0.2, 0.9),
                          min_discrimination = 0.2,
                          min_point_biserial = 0.2) {
  if (!(is.matrix(responses) || is.data.frame(responses)) ||
      ncol(responses) == 0L) {
    stop("responses must be a matrix or data frame with at least one item.")
  }
  if (is.data.frame(responses)) {
    if (any(!vapply(responses, is.atomic, logical(1))) ||
        any(vapply(responses, function(x) !is.null(dim(x)), logical(1)))) {
      stop("Each response column must be an atomic vector of answer options.")
    }
  } else if (!is.atomic(responses)) {
    stop("responses must contain atomic answer options.")
  }
  if (!is.atomic(key) || !is.null(dim(key)) ||
      length(key) != ncol(responses) || anyNA(key)) {
    stop("key must contain one non-missing answer for each item.")
  }
  if (!is.numeric(group_pct) || length(group_pct) != 1L ||
      !is.finite(group_pct) || group_pct <= 0 || group_pct > 0.5) {
    stop("group_pct must be a finite number greater than 0 and at most 0.5.")
  }
  if (!is.numeric(difficulty_range) || length(difficulty_range) != 2L ||
      any(!is.finite(difficulty_range)) || difficulty_range[1L] < 0 ||
      difficulty_range[2L] > 1 || difficulty_range[1L] > difficulty_range[2L]) {
    stop("difficulty_range must contain ordered limits between 0 and 1.")
  }
  if (!is.numeric(min_discrimination) || length(min_discrimination) != 1L ||
      !is.finite(min_discrimination)) {
    stop("min_discrimination must be one finite number.")
  }
  if (!is.numeric(min_point_biserial) || length(min_point_biserial) != 1L ||
      !is.finite(min_point_biserial)) {
    stop("min_point_biserial must be one finite number.")
  }

  p <- ncol(responses)
  items <- colnames(responses)
  if (is.null(items)) items <- rep("", p)
  unnamed <- is.na(items) | !nzchar(items)
  items[unnamed] <- paste0("Item", which(unnamed))

  complete <- responses[stats::complete.cases(responses), , drop = FALSE]
  n <- nrow(complete)
  difficulty <- upper_lower <- point_biserial <- rep(NA_real_, p)

  if (n > 0L) {
    answers <- do.call(cbind, lapply(seq_len(p), function(j) {
      as.character(complete[, j])
    }))
    colnames(answers) <- items
    rownames(answers) <- rownames(complete)
    answer_key <- as.character(key)
    scores <- matrix(FALSE, nrow = n, ncol = p, dimnames = dimnames(answers))
    for (j in seq_len(p)) scores[, j] <- answers[, j] == answer_key[j]
    difficulty <- colMeans(scores)

    upper_lower <- tryCatch(
      as.numeric(mcqAnalysis::item_discrimination(
        answers, answer_key, method = "discrimination_index", group_pct = group_pct
      )),
      error = function(e) {
        warning("Upper-lower discrimination could not be calculated: ",
                conditionMessage(e), call. = FALSE)
        rep(NA_real_, p)
      }
    )
    if (length(upper_lower) != p) {
      stop("item_discrimination did not return one value per item.")
    }
    upper_lower[!is.finite(upper_lower)] <- NA_real_

    total <- rowSums(scores)
    for (j in seq_len(p)) {
      item_score <- as.integer(scores[, j])
      rest <- total - item_score
      if (n >= 2L && length(unique(item_score)) == 2L &&
          length(unique(rest)) > 1L) {
        point_biserial[j] <- ltm::biserial.cor(rest, item_score, level = 2)
      }
    }
    point_biserial[!is.finite(point_biserial)] <- NA_real_
  }

  weak <- difficulty < difficulty_range[1L] | difficulty > difficulty_range[2L] |
    upper_lower < min_discrimination | point_biserial < min_point_biserial
  data.frame(item = items, n = rep(n, p), difficulty = difficulty,
             upper_lower = upper_lower, point_biserial = point_biserial,
             weak = weak, row.names = NULL, stringsAsFactors = FALSE)
}
