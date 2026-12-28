#' Train a short-answer scorer
#'
#' Fits a linear support vector classifier to human-scored responses.
#' Training responses should represent future responses.
#' @param responses Character vector of responses to one item.
#' @param scores Numeric vector of human-assigned scores.
#' @param score_scale Increasing numeric vector of permitted scores. By default,
#'   the sorted scores in usable training pairs are used.
#' @param cost Positive support vector machine cost.
#' @return A list containing the classifier, score scale, vocabulary,
#'   preprocessing settings, and inclusion and exclusion counts.
#' @examples
#' scorer <- train_scorer(
#'   c("red apple", "red fruit", "blue sky", "blue ocean"),
#'   c(0, 0, 1, 1)
#' )
#' scorer$n_included
#' @export
train_scorer <- function(responses, scores, score_scale = NULL, cost = 1) {
  if (!is.character(responses) || !is.null(dim(responses)))
    stop("responses must be a character vector.")
  if (!is.numeric(scores) || !is.null(dim(scores)) || length(scores) != length(responses))
    stop("scores must be a numeric vector aligned with responses.")
  if (any(!is.finite(scores[!is.na(scores)])))
    stop("Non-missing scores must be finite.")
  if (!is.numeric(cost) || length(cost) != 1L || is.na(cost) || !is.finite(cost) || cost <= 0)
    stop("cost must be one positive finite number.")
  if (!is.null(score_scale)) {
    if (!is.numeric(score_scale) || !is.null(dim(score_scale)) || length(score_scale) == 0L ||
        any(!is.finite(score_scale)) || anyDuplicated(score_scale) || is.unsorted(score_scale, strictly = TRUE))
      stop("score_scale must be a nonempty, strictly increasing vector of finite numbers.")
    if (any(!scores[!is.na(scores)] %in% score_scale))
      stop("Every non-missing score must belong to score_scale.")
  }

  missing_pair <- is.na(responses) | is.na(scores)
  blank <- !missing_pair & grepl("^[[:space:]]*$", responses)
  candidates <- which(!missing_pair & !blank)
  if (length(candidates) == 0L)
    stop("No usable training responses remain after excluding missing and blank pairs.")

  settings <- list(what = "word", remove_punct = TRUE, keep_acronyms = FALSE)
  toks <- quanteda::tokens(unname(responses[candidates]), what = settings$what,
                           remove_punct = settings$remove_punct)
  toks <- quanteda::tokens_tolower(toks, keep_acronyms = settings$keep_acronyms)
  features <- quanteda::dfm(toks, tolower = FALSE)
  has_tokens <- tabulate(features@i[features@x != 0] + 1L, nbins = nrow(features)) > 0L
  no_tokens <- sum(!has_tokens)
  included <- candidates[has_tokens]
  if (length(included) == 0L || ncol(features) == 0L)
    stop("No usable training vocabulary remains after punctuation removal.")
  features <- features[has_tokens, , drop = FALSE]
  if (length(unique(scores[included])) < 2L)
    stop("At least two score categories must remain in usable training pairs.")
  if (is.null(score_scale)) score_scale <- sort(unique(scores[included]))

  observed_indices <- which(score_scale %in% scores[included])
  labels <- factor(match(scores[included], score_scale), levels = observed_indices)
  x <- methods::as(features, "dgCMatrix")
  model <- e1071::svm(x = x, y = labels, type = "C-classification",
                      kernel = "linear", cost = cost, scale = FALSE)
  exclusions <- c(missing_pair = sum(missing_pair), blank = sum(blank),
                  no_tokens = no_tokens)
  structure(list(classifier = model, score_scale = unname(score_scale),
                 vocabulary = colnames(features), settings = settings,
                 n_included = length(included), n_excluded = sum(exclusions),
                 exclusion_counts = exclusions), class = "short_answer_scorer")
}
