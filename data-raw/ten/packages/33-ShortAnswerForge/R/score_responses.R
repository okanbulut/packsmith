#' Score new short answers
#'
#' Applies a trained linear support vector classifier using its training
#' vocabulary and text preprocessing.
#' @param scorer A scorer returned by train_scorer.
#' @param responses Character vector of responses to the same item.
#' @return A data frame with response_id, predicted_score, and status. Status
#'   is scored, review_missing, review_blank, or review_no_vocabulary.
#' @examples
#' scorer <- train_scorer(
#'   c("red apple", "red fruit", "blue sky", "blue ocean"),
#'   c(0, 0, 1, 1)
#' )
#' score_responses(scorer, c("red fruit", "blue sky", NA, "unknown"))
#' @export
score_responses <- function(scorer, responses) {
  if (!inherits(scorer, "short_answer_scorer") ||
      !all(c("classifier", "score_scale", "vocabulary", "settings") %in% names(scorer)))
    stop("scorer must be a scorer returned by train_scorer.")
  if (!is.character(responses) || !is.null(dim(responses)))
    stop("responses must be a character vector.")
  n <- length(responses)
  result <- data.frame(response_id = seq_len(n), predicted_score = rep(NA_real_, n),
                       status = rep("review_no_vocabulary", n))
  missing <- is.na(responses)
  blank <- !missing & grepl("^[[:space:]]*$", responses)
  result$status[missing] <- "review_missing"
  result$status[blank] <- "review_blank"
  candidates <- which(!missing & !blank)
  if (length(candidates) == 0L) return(result)

  toks <- quanteda::tokens(unname(responses[candidates]), what = scorer$settings$what,
                           remove_punct = scorer$settings$remove_punct)
  toks <- quanteda::tokens_tolower(toks, keep_acronyms = scorer$settings$keep_acronyms)
  features <- quanteda::dfm(toks, tolower = FALSE)
  features <- quanteda::dfm_match(features, features = scorer$vocabulary)
  usable <- tabulate(features@i[features@x != 0] + 1L, nbins = nrow(features)) > 0L
  if (any(usable)) {
    x <- methods::as(features[usable, , drop = FALSE], "dgCMatrix")
    labels <- stats::predict(scorer$classifier, newdata = x)
    indices <- as.integer(as.character(labels))
    if (anyNA(indices) || any(indices < 1L | indices > length(scorer$score_scale)))
      stop("The classifier returned labels that do not match its score scale.")
    result$predicted_score[candidates[usable]] <- scorer$score_scale[indices]
    result$status[candidates[usable]] <- "scored"
  }
  result
}
