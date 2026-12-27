#' Rudner Cut Score Classification Accuracy
#'
#' Estimates mean correct-classification probability using Rudner's method,
#' assuming a normal ability distribution around each estimate. Estimates at
#' the cut score are assigned to the higher category.
#'
#' @param ability Numeric vector of ability estimates.
#' @param se Numeric vector of nonnegative standard errors, one per estimate.
#' @param cut_score Single finite numeric cut score on the ability scale.
#' @return A named numeric vector of length one, accuracy, giving the mean
#'   correct-classification probability across complete pairs.
#' @examples
#' ability <- stats::rnorm(10)
#' se <- c(0, rep(0.3, 9))
#' rudner_accuracy(ability, se, cut_score = 0)
#' @export
rudner_accuracy <- function(ability, se, cut_score) {
  if (!is.numeric(ability) || !is.null(dim(ability))) {
    stop("ability must be a numeric vector.")
  }
  if (!is.numeric(se) || !is.null(dim(se))) {
    stop("se must be a numeric vector.")
  }
  if (length(ability) != length(se)) {
    stop("ability and se must have the same length.")
  }
  if (!is.numeric(cut_score) || !is.null(dim(cut_score)) ||
      length(cut_score) != 1L || !is.finite(cut_score)) {
    stop("cut_score must be a single finite numeric value.")
  }

  complete <- !is.na(ability) & !is.na(se)
  if (any(!complete)) {
    warning("Pairs with missing ability or se were excluded.", call. = FALSE)
  }
  ability <- ability[complete]
  se <- se[complete]
  if (length(ability) == 0L) {
    stop("At least one complete ability and se pair is required.")
  }
  if (any(!is.finite(ability))) {
    stop("Complete ability estimates must be finite.")
  }
  if (any(!is.finite(se)) || any(se < 0)) {
    stop("Standard errors in complete pairs must be finite and nonnegative.")
  }

  positive <- se > 0
  probabilities <- rep(1, length(se))
  if (any(positive)) {
    result <- irtQ::cac_rud(
      cutscore = cut_score,
      theta = ability[positive],
      se = se[positive]
    )
    probabilities[positive] <- result$conditional$accuracy
  }
  c(accuracy = mean(probabilities))
}
