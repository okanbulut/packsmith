#' Raw Score Norms Table
#'
#' Create empirical percentile ranks and standardized scores for observed raw scores.
#'
#' @param scores Numeric vector of raw scores from the norm sample.
#' @return A data frame ordered by raw score, with columns raw_score, frequency,
#'   percentile_rank, z_score, t_score, and stanine.
#' @details Percentile ranks use midranks for ties and midpoint plotting positions.
#'   Z scores use the sample mean and standard deviation; T scores are a linear
#'   transformation of z scores. Stanines use conventional normal-distribution
#'   cutoffs, whose expected proportions assume approximately normal scores.
#'   Missing scores are removed.
#' @examples
#' norms_table(c(1, 2, 2, 3))
#' @export
norms_table <- function(scores) {
  if (!is.numeric(scores) || is.complex(scores) || !is.null(dim(scores))) {
    stop("scores must be a numeric vector.")
  }
  scores <- scores[!is.na(scores)]
  if (length(scores) < 2L) {
    stop("Provide at least two nonmissing scores.")
  }
  if (any(!is.finite(scores))) {
    stop("Remove infinite scores before calculating norms.")
  }

  score_sd <- stats::sd(scores)
  if (!is.finite(score_sd) || score_sd == 0) {
    stop("Scores must have a finite, nonzero standard deviation; rescale or check the data.")
  }

  raw <- sort(unique(scores))
  groups <- match(scores, raw)
  frequency <- tabulate(groups, nbins = length(raw))
  ranks <- base::rank(scores, ties.method = "average")
  percentile <- 100 * (ranks[match(raw, scores)] - 0.5) / length(scores)
  z <- (raw - mean(scores)) / score_sd
  if (any(!is.finite(z))) {
    stop("Standardized scores could not be calculated; rescale or check the data.")
  }
  cutoffs <- c(-1.75, -1.25, -0.75, -0.25, 0.25, 0.75, 1.25, 1.75)

  data.frame(
    raw_score = raw,
    frequency = frequency,
    percentile_rank = percentile,
    z_score = z,
    t_score = 50 + 10 * z,
    stanine = findInterval(z, cutoffs) + 1L,
    row.names = NULL
  )
}
