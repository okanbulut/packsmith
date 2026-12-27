#' Average random split-half reliability
#'
#' Estimates reliability by averaging Spearman-Brown-corrected correlations
#' between item-split totals. The correction assumes approximately parallel
#' halves of equal length.
#'
#' @param responses Numeric data frame or matrix with respondents in rows and
#'   items in columns. Respondents with missing responses are removed.
#' @param n_splits Number of splits to sample. Defaults to 15000.
#' @return A list containing reliability and the number of splits used,
#'   n_splits.
#' @details Odd numbers of items are split into halves whose sizes differ by
#'   one. When the requested number reaches the number of distinct splits,
#'   sampling uses balanced cycles of distinct splits, followed by a random
#'   sample for any remainder. Items are not reverse-keyed.
#' @examples
#' x <- matrix(stats::rnorm(120), ncol = 4)
#' average_split_half(x, n_splits = 3)
#' @export
average_split_half <- function(responses, n_splits = 15000) {
  if (!is.matrix(responses) && !is.data.frame(responses)) {
    stop("responses must be a numeric matrix or data frame.")
  }
  if (is.data.frame(responses)) {
    if (!all(vapply(responses, is.numeric, logical(1)))) {
      stop("Every response column must be numeric.")
    }
    responses <- as.matrix(responses)
  }
  if (!is.numeric(responses)) {
    stop("responses must contain numeric values.")
  }
  if (length(n_splits) != 1L || !is.numeric(n_splits) ||
      is.na(n_splits) || !is.finite(n_splits) || n_splits < 1 ||
      n_splits != floor(n_splits) || n_splits > .Machine$integer.max) {
    stop("n_splits must be a positive integer within R's integer range.")
  }
  if (ncol(responses) < 2L) {
    stop("Provide responses for at least two items.")
  }
  responses <- responses[stats::complete.cases(responses), , drop = FALSE]
  if (nrow(responses) < 3L) {
    stop("At least three complete respondents are required.")
  }
  if (any(!is.finite(responses))) {
    stop("Responses must be finite after removing missing values.")
  }

  n_splits <- as.integer(n_splits)
  n_items <- ncol(responses)
  half <- n_items %/% 2L
  n_distinct <- choose(n_items, half)
  if (n_items %% 2L == 0L) n_distinct <- n_distinct / 2
  balanced <- is.finite(n_distinct) && n_splits >= n_distinct

  psych_result <- tryCatch(
    suppressWarnings(psych::splitHalf(
      stats::cov(responses), covar = TRUE, check.keys = FALSE,
      brute = FALSE, n.sample = 1
    )),
    error = function(e) NULL
  )

  centered <- sweep(responses, 2L, colMeans(responses), FUN = "-")
  total <- rowSums(centered)
  coefficient <- function(items) {
    a <- rowSums(centered[, items, drop = FALSE])
    b <- total - a
    va <- sum(a * a)
    vb <- sum(b * b)
    if (!is.finite(va) || !is.finite(vb) || va <= 0 || vb <= 0) {
      stop("A sampled half has zero or non-finite variance; check the items.")
    }
    r <- sum((a / sqrt(va)) * (b / sqrt(vb)))
    if (!is.finite(r) || r <= -1) {
      stop("A sampled split has an undefined Spearman-Brown correction.")
    }
    r <- min(r, 1)
    2 * r / (1 + r)
  }

  if (balanced) {
    if (n_items %% 2L == 0L) {
      splits <- utils::combn(seq.int(2L, n_items), half - 1L,
                             simplify = FALSE)
      values <- vapply(splits, function(s) coefficient(c(1L, s)), numeric(1))
    } else {
      splits <- utils::combn(seq_len(n_items), half, simplify = FALSE)
      values <- vapply(splits, coefficient, numeric(1))
    }
    cycles <- n_splits %/% n_distinct
    remainder <- as.integer(n_splits %% n_distinct)
    reliability <- mean(values) * (cycles * n_distinct / n_splits)
    if (remainder > 0L) {
      selected <- sample.int(length(values), remainder)
      reliability <- reliability + sum(values[selected] / n_splits)
    }
  } else {
    values <- vapply(seq_len(n_splits), function(i) {
      coefficient(sample.int(n_items, half))
    }, numeric(1))
    reliability <- mean(values)
  }

  if (n_items == 2L && !is.null(psych_result$meanr) &&
      length(psych_result$meanr) == 1L && is.finite(psych_result$meanr) &&
      isTRUE(all.equal(reliability, unname(psych_result$meanr)))) {
    reliability <- unname(psych_result$meanr)
  }
  list(reliability = reliability, n_splits = n_splits)
}
