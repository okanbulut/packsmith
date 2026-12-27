test_that("agreement estimates and intervals match independent calculations", {
  # Rows and columns have equal margins of 5; there are 11 agreements
  # among 15 pairs. All four disagreements are one category apart.
  counts <- matrix(c(4, 1, 0, 1, 3, 1, 0, 1, 4), nrow = 3)
  cells <- expand.grid(i = 1:3, j = 1:3)
  idx <- rep(seq_len(nrow(cells)), as.vector(counts))
  categories <- c("1", "2", "3")
  ratings <- data.frame(
    r1 = factor(categories[cells$i[idx]], levels = categories),
    r2 = factor(categories[cells$j[idx]], levels = categories)
  )

  # Delta-method variance for kappa with estimated marginal probabilities.
  interval_reference <- function(weight_matrix, confidence) {
    p <- counts / sum(counts)
    margins1 <- rowSums(p)
    margins2 <- colSums(p)
    observed <- sum(weight_matrix * p)
    expected <- sum(weight_matrix * outer(margins1, margins2))
    estimate <- (observed - expected) / (1 - expected)
    margin_derivative <- outer(
      as.vector(weight_matrix %*% margins2),
      as.vector(t(weight_matrix) %*% margins1), "+"
    )
    influence <- (weight_matrix - (1 - estimate) * margin_derivative) /
      (1 - expected)
    variance <- (sum(p * influence^2) - sum(p * influence)^2) / sum(counts)
    estimate + c(-1, 1) * stats::qnorm((1 + confidence) / 2) * sqrt(variance)
  }

  distance <- abs(outer(1:3, 1:3, "-")) / 2
  unweighted <- diag(3)
  for (confidence in c(0.95, 0.90)) {
    for (weighting in c("linear", "quadratic")) {
      result <- rater_agreement(ratings, levels = categories,
                                weights = weighting, conf_level = confidence)
      expect_true(is.data.frame(result))
      expect_equal(nrow(result), 3L)
      expect_setequal(result$measure, c("percent_agreement", "kappa", "weighted_kappa"))
      result <- result[match(c("percent_agreement", "kappa", "weighted_kappa"),
                             result$measure), ]
      expect_equal(as.numeric(result$n), rep(15, 3))

      irr_weight <- if (weighting == "linear") "equal" else "squared"
      expect_equal(result$estimate[2],
                   irr::kappa2(ratings, weight = "unweighted")$value,
                   tolerance = 1e-8)
      expect_equal(result$estimate[3],
                   irr::kappa2(ratings, weight = irr_weight)$value,
                   tolerance = 1e-8)
      expect_equal(result$estimate[1], 100 * 11 / 15, tolerance = 1e-8)
      alpha <- 1 - confidence
      expect_equal(c(result$lower[1], result$upper[1]),
                   100 * c(stats::qbeta(alpha / 2, 11, 5),
                           stats::qbeta(1 - alpha / 2, 12, 4)),
                   tolerance = 1e-8)

      weighted <- 1 - if (weighting == "linear") distance else distance^2
      expect_equal(c(result$lower[2], result$upper[2]),
                   interval_reference(unweighted, confidence), tolerance = 1e-7)
      expect_equal(c(result$lower[3], result$upper[3]),
                   interval_reference(weighted, confidence), tolerance = 1e-7)
    }
  }
})
