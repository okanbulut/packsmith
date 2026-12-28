test_that("parallel analysis recovers three factors for binary and ordinal items", {
  set.seed(271828)
  n <- 1000L
  recovered <- matrix(NA_integer_, nrow = 3L, ncol = 2L,
                      dimnames = list(NULL, c("binary", "five_category")))

  for (replicate in seq_len(nrow(recovered))) {
    factors <- matrix(stats::rnorm(n * 3L), nrow = n)
    errors <- matrix(stats::rnorm(n * 9L), nrow = n)
    latent <- 0.9 * factors[, rep(seq_len(3L), each = 3L)] +
      sqrt(1 - 0.9^2) * errors
    binary <- 1L * (latent > 0)
    ordinal <- matrix(findInterval(latent, stats::qnorm(c(0.2, 0.4, 0.6, 0.8))),
                      nrow = n)

    recovered[replicate, "binary"] <- parallel_dimensions(
      binary, iterations = 10L, percentile = 0.95
    )$n_factors
    recovered[replicate, "five_category"] <- parallel_dimensions(
      ordinal, iterations = 10L, percentile = 0.95
    )$n_factors
  }

  expect_gt(sum(recovered[, "binary"] == 3L), nrow(recovered) / 2)
  expect_gt(sum(recovered[, "five_category"] == 3L), nrow(recovered) / 2)
})
