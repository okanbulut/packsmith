test_that("CSN rejection rates distinguish Rasch and multidimensional data", {
  set.seed(7241)
  n <- 800L
  p <- 8L
  runs <- 20L
  null_p <- alternative_p <- numeric(runs)
  for (run in seq_len(runs)) {
    theta <- rnorm(n)
    probabilities <- plogis(outer(theta, seq(-0.7, 0.7, length.out = p), "-"))
    rasch <- matrix(rbinom(n * p, 1L, as.vector(probabilities)), nrow = n)
    null_p[run] <- csn_unidim(rasch, replications = 39L,
                              permutation_fraction = 0.75)$p_value

    # Two independent group traits induce positive within-group covariance,
    # including within intermediate total-score strata.
    traits <- matrix(rbinom(n * 2L, 1L, 0.5), nrow = n)
    group <- rep(1:2, each = p / 2L)
    probabilities <- 0.04 + 0.92 * traits[, group, drop = FALSE]
    multidimensional <- matrix(rbinom(n * p, 1L, as.vector(probabilities)), nrow = n)
    alternative_p[run] <- csn_unidim(multidimensional, replications = 39L,
                                     permutation_fraction = 0.75)$p_value
  }
  # Allow a conservative test and Monte Carlo variation under the null.
  expect_lte(sum(null_p < 0.05), 4L)
  expect_gte(sum(alternative_p < 0.05), 13L)
})
