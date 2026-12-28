test_that("CSN removes incomplete respondents", {
  set.seed(4441)
  n <- 600L
  p <- 6L
  theta <- rnorm(n)
  probabilities <- plogis(outer(theta, seq(-0.6, 0.6, length.out = p), "-"))
  responses <- matrix(rbinom(n * p, 1L, as.vector(probabilities)), nrow = n)
  responses[cbind(1:15, rep(1:5, each = 3))] <- NA
  complete <- responses[complete.cases(responses), , drop = FALSE]

  set.seed(4442)
  actual <- csn_unidim(responses, replications = 39L, permutation_fraction = 0.75)
  set.seed(4442)
  expected <- csn_unidim(complete, replications = 39L, permutation_fraction = 0.75)
  expect_equal(actual$n_used, 585L)
  expect_equal(actual$statistic, expected$statistic)
  expect_equal(actual$p_value, expected$p_value)
})
