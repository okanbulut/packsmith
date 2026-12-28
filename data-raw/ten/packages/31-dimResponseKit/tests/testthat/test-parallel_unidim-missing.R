test_that("parallel analysis removes incomplete respondents", {
  set.seed(3331)
  n <- 600L
  p <- 6L
  theta <- rnorm(n)
  probabilities <- plogis(outer(theta, seq(-0.6, 0.6, length.out = p), "-"))
  responses <- matrix(rbinom(n * p, 1L, as.vector(probabilities)), nrow = n)
  responses[cbind(1:15, rep(1:5, each = 3))] <- NA
  complete <- responses[complete.cases(responses), , drop = FALSE]

  set.seed(3332)
  actual <- parallel_unidim(responses, iterations = 9L, quantile = 0.95)
  set.seed(3332)
  expected <- parallel_unidim(complete, iterations = 9L, quantile = 0.95)
  expect_equal(actual$n_used, 585L)
  expect_equal(actual$observed_eigenvalues, expected$observed_eigenvalues)
  expect_equal(actual$reference_eigenvalues, expected$reference_eigenvalues)
  expect_equal(actual$n_factors, expected$n_factors)
})
