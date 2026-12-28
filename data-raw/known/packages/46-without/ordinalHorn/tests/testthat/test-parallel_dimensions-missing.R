test_that("missing responses are removed by respondent before analysis", {
  set.seed(314159)
  n <- 400L
  factors <- matrix(stats::rnorm(n * 3L), nrow = n)
  errors <- matrix(stats::rnorm(n * 9L), nrow = n)
  responses <- 1L * (0.85 * factors[, rep(seq_len(3L), each = 3L)] +
                       sqrt(1 - 0.85^2) * errors > 0)
  responses[c(2, 7, 19), 1] <- NA
  responses[c(7, 40, 81), 5] <- NA
  complete <- responses[stats::complete.cases(responses), , drop = FALSE]

  set.seed(12345)
  with_missing <- parallel_dimensions(responses, iterations = 10L, percentile = 0.95)
  set.seed(12345)
  manually_filtered <- parallel_dimensions(complete, iterations = 10L, percentile = 0.95)

  expect_equal(with_missing$n_complete, 395L)
  expect_equal(manually_filtered$n_complete, 395L)
  expect_equal(with_missing$n_factors, manually_filtered$n_factors)
  expect_equal(with_missing$observed_eigenvalues, manually_filtered$observed_eigenvalues,
               tolerance = 1e-10)
  expect_equal(with_missing$cutoff_eigenvalues, manually_filtered$cutoff_eigenvalues,
               tolerance = 1e-10)
})

test_that("analysis rejects insufficient complete data and a constant complete item", {
  set.seed(161803)
  responses <- matrix(stats::rbinom(120L * 4L, 1L, 0.5), ncol = 4L)

  too_few <- responses
  too_few[-1L, 2L] <- NA
  expect_error(parallel_dimensions(too_few, iterations = 10L))

  constant_after_removal <- responses
  constant_after_removal[, 1L] <- 0L
  constant_after_removal[1L, 1L] <- 1L
  constant_after_removal[1L, 2L] <- NA
  expect_error(parallel_dimensions(constant_after_removal, iterations = 10L))
})
