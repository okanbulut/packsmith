test_that("parallel analysis removes incomplete respondents", {
  set.seed(4201)
  n <- 900
  z <- stats::rnorm(n)
  x <- sapply(seq_len(6), function(j) as.integer(0.8 * z + 0.6 * stats::rnorm(n) > 0))
  colnames(x) <- paste0("item", seq_len(ncol(x)))
  x[1:7, 1] <- NA
  x[5:10, 3] <- NA
  clean <- x[stats::complete.cases(x), , drop = FALSE]

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  set.seed(4202)
  actual <- parallel_dimensions(x, iterations = 10)
  set.seed(4202)
  expected <- parallel_dimensions(clean, iterations = 10)

  expect_equal(actual$n_complete, n - 10)
  expect_equal(expected$n_complete, n - 10)
  expect_equal(actual$n_factors, expected$n_factors)
  expect_equal(actual$observed_eigenvalues, expected$observed_eigenvalues, tolerance = 1e-8)
})
