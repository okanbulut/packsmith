test_that("categorical CFA removes incomplete respondents", {
  set.seed(4203)
  n <- 900
  z <- stats::rnorm(n)
  x <- sapply(seq_len(6), function(j) as.integer(0.8 * z + 0.6 * stats::rnorm(n) > 0))
  colnames(x) <- paste0("item", seq_len(ncol(x)))
  x[1:7, 1] <- NA
  x[5:10, 3] <- NA
  clean <- x[stats::complete.cases(x), , drop = FALSE]

  actual <- one_factor_fit(x)
  expected <- one_factor_fit(clean)
  expect_equal(actual$n_complete, n - 10)
  expect_equal(expected$n_complete, n - 10)
  expect_equal(actual$fit, expected$fit, tolerance = 1e-8)
  expect_equal(actual$loadings, expected$loadings, tolerance = 1e-8)
})
