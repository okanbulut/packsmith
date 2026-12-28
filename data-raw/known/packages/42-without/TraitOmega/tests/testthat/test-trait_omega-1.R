test_that("trait omega recovers bifactor population values", {
  set.seed(1501)
  n <- 8000
  general <- stats::rnorm(n)
  specific <- matrix(stats::rnorm(n * 4), nrow = n)
  errors <- matrix(stats::rnorm(n * 16, sd = sqrt(0.59)), nrow = n)
  x <- errors + 0.5 * general + 0.4 * specific[, rep(1:4, each = 4)]
  colnames(x) <- paste0("item", 1:16)
  subscales <- split(colnames(x), rep(1:4, each = 4))
  names(subscales) <- paste0("scale", 1:4)

  # General variance = 8^2; specific variance = 4 * 1.6^2;
  # error variance = 16 * 0.59.
  truth <- c(64 / 83.68, 74.24 / 83.68)
  result <- trait_omega(x, subscales)
  estimate <- result[c("omega_hierarchical", "omega_total")]
  expect_lt(max(abs(unname(estimate) - truth)), 0.03)
})
