test_that("trait omega handles missing responses and rejects an unobserved item", {
  set.seed(1502)
  n <- 8000
  general <- stats::rnorm(n)
  specific <- matrix(stats::rnorm(n * 4), nrow = n)
  errors <- matrix(stats::rnorm(n * 16, sd = sqrt(0.59)), nrow = n)
  x <- errors + 0.5 * general + 0.4 * specific[, rep(1:4, each = 4)]
  colnames(x) <- paste0("item", 1:16)
  subscales <- split(colnames(x), rep(1:4, each = 4))
  names(subscales) <- paste0("scale", 1:4)

  # Missingness depends on observed item 1; no respondent is complete.
  x[x[, 1] > 0, 5] <- NA_real_
  x[x[, 1] <= 0, 9] <- NA_real_
  result <- trait_omega(x, subscales)
  keys <- c("omega_hierarchical", "omega_total")
  truth <- c(64 / 83.68, 74.24 / 83.68)
  expect_lt(max(abs(unname(result[keys]) - truth)), 0.03)

  # An entirely unobserved respondent must not affect the fit.
  with_empty_row <- rbind(x, rep(NA_real_, ncol(x)))
  result_with_empty_row <- trait_omega(with_empty_row, subscales)
  expect_lt(max(abs(unname(result_with_empty_row[keys] - result[keys]))), 1e-6)

  # An entirely unobserved item must cause an error.
  x[, 1] <- NA_real_
  expect_error(trait_omega(x, subscales))
})
