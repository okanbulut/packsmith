test_that('missing and non-finite inputs are rejected', {
  bank <- data.frame(a = c(1, 1.2), b = c(-0.5, 0.5), c = c(0, 0.1), d = c(1, 0.9))
  for (column in names(bank)) {
    for (bad in c(NA_real_, NaN, Inf, -Inf)) {
      invalid_bank <- bank
      invalid_bank[[column]][1] <- bad
      set.seed(83)
      expect_error(simulate_cat_accuracy(invalid_bank, c(-0.5, 0.5), 1L))
    }
  }
  for (bad in c(NA_real_, NaN, Inf, -Inf)) {
    set.seed(83)
    expect_error(simulate_cat_accuracy(bank, c(0, bad), 1L))
  }
})

test_that('summary uses only finite final estimates', {
  bank <- data.frame(a = c(1, 1.2), b = c(-0.5, 0.5), c = c(0, 0.1), d = c(1, 0.9))
  set.seed(84)
  result <- simulate_cat_accuracy(bank, c(-0.5, 0, 0.5), 2L)
  ex <- result$examinees
  valid <- is.finite(ex$estimated_ability)
  errors <- ex$estimated_ability[valid] - ex$true_ability[valid]
  expect_equal(as.numeric(result$summary$n_total), 3)
  expect_equal(as.numeric(result$summary$n_valid), as.numeric(sum(valid)))
  if (length(errors)) {
    expect_equal(result$summary$bias, mean(errors), tolerance = 1e-10)
    expect_equal(result$summary$rmse, sqrt(mean(errors^2)), tolerance = 1e-10)
  } else {
    expect_true(is.na(result$summary$bias))
    expect_true(is.na(result$summary$rmse))
  }
  # The public inputs do not provide a way to force a non-finite final estimate.
})
