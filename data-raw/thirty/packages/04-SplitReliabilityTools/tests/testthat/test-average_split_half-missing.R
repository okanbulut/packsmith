test_that("incomplete respondents are removed before analysis", {
  set.seed(205)
  responses <- matrix(rnorm(120), nrow = 30, ncol = 4)
  responses[2, 1] <- NA_real_
  responses[7, 3] <- NA_real_
  complete <- responses[complete.cases(responses), , drop = FALSE]

  set.seed(206)
  actual <- average_split_half(responses, n_splits = 1000)
  set.seed(206)
  expected <- average_split_half(complete, n_splits = 1000)
  expect_equal(actual$reliability, expected$reliability)
  expect_equal(actual$n_splits, expected$n_splits)
})

test_that("too few complete respondents produce an error", {
  set.seed(207)
  responses <- matrix(rnorm(120), nrow = 30, ncol = 4)
  responses[2:30, 1] <- NA_real_
  expect_error(average_split_half(responses, n_splits = 100))
})
