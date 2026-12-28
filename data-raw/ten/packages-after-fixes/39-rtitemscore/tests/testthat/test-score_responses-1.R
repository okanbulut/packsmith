test_that("example response scores match the hand calculation", {
  accuracy <- rbind(c(1, 0), c(1, 1))
  response_time <- rbind(c(2, 3), c(4, 2))
  # Elementwise: 1/2, 0/3, 1/4, and 1/2.
  expected <- rbind(c(0.5, 0), c(0.25, 0.5))
  expect_equal(score_responses(accuracy, response_time), expected)
})

test_that("missing inputs affect only their corresponding scores", {
  accuracy <- rbind(c(NA_real_, 0), c(1, 1))
  response_time <- rbind(c(2, 3), c(NA_real_, 2))
  # The observed pairs give 0/3 = 0 and 1/2 = 0.5.
  expected <- rbind(c(NA_real_, 0), c(NA_real_, 0.5))
  expect_equal(score_responses(accuracy, response_time), expected)
})
