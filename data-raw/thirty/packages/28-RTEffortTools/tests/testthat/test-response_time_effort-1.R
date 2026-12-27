test_that("response time effort recovers hand-calculated values", {
  times <- matrix(c(0.5, 10, 19.5, 10), nrow = 2, byrow = TRUE,
                  dimnames = list(c("s1", "s2"), c("i1", "i2")))
  result <- response_time_effort(times)

  # Both item means are 10, so both thresholds are 1.
  expect_equal(result$item_mean, c(i1 = 10, i2 = 10))
  expect_equal(result$threshold, c(i1 = 1, i2 = 1))
  expect_identical(unname(result$rapid_guess),
                   matrix(c(TRUE, FALSE, FALSE, FALSE), nrow = 2, byrow = TRUE))
  expect_equal(result$effort, c(s1 = 0.5, s2 = 1))
})

test_that("threshold equality is not flagged and missing times are excluded", {
  times <- matrix(c(1, 0, 19, 10, NA, NA), nrow = 3, byrow = TRUE,
                  dimnames = list(c("s1", "s2", "s3"), c("i1", "i2")))
  result <- response_time_effort(times)

  # Observed means are 10 and 5; 1 equals its threshold and 0 is below 0.5.
  expect_equal(result$item_mean, c(i1 = 10, i2 = 5))
  expect_equal(result$threshold, c(i1 = 1, i2 = 0.5))
  expect_identical(unname(result$rapid_guess),
                   matrix(c(FALSE, TRUE, FALSE, FALSE, NA, NA),
                          nrow = 3, byrow = TRUE))
  expect_equal(result$effort, c(s1 = 0.5, s2 = 1, s3 = NA_real_))
})
