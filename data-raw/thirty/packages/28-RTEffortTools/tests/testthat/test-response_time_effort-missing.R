test_that("missing times are excluded and all-missing margins remain NA", {
  times <- data.frame(i1 = c(0.5, 19.5, NA, NA),
                      i2 = c(10, 10, NA, NA),
                      i3 = c(NA, 4, 0, NA),
                      i4 = c(NA_real_, NA_real_, NA_real_, NA_real_),
                      row.names = c("s1", "s2", "s3", "s4"))
  result <- response_time_effort(times)

  # Observed item means are 10, 10 and 2; i4 has no observations.
  expect_equal(result$item_mean, c(i1 = 10, i2 = 10, i3 = 2, i4 = NA_real_))
  expect_equal(result$threshold, c(i1 = 1, i2 = 1, i3 = 0.2, i4 = NA_real_))
  expect_identical(unname(result$rapid_guess),
                   matrix(c(TRUE, FALSE, NA, NA,
                            FALSE, FALSE, FALSE, NA,
                            NA, NA, TRUE, NA,
                            NA, NA, NA, NA), nrow = 4, byrow = TRUE))
  # The observed unflagged proportions are 1/2, 3/3 and 0/1.
  expect_equal(result$effort, c(s1 = 0.5, s2 = 1, s3 = 0, s4 = NA_real_))
})
