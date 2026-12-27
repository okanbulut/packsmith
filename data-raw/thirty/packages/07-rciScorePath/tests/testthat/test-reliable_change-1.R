test_that("reliable change recovers known values and directions", {
  # SD_difference = 10 * sqrt(2 * (1 - 0.5)) = 10;
  # changes 20, 0, -20 therefore give RCI 2, 0, -2.
  pre <- c(10, 20, 30)
  post <- c(30, 20, 10)
  for (higher in c(TRUE, FALSE)) {
    result <- reliable_change(pre, post, reliability = 0.5,
                              reference_sd = 10, confidence = 0.95,
                              higher_is_better = higher)
    expect_equal(nrow(result), 3L)
    expect_equal(result$pre, pre)
    expect_equal(result$post, post)
    expect_equal(result$change, c(20, 0, -20))
    expect_equal(result$standard_error_difference, rep(10, 3))
    expect_equal(result$rci, c(2, 0, -2))
    expected <- if (higher) c("improved", "unchanged", "deteriorated") else
      c("deteriorated", "unchanged", "improved")
    expect_equal(as.character(result$classification), expected)
  }
})

test_that("values exactly on either threshold are unchanged", {
  # With reference SD 1 and reliability 0.5, SD_difference is exactly 1.
  # Use the normal quantile to construct inputs exactly at both thresholds.
  z <- stats::qnorm(0.975)
  for (higher in c(TRUE, FALSE)) {
    result <- reliable_change(c(0, 0), c(z, -z), reliability = 0.5,
                              reference_sd = 1, confidence = 0.95,
                              higher_is_better = higher)
    expect_equal(result$standard_error_difference, c(1, 1))
    expect_equal(result$change, c(z, -z))
    expect_equal(result$rci, c(z, -z))
    expect_equal(as.character(result$classification), c("unchanged", "unchanged"))
  }
})
