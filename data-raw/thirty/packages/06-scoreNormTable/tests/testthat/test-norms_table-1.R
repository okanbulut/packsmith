test_that("norms_table recovers the hand-calculated norms", {
  result <- norms_table(c(1, 2, 2, 3))

  # Mean = 2 and sample SD = sqrt(2/3). Midpercentiles are
  # (number below + half the frequency) / 4 * 100.
  z <- c(-sqrt(3 / 2), 0, sqrt(3 / 2))
  expect_true(is.data.frame(result))
  expect_equal(result$raw_score, c(1, 2, 3))
  expect_equal(result$frequency, c(1, 2, 1))
  expect_equal(result$percentile_rank, c(12.5, 50, 87.5))
  expect_equal(result$z_score, z, tolerance = 1e-4)
  expect_equal(result$t_score, 50 + 10 * z, tolerance = 1e-3)
  expect_equal(result$stanine, c(3, 5, 7))
})
