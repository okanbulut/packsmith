test_that("norms_table removes NA and NaN before calculation", {
  clean <- norms_table(c(1, 2, 2, 3))
  with_missing <- norms_table(c(NA, 1, NaN, 2, 2, NA, 3))

  expect_equal(with_missing, clean)
  expect_equal(with_missing$raw_score, c(1, 2, 3))
  expect_equal(with_missing$frequency, c(1, 2, 1))
  expect_equal(with_missing$percentile_rank, c(12.5, 50, 87.5))
})

test_that("norms_table rejects invalid samples after missing values are removed", {
  expect_error(norms_table(c(NA_real_, NaN)))
  expect_error(norms_table(c(NA, 4)))
  expect_error(norms_table(c(4, NA, 4)))
  expect_error(norms_table(c(1, 2, NA, Inf)))
  expect_error(norms_table(c(1, 2, NA, -Inf)))
})
