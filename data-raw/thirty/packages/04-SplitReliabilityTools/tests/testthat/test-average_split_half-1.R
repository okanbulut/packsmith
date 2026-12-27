test_that("average corrected reliability recovers the three item splits", {
  u <- c(-1, -1, 1, 1)
  v <- c(-1, 1, -1, 1)
  w <- c(-1, 1, 1, -1)
  responses <- cbind(
    A = 2*u + sqrt(3)*v + sqrt(3)*w,
    B = 2*u + sqrt(3)*v - sqrt(3)*w,
    C = 2*u - sqrt(3)*v + sqrt(3)*w,
    D = 2*u - sqrt(3)*v - sqrt(3)*w
  )

  # u, v, and w are centered and mutually orthogonal, with equal sums
  # of squares. For AB|CD and AC|BD, r = (16 - 12)/(16 + 12) = 1/7,
  # so the Spearman-Brown correction is 1/4. For AD|BC, r = 1 and
  # the correction is 1. The average over the three distinct splits is 1/2.
  set.seed(104)
  result <- average_split_half(responses, n_splits = 15000)
  # Allow for random sampling of splits rather than exact enumeration.
  expect_equal(result$reliability, 0.5, tolerance = 0.02)
  expect_equal(result$n_splits, 15000)
})
