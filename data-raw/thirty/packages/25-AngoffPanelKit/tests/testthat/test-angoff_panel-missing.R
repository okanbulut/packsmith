test_that("missing ratings are excluded separately for the cut and agreement", {
  ratings <- rbind(
    c(0.2, 0.4, 0.6, NA),
    c(0.4, 0.6, 0.8, 0.2),
    c(0.3, 0.5, 0.7, 0.4),
    c(NA, NA, NA, 0.6)
  )
  result <- angoff_panel(ratings)
  # The two complete totals are 2.0 and 1.9: mean 1.95 and SE 0.05.
  expect_equal(result$cut_score, 1.95, tolerance = 1e-8)
  expect_equal(result$standard_error, 0.05, tolerance = 1e-8)
  expect_identical(result$n_complete_judges, 2L)
  expect_length(result$complete_judges, 2)
  expect_equal(nrow(result$judges), 4L)
  # In increasing RMSE order: the third judge matches other means exactly;
  # the first differs by -0.15 on three items; the second differs by
  # (0.15, 0.15, 0.15, -0.30); the fourth differs by 0.30 on one item.
  j <- result$judges[order(result$judges$rmse), ]
  expect_equal(j$n_items, c(4, 3, 4, 1))
  expect_equal(j$rmse, c(0, 0.15, sqrt(0.1575 / 4), 0.3), tolerance = 1e-8)
  # For the second judge, the centered cross-product sum is 0.065,
  # and the centered sums of squares are 0.2 and 0.081875.
  expect_equal(j$correlation[1:3], c(1, 1, 0.065 / sqrt(0.2 * 0.081875)), tolerance = 1e-8)
  expect_true(is.na(j$correlation[4]))
})

test_that("one complete judge has undefined SE and no comparable items", {
  ratings <- rbind(c(0.2, 0.4), c(NA, NA))
  result <- angoff_panel(ratings)
  expect_equal(result$cut_score, 0.6, tolerance = 1e-8)
  expect_identical(result$n_complete_judges, 1L)
  expect_length(result$complete_judges, 1)
  expect_true(is.na(result$standard_error))
  expect_equal(nrow(result$judges), 2L)
  expect_true(all(is.na(result$judges$correlation)))
  expect_true(all(is.na(result$judges$rmse)))
})

test_that("no complete judges is an error", {
  ratings <- rbind(c(0.2, NA), c(NA, 0.8))
  expect_error(angoff_panel(ratings))
})
