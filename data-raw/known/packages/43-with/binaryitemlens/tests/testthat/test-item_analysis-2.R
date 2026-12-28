test_that("hand-calculated complete data include boundary ties", {
  responses <- rbind(
    c(0, 0, 0), c(1, 0, 0), c(0, 1, 0),
    c(1, 1, 0), c(1, 0, 1), c(1, 1, 1)
  )
  colnames(responses) <- c("A", "B", "C")
  result <- item_analysis(responses, group_share = 0.25)
  result <- result[match(colnames(responses), result$item), ]

  # Scores are 0, 1, 1, 2, 2, 3. Ceiling(0.25 * 6) = 2;
  # ties give three students in each group. The corrected correlations
  # are 2/sqrt(34), 0, and 2/sqrt(34), respectively.
  expect_equal(unname(result$n_answered), c(6, 6, 6))
  expect_equal(unname(result$difficulty), c(2/3, 1/2, 1/3))
  expect_equal(unname(result$n_correlation), c(6, 6, 6))
  expect_equal(unname(result$item_rest_correlation), c(2/sqrt(34), 0, 2/sqrt(34)), tolerance = 1e-7)
  expect_equal(unname(result$n_low), c(3, 3, 3))
  expect_equal(unname(result$n_high), c(3, 3, 3))
  expect_equal(unname(result$low_proportion), c(1/3, 1/3, 0))
  expect_equal(unname(result$high_proportion), c(1, 2/3, 2/3))
  expect_equal(unname(result$high_minus_low), c(2/3, 1/3, 2/3))
})

test_that("groups overlap when all totals tie", {
  responses <- rbind(c(1, 0), c(0, 1), c(1, 0), c(0, 1))
  colnames(responses) <- c("A", "B")
  result <- item_analysis(responses, group_share = 0.25)
  result <- result[match(colnames(responses), result$item), ]

  # Every total is 1, so both boundary ties include all four students.
  # The two items are complements, giving corrected correlations of -1.
  expect_equal(unname(result$difficulty), c(0.5, 0.5))
  expect_equal(unname(result$n_correlation), c(4, 4))
  expect_equal(unname(result$item_rest_correlation), c(-1, -1))
  expect_equal(unname(result$n_low), c(4, 4))
  expect_equal(unname(result$n_high), c(4, 4))
  expect_equal(unname(result$low_proportion), c(0.5, 0.5))
  expect_equal(unname(result$high_proportion), c(0.5, 0.5))
  expect_equal(unname(result$high_minus_low), c(0, 0))
})
