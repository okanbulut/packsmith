test_that("screen_roc removes incomplete observations and reports their count", {
  # Three rows are incomplete, including one missing both values. The four
  # complete rows have three correctly ordered positive-negative pairs.
  expect_warning(
    result <- screen_roc(
      score = c(0, 2, 1, 3, NA, 4, NA),
      outcome = c(0, 0, 1, 1, 0, NA, NA)
    ),
    regexp = "\\b3\\b"
  )
  expect_equal(nrow(result), 2L)
  result <- result[order(result$cutoff), ]
  expect_equal(result$auc, c(0.75, 0.75))
  expect_equal(result$cutoff, c(0.5, 2.5))
  expect_equal(result$sensitivity, c(1, 0.5))
  expect_equal(result$specificity, c(0.5, 1))
  expect_equal(result$youden, c(0.5, 0.5))
})

test_that("screen_roc rejects non-finite scores and a missing outcome class", {
  expect_error(screen_roc(c(0, Inf, 1), c(0, 0, 1)))
  expect_error(screen_roc(c(0, -Inf, 1), c(0, 0, 1)))
  expect_error(screen_roc(c(0, 1), c(0, 0)))
  expect_error(screen_roc(c(0, 1), c(1, 1)))
})
