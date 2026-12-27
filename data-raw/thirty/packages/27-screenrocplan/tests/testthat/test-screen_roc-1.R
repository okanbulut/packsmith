test_that("screen_roc recovers both optimal cutoffs", {
  # Three of the four positive-negative pairs are correctly ordered.
  # At 0.5, sensitivity is 2/2 and specificity is 1/2; at 2.5,
  # they are 1/2 and 2/2. Both give Youden's index 0.5.
  result <- screen_roc(score = c(0, 2, 1, 3), outcome = c(0, 0, 1, 1))

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 2L)
  columns <- c("auc", "cutoff", "sensitivity", "specificity", "youden")
  expect_true(all(columns %in% names(result)))
  expect_true(all(vapply(result[columns], is.numeric, logical(1))))
  result <- result[order(result$cutoff), ]
  expect_equal(result$auc, c(0.75, 0.75))
  expect_equal(result$cutoff, c(0.5, 2.5))
  expect_equal(result$sensitivity, c(1, 0.5))
  expect_equal(result$specificity, c(0.5, 1))
  expect_equal(result$youden, c(0.5, 0.5))
})
