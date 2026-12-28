test_that("missing responses are excluded from each specified calculation", {
  responses <- rbind(
    c(0, 0, NA, NA),
    c(0, 1, NA, NA),
    c(1, 0, NA, NA),
    c(1, 1, 1, NA),
    c(1, 1, 0, NA),
    c(NA, NA, NA, NA),
    c(NA, NA, 1, NA),
    c(NA, NA, 0, NA)
  )
  colnames(responses) <- c("A", "B", "C", "D")
  result <- item_analysis(responses, group_share = 0.2)
  result <- result[match(colnames(responses), result$item), ]

  # Seven students are ranked: the all-missing row is excluded. The low
  # group is rows 1 and 8, and the high group is rows 4 and 5.
  # For A and B, the corrected cross-product is 3/5 and the sums of
  # squares are 6/5 and 14/5, giving correlation 3/sqrt(84).
  # C has two eligible correlation pairs with constant rest scores;
  # its two single-answer students are not eligible for correlation.
  expect_equal(unname(result$n_answered), c(5, 5, 4, 0))
  expect_equal(unname(result$difficulty), c(3/5, 3/5, 1/2, NA_real_))
  expect_equal(unname(result$n_correlation), c(5, 5, 2, 0))
  expect_equal(unname(result$item_rest_correlation), c(3/sqrt(84), 3/sqrt(84), NA_real_, NA_real_), tolerance = 1e-7)
  expect_equal(unname(result$n_low), c(1, 1, 1, 0))
  expect_equal(unname(result$n_high), c(2, 2, 2, 0))
  expect_equal(unname(result$low_proportion), c(0, 0, 0, NA_real_))
  expect_equal(unname(result$high_proportion), c(1, 1, 1/2, NA_real_))
  expect_equal(unname(result$high_minus_low), c(1, 1, 1/2, NA_real_))
})

test_that("a group without an observed item answer has an undefined proportion and difference", {
  responses <- rbind(c(0, NA), c(0, NA), c(1, 0), c(1, 1))
  colnames(responses) <- c("A", "B")
  result <- item_analysis(responses, group_share = 0.25)
  result <- result[match(colnames(responses), result$item), ]

  # The two score-zero students tie in the low group; the score-two
  # student is the high group. B is missing for both low students.
  # Both corrected correlations are undefined because A is constant
  # among the two students who answered both items.
  expect_equal(unname(result$n_answered), c(4, 2))
  expect_equal(unname(result$difficulty), c(1/2, 1/2))
  expect_equal(unname(result$n_correlation), c(2, 2))
  expect_equal(unname(result$item_rest_correlation), c(NA_real_, NA_real_))
  expect_equal(unname(result$n_low), c(2, 0))
  expect_equal(unname(result$n_high), c(1, 1))
  expect_equal(unname(result$low_proportion), c(0, NA_real_))
  expect_equal(unname(result$high_proportion), c(1, 1))
  expect_equal(unname(result$high_minus_low), c(1, NA_real_))
})
