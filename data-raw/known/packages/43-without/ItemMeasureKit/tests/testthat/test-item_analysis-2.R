test_that("missing responses and tied scores give the hand-worked results", {
  responses <- matrix(c(
    0, 0, 0, NA,
    0, 0, NA, NA,
    1, 0, 0, NA,
    0, 1, 0, NA,
    1, 0, 1, NA,
    0, 1, 1, NA,
    1, 1, 1, 0,
    1, 1, 1, 1
  ), ncol = 4, byrow = TRUE,
  dimnames = list(NULL, c("A", "B", "C", "D")))

  # Scores are 0, 0, 1/3, 1/3, 2/3, 2/3, 3/4, 1.
  # With three per group, ties put rows 1:3 below and 6:8 above.
  # Correct/answered counts are 4/8, 4/8, 4/7 and 1/2.
  # For A and B, centered cross-product and sums of squares are
  # 1/3, 2 and 91/72; hence each correlation is 2/sqrt(91).
  # For C, these are 4/7, 12/7 and 11/21, giving 2/sqrt(11).
  # D has two pairs but both rest means are 1, so its correlation is NA.
  # Upper proportions are 2/3, 1, 1, 1/2; lower proportions are
  # 1/3, 0, 0, NA, because no lower-group student answered D.
  result <- item_analysis(responses, group_pct = 0.375)
  result <- result[match(colnames(responses), result$item), ]
  expect_equal(as.character(result$item), colnames(responses))
  expect_equal(unname(result$n_answered), c(8, 8, 7, 2))
  expect_equal(unname(result$difficulty), c(1/2, 1/2, 4/7, 1/2), tolerance = 1e-8)
  expect_equal(unname(result$n_correlation), c(8, 8, 7, 2))
  expect_equal(unname(result$item_rest_correlation), c(2/sqrt(91), 2/sqrt(91), 2/sqrt(11), NA_real_), tolerance = 1e-8)
  expect_equal(unname(result$n_upper), c(3, 3, 3, 2))
  expect_equal(unname(result$n_lower), c(3, 3, 2, 0))
  expect_equal(unname(result$upper_proportion), c(2/3, 1, 1, 1/2), tolerance = 1e-8)
  expect_equal(unname(result$lower_proportion), c(1/3, 0, 0, NA_real_), tolerance = 1e-8)
  expect_equal(unname(result$discrimination), c(1/3, 1, 1, NA_real_), tolerance = 1e-8)
})
