test_that("complete ratings recover the hand-calculated results on both scales", {
  ratings <- rbind(c(0.2, 0.4, 0.6), c(0.4, 0.6, 0.8), c(0.3, 0.5, 0.7))
  # Judge totals are 1.2, 1.8, and 1.5: their mean is 1.5,
  # their sample SD is 0.3, and the SE is 0.3 / sqrt(3).
  # Differences from the other judges' means are respectively
  # (-0.15, -0.15, -0.15), (0.15, 0.15, 0.15), and (0, 0, 0).
  for (result in list(angoff_panel(ratings), angoff_panel(ratings * 100, rating_max = 100))) {
    expect_equal(result$cut_score, 1.5, tolerance = 1e-8)
    expect_equal(result$standard_error, 0.3 / sqrt(3), tolerance = 1e-8)
    expect_identical(result$n_complete_judges, 3L)
    expect_length(result$complete_judges, 3)
    expect_type(result$complete_judges, "character")
    expect_equal(nrow(result$judges), 3L)
    expect_equal(result$judges$n_items, rep(3, 3))
    expect_equal(result$judges$correlation, rep(1, 3), tolerance = 1e-8)
    expect_equal(sort(result$judges$rmse), c(0, 0.15, 0.15), tolerance = 1e-8)
  }
})

test_that("constant ratings make correlations undefined", {
  ratings <- rbind(c(0.5, 0.5, 0.5), c(0.2, 0.4, 0.6))
  result <- angoff_panel(ratings)
  # Totals 1.5 and 1.2 give a mean of 1.35 and SE of 0.15.
  # The paired differences have squared sum 0.3^2 + 0.1^2 + 0.1^2 = 0.11.
  expect_equal(result$cut_score, 1.35, tolerance = 1e-8)
  expect_equal(result$standard_error, 0.15, tolerance = 1e-8)
  expect_true(all(is.na(result$judges$correlation)))
  expect_equal(result$judges$rmse, rep(sqrt(0.11 / 3), 2), tolerance = 1e-8)
})
