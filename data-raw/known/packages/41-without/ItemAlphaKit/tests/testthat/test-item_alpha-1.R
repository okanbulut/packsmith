test_that("complete-data alphas match ltm", {
  x <- data.frame(
    A = c(1, 2, 3, 4, 2, 5),
    B = c(2, 1, 4, 3, 3, 5),
    C = c(1, 3, 2, 5, 2, 4),
    D = c(5, 2, 4, 3, 1, 4)
  )
  result <- item_alpha(x)
  expected <- ltm::cronbach.alpha(x, standardized = FALSE, CI = FALSE)$alpha
  expect_equal(unname(result$overall_alpha), unname(expected), tolerance = 0.002)

  for (j in seq_along(x)) {
    expected_deleted <- ltm::cronbach.alpha(
      x[, -j, drop = FALSE], standardized = FALSE, CI = FALSE
    )$alpha
    actual <- result$item_deleted$alpha[match(names(x)[j], result$item_deleted$item)]
    expect_equal(unname(actual), unname(expected_deleted), tolerance = 0.002)
  }
})

test_that("missing-data alphas match hand-calculated pairwise values", {
  x <- data.frame(
    A = c(1, 2, 3, 4, NA),
    B = c(2, 1, 4, NA, 5),
    C = c(1, 3, NA, 4, 2)
  )
  # Pairwise variances: 5/3, 10/3, 5/3; covariances AB=1,
  # AC=13/6, BC=-1/2. The variance of the three-item sum is 12.
  # The deleted-item sum variances are 4, 23/3 and 7, respectively.
  result <- item_alpha(x)
  expect_equal(unname(result$overall_alpha), 2/3, tolerance = 0.002)
  actual <- result$item_deleted$alpha[match(names(x), result$item_deleted$item)]
  expect_equal(unname(actual), c(-1/2, 26/23, 4/7), tolerance = 0.002)
})
