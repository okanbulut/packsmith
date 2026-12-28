test_that("missing responses use pairwise-complete covariances", {
  x <- data.frame(
    A = c(1, 2, 3, 4, NA),
    B = c(2, 1, 4, NA, 5),
    C = c(1, 3, NA, 4, 2)
  )
  # Pairwise variances are 5/3, 10/3, 5/3; covariances are
  # AB=1, AC=13/6, BC=-1/2. These give total variance 12.
  result <- item_alpha(x)
  expect_equal(unname(result$overall_alpha), 2/3, tolerance = 0.002)
  actual <- result$item_deleted$alpha[match(names(x), result$item_deleted$item)]
  expect_equal(unname(actual), c(-1/2, 26/23, 4/7), tolerance = 0.002)
})

test_that("unestimable pairwise moments produce an error", {
  no_pair <- data.frame(
    A = c(1, 2, NA, NA),
    B = c(NA, NA, 1, 2),
    C = c(1, 2, 3, 4)
  )
  no_variance <- data.frame(
    A = c(1, NA, NA, NA),
    B = c(1, 2, 3, 4),
    C = c(2, 4, 3, 5)
  )
  expect_error(item_alpha(no_pair))
  expect_error(item_alpha(no_variance))
})

test_that("zero total variance gives NA only for affected alphas", {
  x <- data.frame(
    A = c(1, 2, 3, NA),
    B = c(-1, -2, -3, NA),
    C = c(0, 0, 0, NA)
  )
  result <- item_alpha(x)
  actual <- result$item_deleted$alpha[match(names(x), result$item_deleted$item)]
  expect_true(is.na(result$overall_alpha))
  expect_equal(unname(actual[1:2]), c(0, 0), tolerance = 0.002)
  expect_true(is.na(actual[3]))
})
