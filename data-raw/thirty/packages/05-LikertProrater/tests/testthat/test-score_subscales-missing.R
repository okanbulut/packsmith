test_that("missing responses are prorated and alpha uses pairwise data", {
  x <- data.frame(
    a = c(1, 2, 3, 4, 5, NA, NA, 2),
    b = c(2, 2, 4, NA, 5, 3, NA, NA),
    c = c(1, NA, 2, 4, 4, 5, NA, 3),
    single = c(1, NA, 2, 3, NA, 4, NA, 5),
    u = rep(NA_real_, 8),
    v = rep(NA_real_, 8)
  )
  scales <- list(main = c("a", "b", "c"), one = "single", empty = c("u", "v"))
  result <- score_subscales(x, scales, reverse = "b",
                            minimum = c(b = 1), maximum = c(b = 5))
  # For example, row 2 has corrected values 2 and 4: 3 * (2 + 4) / 2 = 9.
  expect_equal(unname(result$scores$main), c(6, 9, 7, 12, 10, 12, NA, 7.5))
  expect_equal(unname(result$scores$one), x$single)
  expect_true(all(is.na(result$scores$empty)))

  corrected <- x[, c("a", "b", "c")]
  corrected$b <- 6 - corrected$b
  covariance <- stats::cov(corrected, use = "pairwise.complete.obs")
  # Raw alpha is k/(k-1) times one minus the ratio of item variance to total variance.
  expected_alpha <- 3 / 2 * (1 - sum(diag(covariance)) / sum(covariance))
  main_alpha <- result$reliability$alpha[result$reliability$subscale == "main"]
  one_alpha <- result$reliability$alpha[result$reliability$subscale == "one"]
  empty_alpha <- result$reliability$alpha[result$reliability$subscale == "empty"]
  expect_length(main_alpha, 1)
  expect_length(one_alpha, 1)
  expect_length(empty_alpha, 1)
  expect_equal(unname(main_alpha), unname(expected_alpha), tolerance = 1e-8)
  expect_true(is.na(one_alpha))
  expect_true(is.na(empty_alpha))
})
