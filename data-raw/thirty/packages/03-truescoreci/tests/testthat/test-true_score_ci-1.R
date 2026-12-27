test_that("known SEM and confidence limits are recovered", {
  result <- true_score_ci(c(100, NA_real_, 120), reliability = 0.84, score_sd = 10)

  # SEM = 10 * sqrt(1 - 0.84) = 4; 95% limits are score +/- 1.959964 * 4.
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 3L)
  expect_true(all(vapply(result[c("score", "sem", "lower", "upper")], is.numeric, logical(1))))
  expect_equal(result$score, c(100, NA_real_, 120))
  expect_equal(result$sem, c(4, 4, 4), tolerance = 1e-6)
  expect_equal(result$lower, c(92.160144, NA_real_, 112.160144), tolerance = 1e-6)
  expect_equal(result$upper, c(107.839856, NA_real_, 127.839856), tolerance = 1e-6)
})
