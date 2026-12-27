test_that("missing scores are retained and omitted from SD estimation", {
  result <- true_score_ci(c(100, NA_real_, 110, 90), reliability = 0.84)

  # The nonmissing scores have sample SD 10, so SEM is 4.
  expect_equal(nrow(result), 4L)
  expect_equal(result$score, c(100, NA_real_, 110, 90))
  expect_equal(result$sem, rep(4, 4), tolerance = 1e-6)
  expect_equal(result$lower, c(92.160144, NA_real_, 102.160144, 82.160144), tolerance = 1e-6)
  expect_equal(result$upper, c(107.839856, NA_real_, 117.839856, 97.839856), tolerance = 1e-6)

  all_missing <- true_score_ci(c(NA_real_, NA_real_), reliability = 0.84, score_sd = 10)
  expect_equal(nrow(all_missing), 2L)
  expect_equal(all_missing$score, c(NA_real_, NA_real_))
  expect_equal(all_missing$sem, c(4, 4), tolerance = 1e-6)
  expect_equal(all_missing$lower, c(NA_real_, NA_real_))
  expect_equal(all_missing$upper, c(NA_real_, NA_real_))
})

test_that("missing required values and insufficient SD data cause errors", {
  expect_error(true_score_ci(c(10, 20), reliability = NA_real_, score_sd = 10))
  expect_error(true_score_ci(c(10, 20), reliability = 0.84, score_sd = NA_real_))
  expect_error(true_score_ci(c(10, 20), reliability = 0.84, score_sd = 10, level = NA_real_))
  expect_error(true_score_ci(c(10, NA_real_), reliability = 0.84))
  expect_error(true_score_ci(c(NA_real_, NA_real_), reliability = 0.84))
})
