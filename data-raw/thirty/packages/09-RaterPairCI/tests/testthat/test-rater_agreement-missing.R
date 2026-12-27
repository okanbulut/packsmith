test_that("incomplete pairs are removed from every calculation", {
  categories <- c("a", "b", "c")
  ratings <- data.frame(
    r1 = c("a", "a", "a", "b", "b", "b", "c", "c", NA, "a", NA),
    r2 = c("a", "a", "b", "b", "c", "b", "c", "a", "a", NA, NA)
  )
  complete <- ratings[stats::complete.cases(ratings), , drop = FALSE]
  result <- rater_agreement(ratings, levels = categories, weights = "linear")
  reference <- rater_agreement(complete, levels = categories, weights = "linear")
  expect_setequal(result$measure, c("percent_agreement", "kappa", "weighted_kappa"))
  result <- result[match(reference$measure, result$measure), ]
  expect_equal(as.numeric(result$n), rep(8, 3))
  expect_equal(result$estimate, reference$estimate, tolerance = 1e-8)
  expect_equal(result$lower, reference$lower, tolerance = 1e-8)
  expect_equal(result$upper, reference$upper, tolerance = 1e-8)
  percent <- match("percent_agreement", result$measure)
  expect_equal(result$estimate[percent], 62.5, tolerance = 1e-8)
  expect_equal(c(result$lower[percent], result$upper[percent]),
               100 * c(stats::qbeta(0.025, 5, 4), stats::qbeta(0.975, 6, 3)),
               tolerance = 1e-8)
})

test_that("no complete pairs yield missing results and a warning", {
  ratings <- data.frame(r1 = c("a", NA, NA), r2 = c(NA, "b", NA))
  expect_warning(result <- rater_agreement(ratings, levels = c("a", "b")))
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 3L)
  expect_setequal(result$measure, c("percent_agreement", "kappa", "weighted_kappa"))
  expect_true(all(is.na(result$estimate)))
  expect_true(all(is.na(result$lower)))
  expect_true(all(is.na(result$upper)))
  expect_equal(as.numeric(result$n), rep(0, 3))
})
