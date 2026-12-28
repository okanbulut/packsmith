test_that("accuracy agrees with quadratic kappa and hand calculations", {
  observed <- c(0, 0, 0, 1, 1, 1, 2, 2, 2)
  predicted <- c(0, 0, 1, 0, 1, 2, 1, 2, 2)
  result <- scoring_accuracy(predicted, observed, score_scale = c(0, 1, 2))
  metric_names <- c("n_total", "n_complete", "n_excluded", "exact_agreement", "adjacent_agreement", "quadratic_weighted_kappa", "mean_absolute_error", "root_mean_squared_error")
  is_metrics <- vapply(result, function(x) is.data.frame(x) && all(metric_names %in% names(x)), logical(1))
  expect_equal(sum(is_metrics), 1L)
  metrics <- result[[which(is_metrics)[1]]]
  reference <- irr::kappa2(data.frame(observed, predicted), weight = "squared", sort.levels = TRUE)$value
  # Five exact matches and four one-category errors; all nine are adjacent.
  expect_equal(metrics$n_total, 9, tolerance = 0.002)
  expect_equal(metrics$n_complete, 9, tolerance = 0.002)
  expect_equal(metrics$n_excluded, 0, tolerance = 0.002)
  expect_equal(metrics$exact_agreement, 5 / 9, tolerance = 0.002)
  expect_equal(metrics$adjacent_agreement, 1, tolerance = 0.002)
  expect_equal(metrics$mean_absolute_error, 4 / 9, tolerance = 0.002)
  expect_equal(metrics$root_mean_squared_error, 2 / 3, tolerance = 0.002)
  expect_equal(metrics$quadratic_weighted_kappa, reference, tolerance = 0.002)
  expect_equal(metrics$quadratic_weighted_kappa, 2 / 3, tolerance = 0.002)
  is_confusion <- vapply(result, function(x) is.matrix(x) && identical(dim(x), c(3L, 3L)), logical(1))
  expect_equal(sum(is_confusion), 1L)
  confusion <- result[[which(is_confusion)[1]]]
  expect_equal(as.numeric(confusion), c(2, 1, 0, 1, 1, 1, 0, 1, 2))
})

test_that("accuracy distinguishes adjacent from two-category errors", {
  result <- scoring_accuracy(c(0, 2, 2, 0), c(0, 0, 1, 2), score_scale = c(0, 1, 2))
  is_metrics <- vapply(result, function(x) is.data.frame(x) && all(c("exact_agreement", "adjacent_agreement", "mean_absolute_error", "root_mean_squared_error") %in% names(x)), logical(1))
  expect_equal(sum(is_metrics), 1L)
  metrics <- result[[which(is_metrics)[1]]]
  # Absolute errors are 0, 2, 1, 2; squared errors sum to 9.
  expect_equal(metrics$exact_agreement, 1 / 4, tolerance = 0.002)
  expect_equal(metrics$adjacent_agreement, 2 / 4, tolerance = 0.002)
  expect_equal(metrics$mean_absolute_error, 5 / 4, tolerance = 0.002)
  expect_equal(metrics$root_mean_squared_error, 3 / 2, tolerance = 0.002)
})
