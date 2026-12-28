test_that("accuracy excludes incomplete pairs from every calculation", {
  result <- scoring_accuracy(
    c(0, 1, NA_real_, 2, NA_real_),
    c(0, NA_real_, 1, 1, NA_real_),
    score_scale = c(0, 1, 2)
  )
  metric_names <- c("n_total", "n_complete", "n_excluded", "exact_agreement", "adjacent_agreement", "quadratic_weighted_kappa", "mean_absolute_error", "root_mean_squared_error")
  is_metrics <- vapply(result, function(x) is.data.frame(x) && all(metric_names %in% names(x)), logical(1))
  expect_equal(sum(is_metrics), 1L)
  metrics <- result[[which(is_metrics)[1]]]
  # Complete pairs are observed/predicted 0/0 and 1/2.
  expect_equal(metrics$n_total, 5)
  expect_equal(metrics$n_complete, 2)
  expect_equal(metrics$n_excluded, 3)
  expect_equal(metrics$exact_agreement, 0.5)
  expect_equal(metrics$adjacent_agreement, 1)
  expect_equal(metrics$quadratic_weighted_kappa, 2 / 3, tolerance = 0.002)
  expect_equal(metrics$mean_absolute_error, 0.5)
  expect_equal(metrics$root_mean_squared_error, sqrt(0.5), tolerance = 0.002)
  is_confusion <- vapply(result, function(x) is.matrix(x) && identical(dim(x), c(3L, 3L)), logical(1))
  expect_equal(sum(is_confusion), 1L)
  expect_equal(as.numeric(result[[which(is_confusion)[1]]]), c(1, 0, 0, 0, 0, 0, 0, 1, 0))
})

test_that("accuracy returns missing metrics when no pairs are complete", {
  result <- scoring_accuracy(c(NA_real_, 1), c(0, NA_real_), score_scale = c(0, 1, 2))
  metric_names <- c("n_total", "n_complete", "n_excluded", "exact_agreement", "adjacent_agreement", "quadratic_weighted_kappa", "mean_absolute_error", "root_mean_squared_error")
  is_metrics <- vapply(result, function(x) is.data.frame(x) && all(metric_names %in% names(x)), logical(1))
  expect_equal(sum(is_metrics), 1L)
  metrics <- result[[which(is_metrics)[1]]]
  expect_equal(metrics$n_total, 2)
  expect_equal(metrics$n_complete, 0)
  expect_equal(metrics$n_excluded, 2)
  expect_true(all(is.na(unlist(metrics[1, metric_names[4:8]], use.names = FALSE))))
})

test_that("kappa is missing when its chance denominator is zero", {
  result <- scoring_accuracy(c(0, 0), c(0, 0), score_scale = c(0, 1, 2))
  is_metrics <- vapply(result, function(x) is.data.frame(x) && all(c("quadratic_weighted_kappa", "exact_agreement", "mean_absolute_error") %in% names(x)), logical(1))
  expect_equal(sum(is_metrics), 1L)
  metrics <- result[[which(is_metrics)[1]]]
  expect_true(is.na(metrics$quadratic_weighted_kappa))
  expect_equal(metrics$exact_agreement, 1)
  expect_equal(metrics$mean_absolute_error, 0)
})
