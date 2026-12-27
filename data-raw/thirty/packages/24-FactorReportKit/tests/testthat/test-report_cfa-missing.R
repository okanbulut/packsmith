test_that('listwise and FIML handle model-variable missingness as specified', {
  set.seed(1202)
  n <- 8000
  z <- stats::rnorm(n)
  errors <- matrix(stats::rnorm(n * 4), nrow = n)
  y <- 0.7 * z + sqrt(0.51) * errors
  colnames(y) <- paste0('x', 1:4)
  d <- as.data.frame(y)
  # Missingness depends only on observed x1, so it is MAR. The unrelated
  # column must not cause otherwise usable rows to be excluded.
  d[d$x1 > 0, c('x2', 'x3', 'x4')] <- NA_real_
  d$unrelated <- NA_real_
  empty <- d[1:10, , drop = FALSE]
  empty[, paste0('x', 1:4)] <- NA_real_
  d <- rbind(d, empty)
  model <- 'F =~ x1 + x2 + x3 + x4'
  complete <- d[stats::complete.cases(d[, paste0('x', 1:4)]), , drop = FALSE]
  observed <- d[rowSums(!is.na(d[, paste0('x', 1:4)])) > 0, , drop = FALSE]

  default_fit <- report_cfa(d, model)
  listwise_fit <- report_cfa(d, model, missing = 'listwise')
  complete_fit <- report_cfa(complete, model, missing = 'listwise')
  fiml_fit <- report_cfa(d, model, missing = 'fiml')
  observed_fit <- report_cfa(observed, model, missing = 'fiml')

  for (actual in list(default_fit, listwise_fit)) {
    expect_equal(actual$fit_indices, complete_fit$fit_indices, tolerance = 1e-6)
    idx <- match(complete_fit$loadings$indicator, actual$loadings$indicator)
    expect_false(anyNA(idx))
    expect_equal(actual$loadings$standardized_loading[idx], complete_fit$loadings$standardized_loading, tolerance = 1e-6)
    expect_equal(actual$factors$ave, complete_fit$factors$ave, tolerance = 1e-6)
    expect_equal(actual$factors$composite_reliability, complete_fit$factors$composite_reliability, tolerance = 1e-6)
  }

  # Adding rows with no observed model variables must not change FIML.
  expect_equal(fiml_fit$fit_indices, observed_fit$fit_indices, tolerance = 1e-6)
  idx <- match(observed_fit$loadings$indicator, fiml_fit$loadings$indicator)
  expect_false(anyNA(idx))
  expect_equal(fiml_fit$loadings$standardized_loading[idx], observed_fit$loadings$standardized_loading, tolerance = 1e-6)
  expect_equal(fiml_fit$factors$ave, observed_fit$factors$ave, tolerance = 1e-6)
  expect_equal(fiml_fit$factors$composite_reliability, observed_fit$factors$composite_reliability, tolerance = 1e-6)

  # Population loadings are 0.7, AVE is 0.49, and reliability is
  # (4 * 0.7)^2 / ((4 * 0.7)^2 + 4 * 0.51).
  idx <- match(paste0('x', 1:4), fiml_fit$loadings$indicator)
  expect_false(anyNA(idx))
  expect_equal(fiml_fit$loadings$standardized_loading[idx], rep(0.7, 4), tolerance = 0.065)
  expect_equal(fiml_fit$factors$ave, 0.49, tolerance = 0.065)
  expect_equal(fiml_fit$factors$composite_reliability, (4 * 0.7)^2 / ((4 * 0.7)^2 + 4 * 0.51), tolerance = 0.065)
  # Selection on x1 changes its complete-case standardized loading;
  # FIML must use the partially observed rows rather than act listwise.
  fiml_x1 <- fiml_fit$loadings$standardized_loading[match('x1', fiml_fit$loadings$indicator)]
  listwise_x1 <- listwise_fit$loadings$standardized_loading[match('x1', listwise_fit$loadings$indicator)]
  expect_gt(abs(fiml_x1 - listwise_x1), 0.1)
})
