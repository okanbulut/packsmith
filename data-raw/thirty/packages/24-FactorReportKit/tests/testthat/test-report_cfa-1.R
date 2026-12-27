test_that('report_cfa recovers population loadings and reliability', {
  set.seed(1201)
  n <- 20000
  lambda <- c(0.8, 0.7, 0.6, 0.9)
  z <- stats::rnorm(n)
  errors <- matrix(stats::rnorm(n * 4), nrow = n)
  y <- outer(z, lambda) + sweep(errors, 2, sqrt(1 - lambda^2), '*')
  colnames(y) <- paste0('x', 1:4)
  result <- report_cfa(as.data.frame(y), 'F =~ x1 + x2 + x3 + x4')

  # Unit indicator variances: AVE = mean(lambda^2), and
  # reliability = sum(lambda)^2 / (sum(lambda)^2 + sum(1-lambda^2)).
  population_ave <- mean(lambda^2)
  population_reliability <- sum(lambda)^2 / (sum(lambda)^2 + sum(1 - lambda^2))
  l <- result$loadings
  expect_equal(nrow(l), 4L)
  expect_setequal(l$indicator, colnames(y))
  expect_true(all(l$factor == 'F'))
  expect_equal(l$standardized_loading[match(colnames(y), l$indicator)], lambda, tolerance = 0.025)

  f <- result$factors
  expect_equal(nrow(f), 1L)
  expect_equal(as.character(f$factor), 'F')
  expect_equal(f$ave, population_ave, tolerance = 0.025)
  expect_equal(f$composite_reliability, population_reliability, tolerance = 0.025)

  fit <- result$fit_indices
  expect_true(all(c('chisq', 'df', 'pvalue', 'cfi', 'tli', 'rmsea', 'srmr') %in% names(fit)))
  expect_equal(unname(fit['df']), 2, tolerance = 1e-8)
  expect_gte(unname(fit['chisq']), 0)
  expect_equal(unname(fit['pvalue']), stats::pchisq(unname(fit['chisq']), df = 2, lower.tail = FALSE), tolerance = 1e-6)
  expect_gt(unname(fit['cfi']), 0.98)
  expect_gt(unname(fit['tli']), 0.97)
  expect_lt(unname(fit['rmsea']), 0.025)
  expect_lt(unname(fit['srmr']), 0.02)
})
