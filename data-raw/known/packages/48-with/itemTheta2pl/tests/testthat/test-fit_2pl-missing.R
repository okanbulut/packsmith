test_that('fit_2pl uses observed responses and omits wholly missing people', {
  set.seed(4211)
  n <- 3000L
  a <- c(1, 1.2, 1.4, 1.1, 1.3)
  b <- c(-1, -0.5, 0, 0.5, 1)
  eta <- sweep(outer(rnorm(n), a), 2, a * b, '-')
  x <- matrix(rbinom(n * length(a), 1, as.vector(plogis(eta))), nrow = n)
  colnames(x) <- paste0('i', seq_along(a))
  x[seq(1, n, by = 5), 2] <- NA_real_
  with_empty <- rbind(x, rep(NA_real_, ncol(x)))
  fit <- fit_2pl(x)
  fit_empty <- fit_2pl(with_empty)
  expect_equal(fit$n_used, n)
  expect_equal(fit_empty$n_used, n)
  expect_equal(as.character(fit_empty$item_parameters$item), as.character(fit$item_parameters$item))
  expect_equal(fit_empty$item_parameters$a, fit$item_parameters$a, tolerance = 0.002)
  expect_equal(fit_empty$item_parameters$b, fit$item_parameters$b, tolerance = 0.002)
  no_item_data <- x
  no_item_data[, 3] <- NA_real_
  expect_error(fit_2pl(no_item_data))
})
