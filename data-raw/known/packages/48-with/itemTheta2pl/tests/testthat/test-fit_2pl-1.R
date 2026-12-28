test_that('fit_2pl recovers 2PL parameters with and without missing responses', {
  set.seed(4201)
  n <- 8000L
  a <- c(0.9, 1.1, 1.3, 1.5, 1.0, 1.4)
  b <- c(-1.1, -0.7, -0.2, 0.3, 0.7, 1.1)
  items <- paste0('i', seq_along(a))
  theta <- rnorm(n)
  # The generating model uses no 1.7 multiplier; its intercept is -a*b.
  eta <- sweep(outer(theta, a), 2, a * b, '-')
  responses <- matrix(rbinom(n * length(a), 1, as.vector(plogis(eta))), nrow = n)
  colnames(responses) <- items
  incomplete <- responses
  incomplete[matrix(runif(length(incomplete)) < 0.15, nrow = n)] <- NA_real_

  for (x in list(responses, incomplete)) {
    fit <- fit_2pl(x)
    pars <- fit$item_parameters
    expect_equal(as.character(pars$item), items)
    expect_equal(fit$n_used, sum(rowSums(!is.na(x)) > 0))
    expect_gt(sum(pars$a > 0), length(a) / 2)
    expect_lt(max(abs(pars$a - a)), 0.27)
    expect_lt(max(abs(pars$b - b)), 0.22)
  }
})
