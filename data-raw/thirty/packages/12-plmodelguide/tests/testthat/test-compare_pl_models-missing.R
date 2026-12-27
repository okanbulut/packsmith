test_that("missing responses are removed by respondent before every fit", {
  set.seed(4103)
  n <- 1800L
  a <- c(0.8, 1.0, 1.2, 1.4, 1.6, 1.8, 1.1, 1.5)
  b <- c(-1.1, -0.8, -0.4, -0.1, 0.2, 0.5, 0.8, 1.1)
  g <- c(0.12, 0.18, 0.10, 0.20, 0.15, 0.12, 0.18, 0.15)
  theta <- rnorm(n)
  eta <- outer(theta, a) - matrix(rep(a * b, each = n), nrow = n)
  p <- matrix(rep(g, each = n), nrow = n) +
    matrix(rep(1 - g, each = n), nrow = n) * plogis(eta)
  x <- matrix(rbinom(length(p), 1, as.vector(p)), nrow = n)
  colnames(x) <- paste0("item", seq_along(a))
  x[1, 1] <- NA
  x[2, 2] <- NA
  x[3, 3] <- NA

  expect_message(with_missing <- compare_pl_models(x), "3")
  complete <- compare_pl_models(x[complete.cases(x), , drop = FALSE])
  expect_equal(with_missing$comparison, complete$comparison, tolerance = 1e-6)
  expect_equal(with_missing$tests, complete$tests, tolerance = 1e-6)
  expect_equal(with_missing$best_model, complete$best_model)
  expect_equal(with_missing$item_parameters, complete$item_parameters, tolerance = 1e-6)

  no_complete_cases <- x[1:3, , drop = FALSE]
  expect_error(compare_pl_models(no_complete_cases), ".+")
})
