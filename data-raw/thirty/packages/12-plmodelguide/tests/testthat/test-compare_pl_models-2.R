test_that("selected 2PL parameters recover their generating values", {
  set.seed(4102)
  n <- 3500L
  a <- c(0.65, 0.8, 1.0, 1.2, 1.4, 1.6, 1.8, 2.0)
  b <- c(-1.2, -0.8, -0.5, -0.2, 0.2, 0.5, 0.8, 1.2)
  theta <- rnorm(n)
  eta <- outer(theta, a) - matrix(rep(a * b, each = n), nrow = n)
  x <- matrix(rbinom(length(eta), 1, as.vector(plogis(eta))), nrow = n)
  colnames(x) <- paste0("item", seq_along(a))

  fit <- compare_pl_models(x, criterion = "BIC")
  expect_equal(fit$best_model, "2PL")
  pars <- fit$item_parameters[match(colnames(x), fit$item_parameters$item), ]
  expect_false(anyNA(pars$item))
  expect_lt(max(abs(pars$discrimination - a)), 0.35)
  expect_lt(max(abs(pars$difficulty - b)), 0.3)
  expect_equal(as.numeric(pars$guessing), rep(0, length(a)))
})
