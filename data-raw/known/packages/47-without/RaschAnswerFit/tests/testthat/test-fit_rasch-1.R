test_that("joint estimates recover generating abilities and difficulties", {
  set.seed(14002)
  n <- 600L
  m <- 100L
  theta <- runif(n, -1.25, 1.25)
  difficulty <- seq(-1.1, 1.1, length.out = m)
  probability <- plogis(outer(theta, difficulty, "-"))
  responses <- matrix(rbinom(n * m, 1, as.vector(probability)), nrow = n)
  responses[matrix(runif(n * m) < 0.1, nrow = n)] <- NA_real_
  rownames(responses) <- paste0("p", seq_len(n))
  colnames(responses) <- paste0("i", seq_len(m))

  fit <- fit_rasch(responses)
  true_ability <- theta - mean(theta)
  true_difficulty <- difficulty - mean(theta)

  expect_identical(as.character(fit$persons$person), rownames(responses))
  expect_identical(as.character(fit$items$item), colnames(responses))
  expect_true(all(is.finite(fit$persons$ability)))
  expect_true(all(is.finite(fit$items$difficulty)))
  expect_lt(abs(mean(fit$persons$ability)), 0.002)
  expect_lt(sqrt(mean((fit$persons$ability - true_ability)^2)), 0.33)
  expect_lt(sqrt(mean((fit$items$difficulty - true_difficulty)^2)), 0.16)
})
