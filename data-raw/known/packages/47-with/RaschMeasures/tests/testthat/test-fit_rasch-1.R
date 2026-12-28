test_that("Rasch calibration and scoring recover generating values", {
  set.seed(41021)
  n <- 1800L
  k <- 120L
  theta <- rnorm(n)
  difficulty <- seq(-1.8, 1.8, length.out = k)
  difficulty <- difficulty - mean(difficulty)
  probability <- plogis(outer(theta, difficulty, "-"))
  responses <- matrix(rbinom(n * k, 1, as.vector(probability)), nrow = n)
  responses[matrix(runif(n * k) < 0.10, nrow = n)] <- NA_real_
  rownames(responses) <- paste0("person", seq_len(n))
  colnames(responses) <- paste0("item", seq_len(k))
  responses <- rbind(responses, missing_person = rep(NA_real_, k))

  result <- fit_rasch(responses)
  item_est <- result$items$difficulty[match(colnames(responses), result$items$item)]
  person_est <- result$persons$ability[match(rownames(responses), result$persons$person)]

  expect_true(all(is.finite(item_est)))
  expect_lt(abs(mean(item_est)), 1e-6)
  expect_lt(sqrt(mean((item_est - difficulty)^2)), 0.105)
  expect_lt(max(abs(item_est - difficulty)), 0.34)
  expect_true(all(is.finite(person_est[seq_len(n)])))
  expect_gt(cor(person_est[seq_len(n)], theta), 0.95)
  expect_lt(sqrt(mean((person_est[seq_len(n)] - theta)^2)), 0.32)
  expect_true(is.na(person_est[n + 1L]))
})
