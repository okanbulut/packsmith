test_that("logistic DIF recovers effects and likelihood-based R-squared increases", {
  set.seed(1202)
  n <- 80000
  x <- stats::rnorm(n)
  g <- stats::rbinom(n, 1, 0.5)
  dat <- data.frame(
    uniform = stats::rbinom(n, 1, stats::plogis(-0.2 + 0.6*x + 0.7*g)),
    interaction = stats::rbinom(n, 1, stats::plogis(-0.2 + 0.6*x + 0.2*g + 0.65*x*g))
  )
  result <- logistic_dif(dat, group = g, focal = 1, match = x)
  u <- result[match("uniform", result$item), , drop = FALSE]
  v <- result[match("interaction", result$item), , drop = FALSE]
  expect_lt(u$uniform_p, 0.001)
  expect_true(u$uniform_flag)
  expect_lt(v$nonuniform_p, 0.001)
  expect_true(v$nonuniform_flag)

  scores <- c(-1, 0, 1)
  expect_lt(max(abs(exp(u$group_log_odds + u$interaction_log_odds*scores) - exp(0.7))), 0.18)
  expect_lt(max(abs(exp(v$group_log_odds + v$interaction_log_odds*scores) - exp(0.2 + 0.65*scores))), 0.18)

  for (j in seq_along(dat)) {
    row <- result[match(names(dat)[j], result$item), , drop = FALSE]
    y <- dat[[j]]
    null <- stats::glm(y ~ 1, family = stats::binomial())
    m1 <- stats::glm(y ~ x, family = stats::binomial())
    m2 <- stats::glm(y ~ x + g, family = stats::binomial())
    m3 <- stats::glm(y ~ x * g, family = stats::binomial())
    l0 <- as.numeric(stats::logLik(null))
    ll <- vapply(list(m1, m2, m3), function(m) as.numeric(stats::logLik(m)), numeric(1))
    r2 <- -expm1(2*(l0 - ll)/n) / -expm1(2*l0/n)
    expect_equal(row$uniform_delta_r2, r2[2] - r2[1], tolerance = 1e-6)
    expect_equal(row$nonuniform_delta_r2, r2[3] - r2[2], tolerance = 1e-6)
    expect_equal(row$overall_delta_r2, r2[3] - r2[1], tolerance = 1e-6)
  }
})
