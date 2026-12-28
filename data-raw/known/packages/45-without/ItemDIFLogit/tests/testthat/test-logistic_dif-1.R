test_that("uniform and nonuniform likelihood-ratio tests match nested GLMs", {
  set.seed(1201)
  n <- 1500
  x <- stats::rnorm(n)
  g <- stats::rbinom(n, 1, 0.5)
  effects <- c(-0.6, -0.3, 0.1, 0.4, 0.7)
  dat <- as.data.frame(sapply(seq_along(effects), function(j) {
    stats::rbinom(n, 1, stats::plogis(-0.4 + 0.7*x + effects[j]*g + 0.15*j*x*g))
  }))
  names(dat) <- paste0("item", seq_along(effects))

  result <- logistic_dif(dat, group = g, focal = 1, match = x)
  sirt::dif.logistic.regression(dat = dat, group = g, score = x)

  for (j in seq_along(dat)) {
    row <- result[match(names(dat)[j], result$item), , drop = FALSE]
    y <- dat[[j]]
    m1 <- stats::glm(y ~ x, family = stats::binomial())
    m2 <- stats::glm(y ~ x + g, family = stats::binomial())
    m3 <- stats::glm(y ~ x * g, family = stats::binomial())
    lr_uniform <- stats::deviance(m1) - stats::deviance(m2)
    lr_nonuniform <- stats::deviance(m2) - stats::deviance(m3)
    expect_equal(row$uniform_chisq, lr_uniform, tolerance = 0.002)
    expect_equal(row$uniform_p, stats::pchisq(lr_uniform, 1, lower.tail = FALSE), tolerance = 0.002)
    expect_equal(row$nonuniform_chisq, lr_nonuniform, tolerance = 0.002)
    expect_equal(row$nonuniform_p, stats::pchisq(lr_nonuniform, 1, lower.tail = FALSE), tolerance = 0.002)
  }
})
