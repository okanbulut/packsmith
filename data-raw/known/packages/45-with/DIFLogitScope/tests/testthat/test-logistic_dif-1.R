test_that('uniform and non-uniform likelihood-ratio tests agree with independent fits', {
  set.seed(1201)
  n <- 1600
  group <- rep(c('reference', 'focal'), each = n / 2)
  g <- as.integer(group == 'focal')
  ability <- rnorm(n)
  responses <- as.data.frame(sapply(seq_len(9), function(j) {
    eta <- ability - 0.1 * (j - 5)
    if (j == 1) eta <- eta + 0.9 * g
    if (j == 2) eta <- eta + 1.2 * ability * g
    rbinom(n, 1, plogis(eta))
  }))
  names(responses) <- paste0('i', seq_len(ncol(responses)))
  score <- rowSums(responses)
  result <- logistic_dif(responses, group, focal = 'focal')
  result <- result[match(names(responses), result$item), , drop = FALSE]
  expect_equal(as.character(result$item), names(responses))

  for (j in seq_along(responses)) {
    d <- data.frame(y = responses[[j]], score = score, group = g)
    m1 <- stats::glm(y ~ score, family = stats::binomial(), data = d)
    m2 <- stats::glm(y ~ score + group, family = stats::binomial(), data = d)
    m3 <- stats::glm(y ~ score * group, family = stats::binomial(), data = d)
    ll <- vapply(list(m1, m2, m3), function(m) as.numeric(stats::logLik(m)), numeric(1))
    uniform <- 2 * (ll[2] - ll[1])
    nonuniform <- 2 * (ll[3] - ll[2])
    expect_equal(result$uniform_chisq[j], unname(uniform), tolerance = 0.002)
    expect_equal(result$uniform_p[j], unname(stats::pchisq(uniform, 1, lower.tail = FALSE)), tolerance = 0.002)
    expect_equal(result$nonuniform_chisq[j], unname(nonuniform), tolerance = 0.002)
    expect_equal(result$nonuniform_p[j], unname(stats::pchisq(nonuniform, 1, lower.tail = FALSE)), tolerance = 0.002)
  }
})
