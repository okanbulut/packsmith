test_that('missing groups and item responses are excluded before scoring all items', {
  set.seed(3201)
  n <- 600
  group <- rep(c('reference', 'focal'), each = n / 2)
  ability <- rnorm(n)
  responses <- as.data.frame(sapply(seq_len(6), function(j) {
    rbinom(n, 1, plogis(ability + 0.15 * j + 0.5 * (group == 'focal') * (j == 1)))
  }))
  names(responses) <- paste0('item', seq_len(ncol(responses)))
  responses[1:12, 2] <- NA
  responses[301:315, 5] <- NA
  group[20:25] <- NA
  keep <- stats::complete.cases(responses, group)

  actual <- logistic_dif(responses, group, focal = 'focal')
  filtered <- logistic_dif(responses[keep, , drop = FALSE], group[keep], focal = 'focal')
  actual <- actual[match(names(responses), actual$item), , drop = FALSE]
  filtered <- filtered[match(names(responses), filtered$item), , drop = FALSE]
  expect_equal(as.character(actual$item), names(responses))
  expect_equal(as.numeric(actual$n), rep(as.numeric(sum(keep)), ncol(responses)))
  for (column in c('uniform_chisq', 'uniform_p', 'nonuniform_chisq', 'nonuniform_p',
                   'overall_chisq', 'overall_p', 'delta_nagelkerke_r2', 'magnitude')) {
    expect_equal(actual[[column]], filtered[[column]], tolerance = 0.002)
  }

  clean <- responses[keep, , drop = FALSE]
  d <- data.frame(y = clean[[1]], score = rowSums(clean),
                  group = as.integer(group[keep] == 'focal'))
  m1 <- stats::glm(y ~ score, family = stats::binomial(), data = d)
  m2 <- stats::glm(y ~ score + group, family = stats::binomial(), data = d)
  m3 <- stats::glm(y ~ score * group, family = stats::binomial(), data = d)
  ll <- vapply(list(m1, m2, m3), function(m) as.numeric(stats::logLik(m)), numeric(1))
  expected <- c(2 * (ll[2] - ll[1]), 2 * (ll[3] - ll[2]), 2 * (ll[3] - ll[1]))
  expect_equal(unname(as.numeric(actual[1, c('uniform_chisq', 'nonuniform_chisq', 'overall_chisq')])), expected, tolerance = 0.002)
})

test_that('excluding missing data cannot leave only one group', {
  set.seed(3202)
  responses <- as.data.frame(matrix(rbinom(400, 1, 0.5), ncol = 4))
  names(responses) <- paste0('item', seq_len(ncol(responses)))
  group <- rep(c('reference', 'focal'), each = 50)
  responses[group == 'focal', 2] <- NA
  expect_error(logistic_dif(responses, group, focal = 'focal'), regexp = '.')
})
