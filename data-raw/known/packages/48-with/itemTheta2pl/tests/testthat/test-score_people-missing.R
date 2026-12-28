test_that('scoring uses only observed responses and rejects missing parameters', {
  pars <- data.frame(item = c('A', 'B', 'C'), a = c(0.8, 1.4, 1.1), b = c(-0.7, 0.3, 1.0))
  responses <- rbind(partial1 = c(1, NA, 0), partial2 = c(NA, 1, NA), empty = c(NA, NA, NA))
  colnames(responses) <- pars$item
  got <- score_people(responses[, c('C', 'A', 'B')], pars)
  expect_equal(as.character(got$person), rownames(responses))
  grid <- seq(-4, 4, length.out = 33)
  for (i in 1:2) {
    observed <- which(!is.na(responses[i, ]))
    weights <- dnorm(grid)
    for (j in observed) {
      p <- plogis(pars$a[j] * (grid - pars$b[j]))
      weights <- weights * if (responses[i, j] == 1) p else (1 - p)
    }
    weights <- weights / sum(weights)
    eap <- sum(grid * weights)
    posterior_sd <- sqrt(sum((grid - eap)^2 * weights))
    expect_equal(got$theta[i], eap, tolerance = 0.002)
    expect_equal(got$se[i], posterior_sd, tolerance = 0.002)
  }
  expect_true(is.na(got$theta[3]))
  expect_true(is.na(got$se[3]))
  for (column in c('item', 'a', 'b')) {
    bad <- pars
    bad[1, column] <- NA
    expect_error(score_people(responses, bad))
  }
})
