test_that("person_lz excludes missing items per respondent and handles undefined variance", {
  responses <- rbind(
    c(1, NA, 0, 1),
    c(NA, 0, 1, NA),
    c(NA, NA, NA, NA),
    c(NA, 1, NA, NA),
    c(1, NA, 0, 0)
  )
  item_params <- data.frame(a = rep(1, 4), b = c(-1, 0, 1, 2))
  theta <- rep(0, nrow(responses))
  result <- person_lz(responses, item_params, theta, model = "2PL", D = 1, critical = 0)

  # For each observed item, the centered log likelihood is
  # (x - p) * log(p / (1 - p)); its variance is
  # p * (1 - p) * log(p / (1 - p))^2.
  p <- stats::plogis(-item_params$b)
  log_odds <- -item_params$b
  observed_rows <- c(1, 2, 5)
  expected <- vapply(observed_rows, function(i) {
    keep <- !is.na(responses[i, ])
    numerator <- sum((responses[i, keep] - p[keep]) * log_odds[keep])
    variance <- sum(p[keep] * (1 - p[keep]) * log_odds[keep]^2)
    numerator / sqrt(variance)
  }, numeric(1))

  expect_equal(nrow(result), 5L)
  expect_equal(result$n_answered, c(3L, 2L, 0L, 1L, 3L))
  expect_equal(result$lz[observed_rows], expected, tolerance = 1e-8)
  expect_equal(result$flagged[observed_rows], expected < 0)
  expect_true(all(is.na(result$lz[c(3, 4)])))
  expect_true(all(is.na(result$flagged[c(3, 4)])))
})
