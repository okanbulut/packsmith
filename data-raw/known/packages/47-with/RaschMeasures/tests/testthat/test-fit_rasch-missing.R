test_that("missing responses are excluded from calibration and weighted scoring", {
  set.seed(9124)
  n <- 1600L
  k <- 12L
  theta <- rnorm(n)
  difficulty <- rep(seq(-1.2, 1.2, length.out = 6), 2)
  probability <- plogis(outer(theta, difficulty, "-"))
  responses <- matrix(rbinom(n * k, 1, as.vector(probability)), nrow = n)
  missing_rate <- rep(c(0.60, 0.05), each = 6)
  responses[matrix(runif(n * k) < rep(missing_rate, each = n), nrow = n)] <- NA_real_
  rownames(responses) <- paste0("person", seq_len(n))
  colnames(responses) <- paste0("item", seq_len(k))
  responses <- rbind(responses, missing_person = rep(NA_real_, k))

  result <- fit_rasch(responses)
  b <- result$items$difficulty[match(colnames(responses), result$items$item)]
  abilities <- result$persons$ability[match(rownames(responses), result$persons$person)]
  expect_true(all(is.finite(b)))
  expect_lt(sqrt(mean((b - difficulty)^2)), 0.23)
  expect_lt(abs(mean(b[1:6]) - mean(b[7:12])), 0.18)
  expect_true(is.na(abilities[n + 1L]))

  observed <- rowSums(!is.na(responses[seq_len(n), , drop = FALSE]))
  correct <- rowSums(responses[seq_len(n), , drop = FALSE], na.rm = TRUE)
  selected <- which(observed >= 5 & correct >= 2 & correct <= observed - 2)[1:15]
  expect_false(anyNA(selected))
  for (i in selected) {
    keep <- !is.na(responses[i, ])
    y <- responses[i, keep]
    bi <- b[keep]
    # Warm's weighted-likelihood score is S - sum(p) + I'/ (2 I).
    expected <- uniroot(function(t) {
      p <- plogis(t - bi)
      information <- sum(p * (1 - p))
      information_derivative <- sum(p * (1 - p) * (1 - 2 * p))
      sum(y - p) + information_derivative / (2 * information)
    }, interval = c(-12, 12))$root
    expect_lt(abs(abilities[i] - expected), 0.02)
  }
})

test_that("items without observed variation cause an error", {
  set.seed(726)
  responses <- matrix(rbinom(800, 1, 0.5), nrow = 100)
  all_missing <- responses
  all_missing[, 1] <- NA_real_
  expect_error(fit_rasch(all_missing))

  constant_observed <- responses
  constant_observed[, 1] <- 1
  constant_observed[seq_len(30), 1] <- NA_real_
  expect_error(fit_rasch(constant_observed))
})
