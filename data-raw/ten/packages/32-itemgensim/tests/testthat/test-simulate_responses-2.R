test_that("polytomous category frequencies recover hand-calculated probabilities", {
  n <- 12000L
  theta <- rep(c(0, log(2)), each = n)
  items <- data.frame(a = c(1, 1))
  items$d <- list(c(-log(2), log(2)), c(0, log(3)))

  # GRM: P(Y >= k) = logistic(theta - d[k]); adjacent differences
  # give the category probabilities. GPCM: the unnormalized weights are
  # 1, exp(theta - d[1]), and exp(2 * theta - d[1] - d[2]).
  truth <- list(
    GRM = list(
      rbind(c(1/3, 1/3, 1/3), c(1/5, 3/10, 1/2)),
      rbind(c(1/2, 1/4, 1/4), c(1/3, 4/15, 2/5))
    ),
    GPCM = list(
      rbind(c(1/4, 1/2, 1/4), c(1/9, 4/9, 4/9)),
      rbind(c(3/7, 3/7, 1/7), c(3/13, 6/13, 4/13))
    )
  )
  set.seed(1402)
  for (model in c("GRM", "GPCM")) {
    actual <- simulate_responses(theta = theta, model = model, items = items, D = 1)
    for (j in seq_len(2)) {
      for (i in seq_len(2)) {
        rows <- theta == unique(theta)[i]
        frequencies <- as.numeric(table(factor(actual[rows, j], levels = 0:2))) / n
        expect_lt(max(abs(frequencies - truth[[model]][[j]][i, ])), 0.025)
      }
    }
  }
})
