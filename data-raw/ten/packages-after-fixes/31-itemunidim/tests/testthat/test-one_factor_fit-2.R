test_that("categorical CFA recovers loadings and distinguishes factor structures", {
  set.seed(4102)
  n <- 1300
  truth <- c(0.70, 0.75, 0.80, 0.70, 0.75, 0.80)

  simulate_items <- function(two_factor, ordinal) {
    z1 <- stats::rnorm(n)
    z2 <- if (two_factor) 0.1 * z1 + sqrt(1 - 0.1^2) * stats::rnorm(n) else z1
    latent <- sapply(seq_along(truth), function(j) {
      z <- if (j <= 3L) z1 else z2
      truth[j] * z + sqrt(1 - truth[j]^2) * stats::rnorm(n)
    })
    breaks <- if (ordinal) c(-Inf, -0.7, 0, 0.7, Inf) else c(-Inf, 0, Inf)
    x <- apply(latent, 2, function(v) as.integer(cut(v, breaks = breaks)))
    colnames(x) <- paste0("item", seq_len(ncol(x)))
    x
  }

  null_p <- numeric()
  for (ordinal in c(FALSE, TRUE)) {
    estimates <- matrix(NA_real_, nrow = 8, ncol = length(truth))
    for (r in seq_len(nrow(estimates))) {
      x <- simulate_items(FALSE, ordinal)
      result <- one_factor_fit(x)
      tab <- result$loadings
      numeric_columns <- which(vapply(tab, is.numeric, logical(1)))
      estimates[r, ] <- abs(tab[[numeric_columns[1]]][match(colnames(x), tab$item)])
      null_p <- c(null_p, unname(result$fit[["p_value"]]))
    }
    expect_lt(max(abs(colMeans(estimates) - truth)), 0.06)

    alternative_p <- replicate(4, {
      x <- simulate_items(TRUE, ordinal)
      unname(one_factor_fit(x)$fit[["p_value"]])
    })
    expect_gte(sum(alternative_p < 0.05), 3)
  }

  # With only 16 null repetitions, the rejection rate is imprecisely estimated.
  expect_gt(stats::binom.test(sum(null_p < 0.05), length(null_p),
                             p = 0.05, alternative = "greater")$p.value, 0.01)
  expect_gt(stats::ks.test(null_p, "punif")$p.value, 0.001)
})
