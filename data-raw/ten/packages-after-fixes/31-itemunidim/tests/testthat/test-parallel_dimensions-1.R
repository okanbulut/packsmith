test_that("parallel analysis recovers clear one- and two-factor structures", {
  set.seed(4101)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  simulate_items <- function(n, factors, ordinal) {
    z1 <- stats::rnorm(n)
    z2 <- if (factors == 1L) z1 else stats::rnorm(n)
    latent <- sapply(seq_len(6), function(j) {
      z <- if (j <= 3L) z1 else z2
      0.85 * z + sqrt(1 - 0.85^2) * stats::rnorm(n)
    })
    breaks <- if (ordinal) c(-Inf, -0.7, 0, 0.7, Inf) else c(-Inf, 0, Inf)
    x <- apply(latent, 2, function(v) as.integer(cut(v, breaks = breaks)))
    colnames(x) <- paste0("item", seq_len(ncol(x)))
    x
  }

  for (ordinal in c(FALSE, TRUE)) {
    for (factors in 1:2) {
      estimates <- replicate(3, {
        x <- simulate_items(1500, factors, ordinal)
        parallel_dimensions(x, iterations = 10)$n_factors
      })
      expect_gte(sum(estimates == factors), 2)
    }
  }
})
