test_that("parallel analysis usually recovers strong factor structures", {
  set.seed(1841)
  n <- 1100L
  p <- 8L
  for (categories in c(2L, 3L)) {
    for (factors in c(1L, 2L)) {
      selected <- integer(3L)
      for (run in seq_along(selected)) {
        latent <- matrix(rnorm(n * factors), nrow = n)
        group <- if (factors == 1L) rep(1L, p) else rep(1:2, each = p / 2L)
        continuous <- 0.92 * latent[, group, drop = FALSE] +
          sqrt(1 - 0.92^2) * matrix(rnorm(n * p), nrow = n)
        if (categories == 2L) {
          responses <- 1L * (continuous > 0)
        } else {
          responses <- 1L * (continuous > qnorm(1 / 3)) +
            1L * (continuous > qnorm(2 / 3))
        }
        selected[run] <- parallel_unidim(responses, iterations = 7L, quantile = 0.95)$n_factors
      }
      expect_gte(sum(selected == factors), 2L,
                 info = paste(categories, "categories,", factors, "generating factors"))
    }
  }
})
