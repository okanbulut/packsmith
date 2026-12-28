test_that("trait_omega recovers both population omegas", {
  set.seed(2141)
  n <- 10000
  general <- rnorm(n)
  groups <- matrix(rnorm(n * 4), nrow = n)
  items <- matrix(rnorm(n * 16, sd = sqrt(0.48)), nrow = n)
  for (j in seq_len(16)) {
    items[, j] <- items[, j] + 0.6 * general + 0.4 * groups[, ceiling(j / 4)]
  }
  colnames(items) <- paste0("i", seq_len(16))
  subscales <- setNames(lapply(seq_len(4), function(k) colnames(items)[(4 * k - 3):(4 * k)]), paste0("g", seq_len(4)))

  result <- trait_omega(items, subscales)
  estimates <- unlist(result[1, c("omega_hierarchical", "omega_total")], use.names = FALSE)
  truth <- c(92.16 / 110.08, 102.4 / 110.08)
  expect_lt(max(abs(estimates - truth)), 0.02)
})
