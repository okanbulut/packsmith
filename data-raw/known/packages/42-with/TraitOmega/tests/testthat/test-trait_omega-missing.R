test_that("trait_omega uses partially observed cases and excludes all-missing cases", {
  set.seed(7231)
  n <- 10000
  general <- rnorm(n)
  groups <- matrix(rnorm(n * 4), nrow = n)
  items <- matrix(rnorm(n * 16, sd = sqrt(0.48)), nrow = n)
  for (j in seq_len(16)) {
    items[, j] <- items[, j] + 0.6 * general + 0.4 * groups[, ceiling(j / 4)]
  }
  colnames(items) <- paste0("i", seq_len(16))
  subscales <- setNames(lapply(seq_len(4), function(k) colnames(items)[(4 * k - 3):(4 * k)]), paste0("g", seq_len(4)))

  # Missingness depends only on the always-observed first subscale: it is MAR.
  # Complete cases are selected to have a narrow range on that subscale.
  items[abs(rowSums(items[, 1:4])) > 1.2, 5:16] <- NA_real_
  result <- trait_omega(items, subscales)
  estimates <- unlist(result[1, c("omega_hierarchical", "omega_total")], use.names = FALSE)
  truth <- c(92.16 / 110.08, 102.4 / 110.08)
  expect_lt(max(abs(estimates - truth)), 0.035)

  all_missing <- matrix(NA_real_, nrow = 25, ncol = 16, dimnames = list(NULL, colnames(items)))
  augmented <- trait_omega(rbind(items, all_missing), subscales)
  augmented_estimates <- unlist(augmented[1, c("omega_hierarchical", "omega_total")], use.names = FALSE)
  expect_lt(max(abs(augmented_estimates - estimates)), 1e-5)
})
