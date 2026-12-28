test_that("binary eigenvalues and consecutive retention follow Horn's rule", {
  # In this balanced table, the first two binary items have Pearson
  # correlation 0.5; the others are independent. Thresholded-normal
  # theory gives their latent correlation sin(pi * 0.5 / 2).
  patterns <- expand.grid(rep(list(0:1), 5))
  weights <- ifelse(patterns[[1]] == patterns[[2]], 3L, 1L)
  dat <- patterns[rep(seq_len(nrow(patterns)), weights * 20L), ]
  set.seed(1101)
  result <- parallel_dimensions(dat, n_iter = 30L)
  ev <- result$eigenvalues
  r <- sin(pi / 4)
  expect_equal(ev$observed, c(1 + r, 1, 1, 1, 1 - r), tolerance = 0.002)
  expect_equal(result$n_factors, 1L)
  expect_equal(ev$exceeds, ev$observed > ev$reference_95)
  expect_equal(result$n_factors, as.integer(sum(cumprod(as.integer(ev$observed > ev$reference_95)))))
  # The fourth component exceeds its reference despite an earlier failure.
  expect_false(ev$observed[2] > ev$reference_95[2])
  expect_true(ev$observed[4] > ev$reference_95[4])
})

test_that("ordinal eigenvalues recover a two-factor population", {
  set.seed(1102)
  n <- 2400L
  rho <- 0.7
  factors <- matrix(rnorm(n * 2L), ncol = 2L)
  errors <- matrix(rnorm(n * 4L), ncol = 4L)
  latent <- sqrt(rho) * factors[, c(1, 1, 2, 2)] + sqrt(1 - rho) * errors
  cuts <- qnorm(c(0.25, 0.5, 0.75))
  dat <- as.data.frame(apply(latent, 2L, function(x) findInterval(x, cuts) + 1L))
  set.seed(1103)
  result <- parallel_dimensions(dat, n_iter = 30L)
  ev <- result$eigenvalues
  # The population correlation matrix has two independent 2-by-2 blocks.
  expect_lt(max(abs(ev$observed - c(1.7, 1.7, 0.3, 0.3))), 0.14)
  expect_equal(result$n_factors, 2L)
  expect_equal(ev$exceeds, ev$observed > ev$reference_95)
  expect_equal(result$n_factors, as.integer(sum(cumprod(as.integer(ev$observed > ev$reference_95)))))
})
