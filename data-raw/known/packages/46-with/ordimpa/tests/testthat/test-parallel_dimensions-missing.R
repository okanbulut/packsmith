test_that("missing respondents are removed with a warning", {
  patterns <- expand.grid(rep(list(0:1), 4))
  dat <- patterns[rep(seq_len(nrow(patterns)), 20L), ]
  dat[1, 1] <- NA
  dat[2, 2] <- NA
  dat[3, c(1, 3)] <- NA
  complete <- dat[stats::complete.cases(dat), ]
  set.seed(2201)
  expect_warning(with_missing <- parallel_dimensions(dat, n_iter = 50L))
  set.seed(2201)
  without_missing <- parallel_dimensions(complete, n_iter = 50L)
  expect_equal(with_missing$n_complete, nrow(dat) - 3L)
  expect_equal(with_missing$n_complete, nrow(complete))
  expect_equal(with_missing$n_factors, without_missing$n_factors)
  expect_equal(with_missing$eigenvalues, without_missing$eigenvalues)
  expect_equal(with_missing$correlation, without_missing$correlation)
})

test_that("insufficient complete responses cause an error", {
  dat <- data.frame(a = c(0, NA, 1), b = c(1, 0, NA))
  set.seed(2202)
  expect_error(suppressWarnings(parallel_dimensions(dat, n_iter = 50L)))
})
