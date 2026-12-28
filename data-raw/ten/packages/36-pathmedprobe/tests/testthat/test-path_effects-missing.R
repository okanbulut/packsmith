test_that("missing model variables are removed before fitting and resampling", {
  set.seed(201)
  n <- 160L
  d <- data.frame(x = stats::rnorm(n), z = stats::rnorm(n))
  d$m <- 0.8 * d$x + 0.4 * d$z + stats::rnorm(n)
  d$y <- 0.3 * d$x + 1.2 * d$m + 0.2 * d$z + stats::rnorm(n)
  d$x[1] <- NA_real_
  d$y[2] <- NA_real_
  d$m[3] <- NA_real_
  d$z[4] <- NA_real_
  d$unused <- NA_real_
  complete <- d[stats::complete.cases(d[, c("x", "y", "m", "z")]), ]

  set.seed(202)
  got <- path_effects(d, x = "x", y = "y", mediators = "m",
                      covariates = "z", bootstrap = 200L)
  set.seed(202)
  ref <- path_effects(complete, x = "x", y = "y", mediators = "m",
                      covariates = "z", bootstrap = 200L)

  expect_equal(got$effects, ref$effects, tolerance = 1e-10)
  expect_equal(got$bootstrap_info$requested, 200L)
  expect_equal(got$bootstrap_info$successful, ref$bootstrap_info$successful)
  expect_equal(got$bootstrap_info$failed, ref$bootstrap_info$failed)
  expect_equal(got$bootstrap_info$successful + got$bootstrap_info$failed, 200L)

  # The plan promises a removal count but does not name its field.
  info <- got$bootstrap_info
  other <- info[setdiff(names(info), c("requested", "successful", "failed"))]
  has_removed_count <- vapply(other, function(z) {
    is.numeric(z) && length(z) == 1L && !is.na(z) && z == 4
  }, logical(1))
  expect_true(any(has_removed_count))
})
