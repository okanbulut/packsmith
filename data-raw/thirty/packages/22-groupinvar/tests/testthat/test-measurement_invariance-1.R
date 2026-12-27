test_that("continuous invariance indices match DMAR with and without missing responses", {
  set.seed(3101)
  n <- 600
  g <- rep(c("A", "B"), each = n / 2)
  eta <- rnorm(n) + ifelse(g == "B", 0.3, 0)
  dat <- data.frame(
    group = g,
    x1 = eta + rnorm(n, sd = 0.8),
    x2 = eta * ifelse(g == "B", 0.65, 0.9) + rnorm(n, sd = 0.8),
    x3 = eta * ifelse(g == "B", 1.1, 0.8) + ifelse(g == "B", 0.3, 0) + rnorm(n, sd = 0.8),
    x4 = 0.7 * eta + rnorm(n, sd = 0.8)
  )
  incomplete <- dat
  incomplete$x2[sample.int(n, 90)] <- NA_real_
  incomplete$x4[sample.int(n, 100)] <- NA_real_
  model <- "f =~ x1 + x2 + x3 + x4"
  levels <- c("configural", "metric", "scalar")
  indices <- c("cfi", "rmsea", "delta_cfi", "delta_rmsea")

  for (d in list(dat, incomplete)) {
    actual <- measurement_invariance(data = d, model = model, group = "group")
    reference <- DMAR::measurement_invariance(
      data = d, model = model, group = "group", levels = levels,
      estimator = "ML", missing = "fiml"
    )
    expect_equal(as.character(actual$model), levels)
    expect_equal(as.character(reference$level), levels)
    for (index in indices) {
      a <- actual[[index]]
      b <- reference[[index]]
      expected_na <- if (startsWith(index, "delta_")) c(TRUE, FALSE, FALSE) else rep(FALSE, 3)
      expect_equal(is.na(a), expected_na)
      expect_equal(is.na(b), expected_na)
      expect_true(all(is.finite(a[!expected_na])))
      expect_true(all(is.finite(b[!expected_na])))
      expect_lte(max(abs(a[!expected_na] - b[!expected_na])), 1e-6)
    }
  }
})
