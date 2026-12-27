test_that("missing indicators use FIML and unusable rows are excluded", {
  set.seed(3102)
  n <- 600
  g <- rep(c("A", "B"), each = n / 2)
  eta <- rnorm(n) + ifelse(g == "B", 0.4, 0)
  dat <- data.frame(
    group = g,
    x1 = eta + rnorm(n, sd = 0.8),
    x2 = eta * ifelse(g == "B", 0.65, 0.9) + rnorm(n, sd = 0.8),
    x3 = eta * ifelse(g == "B", 1.1, 0.8) + ifelse(g == "B", 0.3, 0) + rnorm(n, sd = 0.8),
    x4 = 0.7 * eta + rnorm(n, sd = 0.8)
  )
  items <- c("x1", "x2", "x3", "x4")
  dat$x3[dat$x1 < -0.5] <- NA_real_
  dat$x4[dat$x2 > 0.5] <- NA_real_
  dat$group[c(1:10, 301:310)] <- NA_character_
  dat[c(11:20, 311:320), items] <- NA_real_
  usable <- !is.na(dat$group) & rowSums(!is.na(dat[items])) > 0
  clean <- dat[usable, , drop = FALSE]
  expect_true(any(!complete.cases(clean[items])))
  expect_true(any(!usable))

  model <- "f =~ x1 + x2 + x3 + x4"
  levels <- c("configural", "metric", "scalar")
  actual <- measurement_invariance(data = dat, model = model, group = "group")
  filtered <- measurement_invariance(data = clean, model = model, group = "group")
  reference <- DMAR::measurement_invariance(
    data = clean, model = model, group = "group", levels = levels,
    estimator = "ML", missing = "fiml"
  )
  expect_equal(as.character(actual$model), levels)
  expect_equal(as.character(filtered$model), levels)
  expect_equal(as.character(reference$level), levels)
  for (index in c("cfi", "rmsea", "delta_cfi", "delta_rmsea")) {
    expected_na <- if (startsWith(index, "delta_")) c(TRUE, FALSE, FALSE) else rep(FALSE, 3)
    a <- actual[[index]]
    b <- filtered[[index]]
    r <- reference[[index]]
    expect_equal(is.na(a), expected_na)
    expect_equal(is.na(b), expected_na)
    expect_equal(is.na(r), expected_na)
    expect_true(all(is.finite(a[!expected_na])))
    expect_true(all(is.finite(b[!expected_na])))
    expect_true(all(is.finite(r[!expected_na])))
    expect_lte(max(abs(a[!expected_na] - b[!expected_na])), 1e-6)
    expect_lte(max(abs(a[!expected_na] - r[!expected_na])), 1e-6)
  }
})
