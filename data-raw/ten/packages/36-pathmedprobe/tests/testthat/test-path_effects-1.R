test_that("simple mediation agrees with psych and independent bootstrap calculations", {
  set.seed(101)
  n <- 320L
  d <- data.frame(x = stats::rnorm(n))
  d$m <- 0.8 * d$x + stats::rnorm(n)
  d$y <- 0.3 * d$x + 1.5 * d$m + stats::rnorm(n)

  set.seed(102)
  got <- path_effects(d, x = "x", y = "y", mediators = "m",
                      bootstrap = 600L, level = 0.95)
  set.seed(103)
  ref <- psych::mediate(y = "y", x = "x", m = "m", data = d,
                        n.iter = 600L, alpha = 0.05, plot = FALSE)

  # cprime includes the intercept first; ab is the product a*b.
  target <- c(as.numeric(ref$a), as.numeric(ref$b),
              as.numeric(ref$cprime[2, 1]), as.numeric(ref$ab))
  e <- got$effects
  # The plan does not specify the encoding of effect and path labels.
  idx <- vapply(target, function(z) which.min(abs(e$estimate - z)), integer(1))
  expect_equal(length(unique(idx)), length(target))
  expect_equal(unname(e$estimate[idx]), unname(target), tolerance = 0.002)

  # Independently resample rows and fit the two unstandardized regressions.
  set.seed(104)
  draws <- replicate(1000L, {
    s <- sample.int(n, n, replace = TRUE)
    a <- stats::lm.fit(cbind(1, d$x[s]), d$m[s])$coefficients[2]
    by <- stats::lm.fit(cbind(1, d$x[s], d$m[s]), d$y[s])$coefficients
    c(a, by[3], by[2])
  })
  path_ci <- apply(draws, 1, stats::quantile, probs = c(0.025, 0.975))
  got_path_ci <- rbind(e$conf_low[idx[1:3]], e$conf_high[idx[1:3]])
  expect_lt(max(abs(got_path_ci - path_ci)), 0.10)

  psych_ci <- sort(as.numeric(ref$boot$ci.ab[, 1]))
  got_indirect_ci <- c(e$conf_low[idx[4]], e$conf_high[idx[4]])
  expect_lt(max(abs(got_indirect_ci - psych_ci)), 0.10)
})
