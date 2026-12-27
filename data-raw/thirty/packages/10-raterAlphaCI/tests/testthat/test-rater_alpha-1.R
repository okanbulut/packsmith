test_that("alpha agrees with irr at each measurement level", {
  set.seed(101)
  n <- 64L
  truth <- sample(1:5, n, replace = TRUE)
  ratings <- sapply(seq_len(4), function(j) {
    pmax(1, pmin(5, truth + sample(c(-2, -1, 0, 0, 0, 1, 2), n, replace = TRUE)))
  })
  ratings[cbind(1:24, rep(1:4, 6))] <- NA
  ratings[cbind(1:8, rep(2:4, length.out = 8))] <- NA

  for (level in c("nominal", "ordinal", "interval", "ratio")) {
    set.seed(102)
    actual <- rater_alpha(ratings, level = level, conf_level = 0.8, n_boot = 20L)
    expected <- irr::kripp.alpha(t(ratings), method = level)$value
    expect_equal(actual$alpha, expected, tolerance = 1e-8, info = level)
    expect_equal(actual$conf_level, 0.8)
    expect_identical(actual$n_boot, 20L)
  }
})

test_that("interval limits agree with an independent unit bootstrap", {
  set.seed(201)
  n <- 64L
  truth <- sample(1:5, n, replace = TRUE)
  ratings <- sapply(seq_len(4), function(j) {
    pmax(1, pmin(5, truth + sample(c(-2, -1, 0, 0, 0, 1, 2), n, replace = TRUE)))
  })
  ratings[cbind(1:24, rep(1:4, 6))] <- NA
  ratings[cbind(1:8, rep(2:4, length.out = 8))] <- NA

  set.seed(202)
  actual <- rater_alpha(ratings, level = "interval", conf_level = 0.8, n_boot = 100L)
  expected_alpha <- irr::kripp.alpha(t(ratings), method = "interval")$value
  set.seed(203)
  boot_alpha <- replicate(150, {
    rows <- sample.int(nrow(ratings), nrow(ratings), replace = TRUE)
    irr::kripp.alpha(t(ratings[rows, , drop = FALSE]), method = "interval")$value
  })
  expected_limits <- unname(quantile(boot_alpha, c(0.1, 0.9)))

  expect_equal(actual$alpha, expected_alpha, tolerance = 1e-8)
  # The two bootstrap samples are independent; allow for Monte Carlo error.
  expect_equal(c(actual$lower, actual$upper), expected_limits, tolerance = 0.07)
})
