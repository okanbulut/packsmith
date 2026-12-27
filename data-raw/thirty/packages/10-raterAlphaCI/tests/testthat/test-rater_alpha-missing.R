test_that("missing ratings and units with fewer than two ratings are omitted from alpha", {
  ratings <- rbind(
    c(1, 1, 2),
    c(1, 2, 2),
    c(2, 2, NA),
    c(1, NA, 1),
    c(2, NA, NA),
    c(NA, NA, NA)
  )
  set.seed(301)
  actual <- suppressWarnings(rater_alpha(ratings, level = "nominal", n_boot = 300L))
  set.seed(302)
  complete_units <- suppressWarnings(rater_alpha(ratings[1:4, , drop = FALSE], level = "nominal", n_boot = 300L))

  # The four contributing units contain 10 ratings, five of each category.
  # Observed disagreement is 4/10; expected disagreement is 50/90.
  # Alpha is therefore 1 - (4/10)/(50/90) = 0.28.
  expect_equal(actual$alpha, 0.28, tolerance = 1e-8)
  expect_equal(actual$alpha, complete_units$alpha, tolerance = 1e-8)
})

test_that("bootstrap resamples units with their missingness retained", {
  categories <- rep(1:4, 5)
  agreeing <- cbind(categories, categories, categories, categories)
  disagreeing <- cbind(categories, categories %% 4 + 1, NA, NA)
  singletons <- cbind(rep(1:4, length.out = 10), NA, NA, NA)
  ratings <- rbind(agreeing, disagreeing, singletons)

  set.seed(401)
  actual <- rater_alpha(ratings, level = "nominal", conf_level = 0.8, n_boot = 600L)
  expected_alpha <- irr::kripp.alpha(t(ratings), method = "nominal")$value
  set.seed(402)
  boot_alpha <- replicate(900, {
    rows <- sample.int(nrow(ratings), nrow(ratings), replace = TRUE)
    irr::kripp.alpha(t(ratings[rows, , drop = FALSE]), method = "nominal")$value
  })
  expected_limits <- unname(quantile(boot_alpha, c(0.1, 0.9)))

  expect_equal(actual$alpha, expected_alpha, tolerance = 1e-8)
  # Independent bootstrap samples have Monte Carlo variation.
  expect_equal(c(actual$lower, actual$upper), expected_limits, tolerance = 0.07)
})

test_that("uncalculable alpha and interval produce NA and a warning", {
  ratings <- rbind(c(1, NA, NA), c(NA, 2, NA), c(NA, NA, NA))
  set.seed(501)
  expect_warning(result <- rater_alpha(ratings, n_boot = 100L))
  expect_true(is.na(result$alpha))
  expect_true(is.na(result$lower))
  expect_true(is.na(result$upper))
})
