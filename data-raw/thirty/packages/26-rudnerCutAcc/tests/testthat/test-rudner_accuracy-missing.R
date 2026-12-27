test_that("incomplete pairs are excluded with a warning", {
  ability <- c(-1, 0, 1, NA, 2, NA)
  se <- c(0.5, 0.8, 1.2, 0.7, NA, NA)
  cut <- 0.25

  expect_warning(result <- rudner_accuracy(ability, se, cut))
  expected <- mean(pnorm(abs(ability[1:3] - cut) / se[1:3]))
  expect_equal(result, c(accuracy = expected), tolerance = 1e-7)
})

test_that("missing cut score or no complete pairs raises an error", {
  expect_error(rudner_accuracy(c(NA, 1, NA), c(1, NA, NA), 0))
  expect_error(rudner_accuracy(c(-1, 1), c(0.5, 0.5), NA_real_))
})
