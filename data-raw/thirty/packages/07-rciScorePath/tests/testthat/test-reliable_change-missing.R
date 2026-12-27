test_that("missing scores preserve people and the shared standard error", {
  pre <- c(10, NA, 30, 20, NA)
  post <- c(30, 50, NA, 20, NA)
  # The observed pre scores 10, 30, 20 have sample SD 10, even though
  # one of their corresponding post scores is missing.
  for (reference in list(NULL, 10)) {
    result <- reliable_change(pre, post, reliability = 0.5,
                              reference_sd = reference)
    expect_equal(nrow(result), 5L)
    expect_equal(result$pre, pre)
    expect_equal(result$post, post)
    expect_equal(result$change, c(20, NA, NA, 0, NA))
    expect_equal(result$standard_error_difference, rep(10, 5))
    expect_equal(result$rci, c(2, NA, NA, 0, NA))
    expect_equal(as.character(result$classification),
                 c("improved", NA, NA, "unchanged", NA))
  }
})

test_that("missing settings and insufficient reference data cause errors", {
  expect_error(reliable_change(c(1, 2), c(2, 3), reliability = NA,
                               reference_sd = 1))
  expect_error(reliable_change(c(1, 2), c(2, 3), reliability = 0.5,
                               reference_sd = NA))
  expect_error(reliable_change(c(1, 2), c(2, 3), reliability = 0.5,
                               reference_sd = 1, confidence = NA))
  expect_error(reliable_change(c(1, 2), c(2, 3), reliability = 0.5,
                               reference_sd = 1, higher_is_better = NA))
  expect_error(reliable_change(c(NA, NA), c(1, 2), reliability = 0.5))
  expect_error(reliable_change(c(10, NA), c(1, 2), reliability = 0.5))
  expect_error(reliable_change(c(10, 10, NA), c(1, 2, 3), reliability = 0.5))
})
