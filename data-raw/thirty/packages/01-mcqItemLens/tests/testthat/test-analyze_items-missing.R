test_that("incomplete respondents are removed for every item and missing keys are rejected", {
  complete <- matrix(c(
    1, 1, 1,
    1, 1, 0,
    1, 0, 1,
    0, 1, 0,
    0, 0, 1,
    0, 0, 0
  ), ncol = 3, byrow = TRUE, dimnames = list(NULL, c("Q1", "Q2", "Q3")))
  responses <- rbind(complete, c(1, NA, 1), c(NA, 0, 0))
  key <- c(1, 1, 1)

  result <- analyze_items(responses, key, group_pct = 0.5)
  clean_result <- analyze_items(complete, key, group_pct = 0.5)
  expect_equal(result, clean_result)
  expect_equal(unname(result$n), rep(6, 3))
  expect_equal(unname(result$difficulty), rep(0.5, 3))
  expect_equal(unname(result$upper_lower), c(1, 1/3, 1/3), tolerance = 1e-7)
  expect_equal(unname(result$point_biserial), c(1/sqrt(3), 0, 0), tolerance = 1e-7)
  expect_equal(unname(result$weak), c(FALSE, TRUE, TRUE))
  expect_error(analyze_items(responses, c(1, NA, 1), group_pct = 0.5))
})
