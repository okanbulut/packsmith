test_that("scalability_h removes incomplete respondents", {
  responses <- data.frame(
    a = c(0, 0, 0, 1, 1, 1, 1, 0, NA, 1),
    b = c(0, 0, 1, 0, 1, 1, 1, 1, 1, NA),
    c = c(0, 0, 0, 0, 1, 1, 0, 1, 1, 1)
  )
  complete <- responses[complete.cases(responses), , drop = FALSE]
  actual <- scalability_h(responses)
  expected <- scalability_h(complete)

  expect_equal(actual$item_h, expected$item_h, tolerance = 1e-10)
  expect_equal(actual$scale_h, expected$scale_h, tolerance = 1e-10)
})

test_that("scalability_h errors when too few complete respondents remain", {
  responses <- data.frame(
    a = c(0, NA, 1),
    b = c(1, 1, NA),
    c = c(0, 0, 1)
  )
  expect_error(scalability_h(responses))
  expect_error(scalability_h(responses[-1, , drop = FALSE]))
})
