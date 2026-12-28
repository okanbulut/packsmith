test_that("unanswered students and item-specific missing values are excluded", {
  responses <- matrix(c(
    0, 0, NA,
    0, 1, NA,
    1, 0, 1,
    1, 1, 1,
    NA, NA, NA
  ), ncol = 3, byrow = TRUE,
  dimnames = list(NULL, c("A", "B", "C")))
  result <- item_analysis(responses, group_pct = 0.5)
  result <- result[match(colnames(responses), result$item), ]

  # The four eligible scores are 0, 1/2, 2/3 and 1.
  expect_equal(unname(result$n_answered), c(4, 4, 2))
  expect_equal(unname(result$difficulty), c(1/2, 1/2, 1))
  expect_equal(unname(result$n_correlation), c(4, 4, 2))
  expect_true(is.na(result$item_rest_correlation[3]))
  expect_equal(unname(result$n_upper), c(2, 2, 2))
  expect_equal(unname(result$n_lower), c(2, 2, 0))
  expect_equal(unname(result$upper_proportion), c(1, 1/2, 1))
  expect_equal(unname(result$lower_proportion), c(0, 1/2, NA_real_))
  expect_equal(unname(result$discrimination), c(1, 0, NA_real_))
})

test_that("fewer than two eligible students have no extreme-group proportions", {
  responses <- matrix(c(1, NA, NA, NA), ncol = 2, byrow = TRUE,
                      dimnames = list(NULL, c("A", "B")))
  result <- item_analysis(responses)
  result <- result[match(colnames(responses), result$item), ]
  expect_equal(unname(result$n_answered), c(1, 0))
  expect_equal(result$difficulty[1], 1)
  expect_true(is.na(result$difficulty[2]))
  expect_equal(unname(result$n_correlation), c(0, 0))
  expect_true(all(is.na(result$item_rest_correlation)))
  expect_true(all(is.na(result$upper_proportion)))
  expect_true(all(is.na(result$lower_proportion)))
  expect_true(all(is.na(result$discrimination)))
})
