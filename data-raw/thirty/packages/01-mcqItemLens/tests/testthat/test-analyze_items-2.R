test_that("hand-calculated item statistics and threshold boundaries are recovered", {
  responses <- matrix(c(
    1, 1, 1,
    1, 1, 0,
    1, 0, 1,
    0, 1, 0,
    0, 0, 1,
    0, 0, 0
  ), ncol = 3, byrow = TRUE, dimnames = list(NULL, c("Q1", "Q2", "Q3")))
  key <- c(1, 1, 1)

  # Total scores are 3, 2, 2, 1, 1, 0. With group_pct = 0.5,
  # the top and bottom three are separated without a boundary tie.
  # Each item has 3/6 correct; top-minus-bottom proportions are
  # 3/3 - 0/3, 2/3 - 1/3, and 2/3 - 1/3.
  # Correlating each item with its rest score gives 1/sqrt(3), 0, 0.
  result <- analyze_items(responses, key, group_pct = 0.5)
  expect_equal(nrow(result), 3L)
  expect_equal(unname(result$n), rep(6, 3))
  expect_equal(unname(result$difficulty), rep(0.5, 3))
  expect_equal(unname(result$upper_lower), c(1, 1/3, 1/3), tolerance = 1e-7)
  expect_equal(unname(result$point_biserial), c(1/sqrt(3), 0, 0), tolerance = 1e-7)
  expect_equal(unname(result$weak), c(FALSE, TRUE, TRUE))

  # Equality at each acceptable limit is not weak.
  boundary <- analyze_items(responses, key, group_pct = 0.5,
                            difficulty_range = c(0.5, 0.5),
                            min_discrimination = 1/3,
                            min_point_biserial = 0)
  expect_equal(unname(boundary$weak), c(FALSE, FALSE, FALSE))

  discr <- analyze_items(responses, key, group_pct = 0.5,
                         difficulty_range = c(0, 1),
                         min_discrimination = 1/3 + 1e-5,
                         min_point_biserial = -1)
  expect_equal(unname(discr$weak), c(FALSE, TRUE, TRUE))
  pb <- analyze_items(responses, key, group_pct = 0.5,
                      difficulty_range = c(0, 1),
                      min_discrimination = -1,
                      min_point_biserial = 1e-5)
  expect_equal(unname(pb$weak), c(FALSE, TRUE, TRUE))
  low <- analyze_items(responses, key, group_pct = 0.5,
                       difficulty_range = c(0.51, 1),
                       min_discrimination = -1, min_point_biserial = -1)
  high <- analyze_items(responses, key, group_pct = 0.5,
                        difficulty_range = c(0, 0.49),
                        min_discrimination = -1, min_point_biserial = -1)
  expect_equal(unname(low$weak), rep(TRUE, 3))
  expect_equal(unname(high$weak), rep(TRUE, 3))
})

test_that("undefined correlations produce the specified weak flags", {
  # Q1 varies but its rest score is constant; Q2 itself is constant.
  responses <- cbind(Q1 = c(1, 1, 0, 0), Q2 = c(1, 1, 1, 1))
  permissive <- analyze_items(responses, c(1, 1), group_pct = 0.5,
                               difficulty_range = c(0, 1),
                               min_discrimination = -1,
                               min_point_biserial = -1)
  expect_equal(unname(permissive$difficulty), c(0.5, 1))
  expect_true(all(is.na(permissive$point_biserial)))
  expect_equal(unname(permissive$weak), c(NA, NA))

  # Q2 is definitely weak because its difficulty exceeds the default limit,
  # even though its correlation is undefined. Q1 has no triggered flag.
  flagged <- analyze_items(responses, c(1, 1), group_pct = 0.5)
  expect_equal(unname(flagged$weak), c(NA, TRUE))
})
