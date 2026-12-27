test_that("corrected point-biserials match mcqAnalysis", {
  scores <- matrix(c(
    1, 1, 1, 1,
    1, 1, 1, 0,
    1, 1, 0, 1,
    1, 0, 1, 1,
    0, 1, 1, 1,
    1, 0, 0, 0,
    0, 1, 0, 0,
    0, 0, 1, 0,
    0, 0, 0, 1,
    0, 0, 0, 0
  ), ncol = 4, byrow = TRUE)
  responses <- ifelse(scores == 1, "A", "B")
  colnames(responses) <- paste0("Q", 1:4)
  key <- rep("A", 4)

  actual <- analyze_items(responses, key)
  expected <- mcqAnalysis::point_biserial(responses, key, corrected = TRUE)
  expect_equal(unname(actual$point_biserial), unname(expected), tolerance = 1e-7)
})
