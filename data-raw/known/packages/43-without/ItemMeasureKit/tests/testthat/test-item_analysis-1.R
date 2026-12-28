test_that("corrected correlations agree with point_biserial on complete data", {
  responses <- matrix(c(
    0, 0, 0, 0,
    1, 0, 0, 0,
    0, 1, 0, 0,
    1, 1, 0, 0,
    0, 0, 1, 0,
    1, 0, 1, 1,
    0, 1, 1, 1,
    1, 1, 1, 1
  ), ncol = 4, byrow = TRUE,
  dimnames = list(NULL, c("A", "B", "C", "D")))

  observed <- item_analysis(responses)
  reference <- mcqAnalysis::point_biserial(
    responses, key = rep(1, ncol(responses)), corrected = TRUE
  )
  expect_equal(
    unname(observed$item_rest_correlation),
    unname(reference[as.character(observed$item)]),
    tolerance = 0.002
  )
})
