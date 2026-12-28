test_that("corrected correlations agree with point_biserial on complete data", {
  responses <- rbind(
    c(0, 0, 0, 0), c(1, 0, 0, 1), c(0, 1, 0, 1),
    c(1, 1, 0, 0), c(1, 0, 1, 1), c(0, 1, 1, 0),
    c(1, 1, 1, 0), c(1, 1, 1, 1)
  )
  colnames(responses) <- paste0("Q", 1:4)
  result <- item_analysis(responses, group_share = 0.25)
  reference <- mcqAnalysis::point_biserial(
    responses, key = rep(1, ncol(responses)), corrected = TRUE
  )
  expect_equal(
    unname(result$item_rest_correlation[match(colnames(responses), result$item)]),
    unname(reference[colnames(responses)]),
    tolerance = 0.002
  )
})
