test_that("training recovers two separable score categories", {
  # Each class has its own repeated word, with no overlap between classes.
  responses <- rep(c("apple apple", "ocean ocean"), each = 6)
  scores <- rep(c(0, 1), each = 6)
  scorer <- train_scorer(responses, scores, score_scale = c(0, 1))
  result <- score_responses(scorer, c("apple apple", "ocean ocean"))
  expect_equal(as.numeric(result$predicted_score), c(0, 1))
})
