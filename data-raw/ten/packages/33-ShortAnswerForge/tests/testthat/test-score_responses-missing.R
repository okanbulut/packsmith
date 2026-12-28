test_that("missing responses remain in place and require review", {
  scorer <- train_scorer(
    rep(c("apple apple", "ocean ocean"), each = 6),
    rep(c(0, 1), each = 6), score_scale = c(0, 1)
  )
  result <- score_responses(scorer, c("apple apple", NA_character_, "ocean ocean"))
  expect_equal(nrow(result), 3L)
  expect_equal(as.numeric(result$predicted_score[c(1, 3)]), c(0, 1))
  expect_true(is.na(result$predicted_score[2]))
  expect_false(anyNA(result$status))
  expect_false(result$status[2] %in% result$status[c(1, 3)])
})
