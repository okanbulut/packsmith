test_that("scoring recovers categories and flags unscorable responses", {
  scorer <- train_scorer(
    rep(c("apple apple", "ocean ocean"), each = 6),
    rep(c(0, 1), each = 6),
    score_scale = c(0, 1)
  )
  result <- score_responses(
    scorer, c("apple apple", "ocean ocean", NA_character_, "  ", "zebra")
  )
  expect_equal(nrow(result), 5L)
  expect_equal(as.numeric(result$predicted_score[1:2]), c(0, 1))
  expect_true(all(is.na(result$predicted_score[3:5])))
  expect_false(anyNA(result$status))
  expect_true(all(!result$status[3:5] %in% result$status[1:2]))
})
