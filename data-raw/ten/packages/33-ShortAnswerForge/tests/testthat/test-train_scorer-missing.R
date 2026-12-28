test_that("training excludes missing and unusable pairs", {
  clean_responses <- rep(c("apple apple", "ocean ocean"), each = 4)
  clean_scores <- rep(c(0, 1), each = 4)
  responses <- c(clean_responses, rep(NA_character_, 20), rep("rogue", 20), " ", "!!!")
  scores <- c(clean_scores, rep(0, 20), rep(NA_real_, 20), 0, 1)
  scorer <- train_scorer(responses, scores, score_scale = c(0, 1))
  clean_scorer <- train_scorer(clean_responses, clean_scores, score_scale = c(0, 1))
  new_responses <- c("apple apple", "ocean ocean", "rogue")
  result <- score_responses(scorer, new_responses)
  clean_result <- score_responses(clean_scorer, new_responses)
  expect_equal(as.numeric(result$predicted_score[1:2]), c(0, 1))
  expect_equal(result$predicted_score, clean_result$predicted_score)
  expect_true(is.na(result$predicted_score[3]))
  expect_false(is.na(result$status[3]))
  expect_false(result$status[3] %in% result$status[1:2])
  # Count field names are unspecified, so inspect numeric leaves of the list.
  numeric_leaves <- function(x) {
    if (is.numeric(x)) return(as.numeric(x))
    if (is.list(x)) return(unlist(lapply(x, numeric_leaves), use.names = FALSE))
    numeric()
  }
  values <- numeric_leaves(scorer)
  expect_true(any(values == 8, na.rm = TRUE))
  expect_true(any(values == 42, na.rm = TRUE))
})

test_that("training stops when missing pairs leave only one category", {
  expect_error(train_scorer(c("apple", "ocean"), c(0, NA_real_)))
})
