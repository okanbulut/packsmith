test_that("missing accuracy and response time propagate itemwise", {
  accuracy <- rbind(c(NA_real_, 1, 0, 0, NA_real_), c(1, 0, 1, 1, 0))
  response_time <- rbind(c(2, NA_real_, 4, NA_real_, NA_real_), c(NA_real_, 2, 4, 2, 5))
  dimnames(accuracy) <- list(c("person1", "person2"), paste0("item", 1:5))
  expected <- rbind(c(NA_real_, NA_real_, 0, NA_real_, NA_real_), c(NA_real_, 0, 0.25, 0.5, 0))
  dimnames(expected) <- dimnames(accuracy)
  expect_equal(score_responses(accuracy, response_time), expected)
})
