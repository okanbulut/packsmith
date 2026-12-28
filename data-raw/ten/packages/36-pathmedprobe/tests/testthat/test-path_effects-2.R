test_that("a moderated first path recovers the interaction and conditional indirect effects", {
  set.seed(301)
  n <- 6000L
  d <- data.frame(x = stats::rnorm(n), w = stats::rnorm(n))
  d$m <- 0.9 * d$x + 0.25 * d$x * d$w + 0.3 * d$w + stats::rnorm(n)
  d$y <- 0.1 * d$x + 1.7 * d$m + stats::rnorm(n)

  # The plan does not specify the encoding of moderated paths. This call
  # assumes that a named moderator maps to a two-variable path in order.
  set.seed(302)
  got <- path_effects(d, x = "x", y = "y", mediators = "m",
                      moderators = list(w = c("x", "m")),
                      moderator_values = list(w = c(-1, 0, 1)),
                      bootstrap = 100L)

  # Interaction is 0.25; conditional indirect effects are
  # (0.9 + 0.25*w) * 1.7 at w = -1, 0, 1.
  truth <- c(0.25, (0.9 + 0.25 * c(-1, 0, 1)) * 1.7)
  estimates <- got$effects$estimate
  idx <- vapply(truth, function(z) which.min(abs(estimates - z)), integer(1))
  expect_equal(length(unique(idx)), length(truth))
  expect_lt(max(abs(estimates[idx] - truth)), 0.10)
})
