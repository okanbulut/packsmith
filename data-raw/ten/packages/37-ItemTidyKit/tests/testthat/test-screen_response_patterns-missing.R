test_that('NA breaks runs and is excluded from sample variability', {
  d <- data.frame(a = c(2, NA, NA), b = c(NA, 3, NA), c = c(2, NA, NA))
  out <- screen_response_patterns(d, items = c('a', 'b', 'c'))
  out <- out[match(1:3, out$row), , drop = FALSE]
  expect_equal(as.numeric(out$n_answered), c(2, 1, 0))
  expect_equal(as.numeric(out$longest_run), c(1, 1, NA))
  expect_equal(as.numeric(out$irv), c(0, NA, NA))
})
