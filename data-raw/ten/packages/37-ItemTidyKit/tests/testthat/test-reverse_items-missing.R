test_that('reverse scoring preserves NA without imputing it', {
  d <- data.frame(a = c(NA, 1, 4), b = c(2, NA, 3))
  out <- reverse_items(d, items = 'a', minimum = c(a = 1), maximum = c(a = 5))
  expect_equal(out$a, c(NA, 5, 2))
  expect_equal(out$b, d$b)
})
