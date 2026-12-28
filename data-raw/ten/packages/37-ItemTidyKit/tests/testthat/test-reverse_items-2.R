test_that('reverse scores match mirt on a specified common range', {
  d <- data.frame(a = c(1, 2, NA, 3), b = c(4, NA, 2, 3), other = c(10, 20, 30, 40))
  got <- reverse_items(d, items = c('a', 'b'), minimum = c(a = 1, b = 1), maximum = c(a = 5, b = 5))
  ref_data <- rbind(d, data.frame(a = c(1, 5), b = c(1, 5), other = c(NA_real_, NA_real_)))
  ref <- mirt::reverse.score(ref_data, which = c('a', 'b'), range = list(a = c(1, 5), b = c(1, 5)), append = '')
  ref <- ref[seq_len(nrow(d)), , drop = FALSE]
  expect_equal(as.numeric(got$a), as.numeric(ref[, 1]), tolerance = 0.002)
  expect_equal(as.numeric(got$b), as.numeric(ref[, 2]), tolerance = 0.002)
  expect_equal(got$other, d$other)
})
