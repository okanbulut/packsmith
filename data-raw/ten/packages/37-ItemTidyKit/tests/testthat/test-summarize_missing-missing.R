test_that('NA values count as missing in both summaries', {
  d <- data.frame(a = c(NA, 1), b = c(2, NA), other = c(NA, NA))
  out <- summarize_missing(d, items = c('a', 'b'))
  it <- out$items[match(c('a', 'b'), out$items$item), , drop = FALSE]
  respondents <- out$respondents[match(1:2, out$respondents$row), , drop = FALSE]
  expect_equal(as.numeric(it$n_missing), c(1, 1))
  expect_equal(as.numeric(it$pct_missing), c(50, 50))
  expect_equal(as.numeric(respondents$n_missing), c(1, 1))
  expect_equal(as.numeric(respondents$pct_missing), c(50, 50))
})
