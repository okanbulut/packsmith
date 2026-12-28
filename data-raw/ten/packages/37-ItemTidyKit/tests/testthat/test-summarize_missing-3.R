test_that('missing counts and percentages match the hand-worked table', {
  d <- data.frame(a = c(NA, 1, NA, 2), b = c(1, NA, NA, 2), c = c(NA, 3, 4, 2), other = c(NA, NA, NA, NA))
  out <- summarize_missing(d, items = c('a', 'b', 'c'))
  it <- out$items[match(c('a', 'b', 'c'), out$items$item), , drop = FALSE]
  respondents <- out$respondents[match(1:4, out$respondents$row), , drop = FALSE]
  # Item denominators are 4; respondent denominators are 3.
  expect_equal(nrow(out$items), 3L)
  expect_equal(as.character(it$item), c('a', 'b', 'c'))
  expect_equal(as.numeric(it$n_missing), c(2, 2, 1))
  expect_equal(as.numeric(it$pct_missing), c(50, 50, 25))
  expect_equal(nrow(out$respondents), 4L)
  expect_equal(as.numeric(respondents$row), 1:4 * 1.0)
  expect_equal(as.numeric(respondents$n_missing), c(2, 1, 2, 0))
  expect_equal(as.numeric(respondents$pct_missing), c(200/3, 100/3, 200/3, 0))
})
