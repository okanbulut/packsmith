test_that('cleaning and audit recover the hand-worked entries', {
  d <- data.frame(a = c(1, 9, 5, NA, 2), b = c(2, 1, 8, 9, NA), id = 11:15)
  allowed <- list(a = c(1, 2, 3), b = c(1, 2))
  missing_codes <- list(a = 9, b = 8)
  # Missing codes: (2, a) = 9 and (3, b) = 8.
  # Invalid values: (3, a) = 5 and (4, b) = 9.
  for (replace_invalid in c(FALSE, TRUE)) {
    out <- clean_responses(d, allowed, missing_codes, invalid_to_na = replace_invalid)
    expect_equal(out$data$a, if (replace_invalid) c(1, NA, NA, NA, 2) else c(1, NA, 5, NA, 2))
    expect_equal(out$data$b, if (replace_invalid) c(2, 1, NA, NA, NA) else c(2, 1, NA, 9, NA))
    expect_equal(out$data$id, d$id)
    audit <- out$audit[order(out$audit$row, out$audit$item), , drop = FALSE]
    expect_equal(nrow(audit), 4L)
    expect_equal(as.numeric(audit$row), c(2, 3, 3, 4))
    expect_equal(as.character(audit$item), c('a', 'a', 'b', 'b'))
    expect_equal(as.character(audit$value), c('9', '5', '8', '9'))
    expect_false(anyNA(audit$reason))
    expect_true(all(nzchar(as.character(audit$reason))))
  }
})
