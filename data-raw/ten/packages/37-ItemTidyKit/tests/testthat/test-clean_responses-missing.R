test_that('existing NA remains missing and is not audited as a recode', {
  d <- data.frame(a = c(NA, 9, 5, 1))
  for (replace_invalid in c(FALSE, TRUE)) {
    out <- clean_responses(d, allowed = list(a = c(1, 2)), missing_codes = list(a = 9), invalid_to_na = replace_invalid)
    expect_equal(out$data$a, if (replace_invalid) c(NA, NA, NA, 1) else c(NA, NA, 5, 1))
    expect_equal(sort(as.numeric(out$audit$row)), c(2, 3))
  }
})
