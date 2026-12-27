test_that("missing respondents are excluded before scoring and fitting", {
  set.seed(2025)
  n <- 400L
  score <- stats::rnorm(n)
  group <- rep(c(0, 1), length.out = n)
  responses <- as.data.frame(replicate(4, stats::rbinom(n, 1, stats::plogis(score))))
  names(responses) <- paste0("item", seq_len(ncol(responses)))

  responses[1, 1] <- NA
  group[2] <- NA
  score[3] <- NA
  # An overlap must not be counted as a fourth excluded respondent.
  responses[2, 2] <- NA

  keep <- stats::complete.cases(responses, group, score)
  expect_warning(
    actual <- logistic_dif(responses, group, focal = 1, match = score),
    regexp = "\\b3\\b"
  )
  expected <- logistic_dif(responses[keep, , drop = FALSE], group[keep],
                           focal = 1, match = score[keep])
  expect_equal(actual, expected, tolerance = 1e-8)
  expect_equal(unname(actual$n), rep(n - 3L, ncol(responses)))

  # Without a supplied match, total scores are calculated after exclusion.
  keep_default <- stats::complete.cases(responses, group)
  expect_warning(
    actual_default <- logistic_dif(responses, group, focal = 1),
    regexp = "\\b2\\b"
  )
  expected_default <- logistic_dif(responses[keep_default, , drop = FALSE],
                                   group[keep_default], focal = 1)
  expect_equal(actual_default, expected_default, tolerance = 1e-8)
  expect_equal(unname(actual_default$n), rep(n - 2L, ncol(responses)))
})
