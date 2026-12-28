test_that('missing responses and groups are removed before scoring', {
  patterns <- rbind(c(1, 0, 0), c(0, 1, 0), c(0, 0, 1),
                    c(0, 1, 1), c(1, 0, 1), c(1, 1, 0))
  ref <- patterns[rep(seq_len(6), c(6, 3, 1, 1, 3, 6)), , drop = FALSE]
  foc <- patterns[rep(seq_len(6), c(1, 3, 6, 6, 4, 0)), , drop = FALSE]
  complete <- rbind(ref, foc)
  colnames(complete) <- c('target', 'negligible', 'other')
  group <- c(rep('reference', 20), rep('focal', 20))
  expected <- check_mh_dif(complete, group, focal = 'focal')

  # The last three respondents have a missing response, a missing group,
  # and both missing, respectively: exactly three respondents are removed.
  with_missing <- rbind(complete, c(NA, 1, 0), c(1, 0, 1), c(0, NA, 1))
  group_missing <- c(group, 'reference', NA, NA)
  expect_warning(actual <- check_mh_dif(with_missing, group_missing, focal = 'focal'), '3')

  idx <- match(expected$item, actual$item)
  expect_false(anyNA(idx))
  for (column in c('mh_chisq', 'p_value', 'flagged', 'common_odds_ratio',
                   'delta_mh', 'ets_category')) {
    expect_equal(actual[[column]][idx], expected[[column]])
  }
})
