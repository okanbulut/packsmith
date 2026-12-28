test_that('MH statistics recover hand-calculated stratified results', {
  # Rows are the three score-1 patterns followed by the three score-2 patterns.
  patterns <- rbind(c(1, 0, 0), c(0, 1, 0), c(0, 0, 1),
                    c(0, 1, 1), c(1, 0, 1), c(1, 1, 0))
  ref <- patterns[rep(seq_len(6), c(6, 3, 1, 1, 3, 6)), , drop = FALSE]
  foc <- patterns[rep(seq_len(6), c(1, 3, 6, 6, 4, 0)), , drop = FALSE]
  responses <- rbind(ref, foc, c(NA, 1, 0), c(0, NA, 1))
  colnames(responses) <- c('target', 'negligible', 'other')
  group <- c(rep('reference', 20), rep('focal', 20), 'reference', 'focal')

  expect_warning(result <- check_mh_dif(responses, group, focal = 'focal'), '2')
  target <- result[match('target', result$item), , drop = FALSE]
  negligible <- result[match('negligible', result$item), , drop = FALSE]

  # Target tables (reference correct, incorrect; focal correct, incorrect):
  # score 1: (6, 4; 1, 9); score 2: (9, 1; 4, 6).
  # Sum observed minus expected = 5; sum of hypergeometric variances = 91/38.
  # The corrected statistic is (5 - 0.5)^2 / (91/38).
  # The common reference/focal odds ratio is (6*9 + 9*6)/(4*1 + 1*4) = 13.5.
  target_chisq <- (5 - 0.5)^2 / (91 / 38)
  expect_equal(target$mh_chisq, target_chisq, tolerance = 0.002)
  expect_equal(target$p_value, stats::pchisq(target_chisq, df = 1, lower.tail = FALSE), tolerance = 0.002)
  expect_equal(target$common_odds_ratio, 13.5, tolerance = 0.002)
  expect_equal(target$delta_mh, -2.35 * log(13.5), tolerance = 0.002)
  expect_true(target$flagged)
  expect_equal(as.character(target$ets_category), 'C')

  # Negligible-item tables: score 1 (3, 7; 3, 7), score 2 (7, 3; 6, 4).
  # Sum observed minus expected = 0.5, so the corrected statistic is zero.
  # The common odds ratio is (3*7 + 7*4)/(7*3 + 3*6) = 49/39.
  expect_equal(negligible$mh_chisq, 0, tolerance = 0.002)
  expect_equal(negligible$p_value, 1, tolerance = 0.002)
  expect_equal(negligible$common_odds_ratio, 49 / 39, tolerance = 0.002)
  expect_equal(negligible$delta_mh, -2.35 * log(49 / 39), tolerance = 0.002)
  expect_false(negligible$flagged)
  expect_equal(as.character(negligible$ets_category), 'A')
})
