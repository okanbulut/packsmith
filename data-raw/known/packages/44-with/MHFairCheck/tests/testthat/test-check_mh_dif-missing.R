test_that("missing responses and groups are removed before matching", {
  block <- function(row, n) matrix(rep(row, n), nrow = n, byrow = TRUE)
  complete <- rbind(block(c(1, 0), 31), block(c(0, 1), 19),
                    block(c(1, 0), 29), block(c(0, 1), 21))
  colnames(complete) <- c("i1", "i2")
  group <- rep(c("reference", "focal"), each = 50)
  with_missing <- rbind(complete, c(NA, 0), c(1, 0), c(NA, 1))
  missing_group <- c(group, "reference", NA, NA)

  clean <- check_mh_dif(complete, group, "focal")
  actual <- check_mh_dif(with_missing, missing_group, "focal")
  expect_identical(actual$n_excluded, 3L)
  expect_identical(clean$n_excluded, 0L)

  a <- actual$results[match(c("i1", "i2"), actual$results$item), ]
  b <- clean$results[match(c("i1", "i2"), clean$results$item), ]
  for (column in c("odds_ratio", "delta", "chi_square", "p_value", "significant", "ets_class")) {
    expect_equal(a[[column]], b[[column]])
  }
  # The complete-case score-1 table for i1 is (31, 19, 29, 21).
  expect_equal(a$odds_ratio[1], 31 * 21 / (19 * 29), tolerance = 0.002)
  expect_equal(a$delta[1], -2.35 * log(31 * 21 / (19 * 29)), tolerance = 0.002)
})
