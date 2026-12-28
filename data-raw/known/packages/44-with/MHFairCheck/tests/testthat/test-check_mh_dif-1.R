test_that("MH recovers substantial DIF in both directions and omits uninformative strata", {
  block <- function(row, n) matrix(rep(row, n), nrow = n, byrow = TRUE)
  responses <- rbind(
    block(c(1, 0, 0), 80), block(c(0, 1, 0), 20),
    block(c(1, 0, 0), 20), block(c(0, 1, 0), 80),
    block(c(1, 1, 0), 5),
    c(0, 0, 0), c(0, 0, 0), c(1, 1, 1), c(1, 1, 1)
  )
  colnames(responses) <- c("i1", "i2", "i3")
  group <- c(rep("reference", 100), rep("focal", 100),
             rep("reference", 5), "reference", "focal", "reference", "focal")

  out <- check_mh_dif(responses, group, "focal")
  r <- out$results[match(c("i1", "i2", "i3"), out$results$item), ]

  # At score 1, i1 has A=80, B=20, C=20, D=80, N=200.
  # The score-2 stratum has only reference people; scores 0 and 3
  # have no item variation. Thus OR=(80*80)/(20*20)=16.
  # E(A)=50 and Var(A)=100*100*100*100/(200^2*199).
  # For i2 the table is reversed, giving OR=1/16 and the same chi-square.
  chi <- (abs(80 - 50) - 0.5)^2 / (100 * 100 * 100 * 100 / (200^2 * 199))
  expect_equal(r$odds_ratio[1:2], c(16, 1/16), tolerance = 0.002)
  expect_equal(r$delta[1:2], -2.35 * log(c(16, 1/16)), tolerance = 0.002)
  expect_equal(r$chi_square[1:2], c(chi, chi), tolerance = 0.002)
  expect_true(all(abs(r$p_value[1:2] - stats::pchisq(chi, 1, lower.tail = FALSE)) < 1e-5))
  expect_equal(r$significant[1:2], c(TRUE, TRUE))
  expect_equal(as.character(r$ets_class[1:2]), c("C", "C"))
  expect_true(all(is.na(unlist(r[3, c("odds_ratio", "delta", "chi_square", "p_value", "ets_class")]))))
  expect_equal(out$n_excluded, 0L)
})

test_that("MH recovers a negligible effect with continuity correction", {
  block <- function(row, n) matrix(rep(row, n), nrow = n, byrow = TRUE)
  responses <- rbind(block(c(1, 0), 31), block(c(0, 1), 19),
                     block(c(1, 0), 29), block(c(0, 1), 21))
  colnames(responses) <- c("i1", "i2")
  group <- rep(c("reference", "focal"), each = 50)
  r <- check_mh_dif(responses, group, "focal")$results
  r <- r[match(c("i1", "i2"), r$item), ]

  # All scores are 1. For i1: A=31, B=19, C=29, D=21;
  # E(A)=30 and Var(A)=50*50*60*40/(100^2*99).
  # The i2 table reverses right and wrong, so its OR is reciprocal.
  odds <- 31 * 21 / (19 * 29)
  chi <- (1 - 0.5)^2 / (50 * 50 * 60 * 40 / (100^2 * 99))
  expect_equal(r$odds_ratio, c(odds, 1/odds), tolerance = 0.002)
  expect_equal(r$delta, -2.35 * log(c(odds, 1/odds)), tolerance = 0.002)
  expect_equal(r$chi_square, c(chi, chi), tolerance = 0.002)
  expect_equal(r$p_value, rep(stats::pchisq(chi, 1, lower.tail = FALSE), 2), tolerance = 0.002)
  expect_equal(r$significant, c(FALSE, FALSE))
  expect_equal(as.character(r$ets_class), c("A", "A"))
})
