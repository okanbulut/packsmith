test_that("check_q3 removes incomplete people before fitting", {
  patterns <- rbind(c(1, 1, 0, 0), c(0, 0, 1, 1),
                    c(1, 0, 1, 0), c(0, 1, 0, 1),
                    c(1, 0, 0, 1), c(0, 1, 1, 0))
  complete <- rbind(patterns[rep(seq_len(6), c(8, 8, 3, 3, 1, 1)), ],
                    diag(4), 1 - diag(4))
  colnames(complete) <- c("A", "B", "C", "D")
  incomplete <- rbind(c(NA, 1, 0, 0), c(1, NA, 1, 0),
                      c(NA, NA, 0, 1))
  x <- rbind(complete, incomplete)

  expected <- check_q3(complete, cutoff = -0.6)
  actual <- check_q3(x, cutoff = -0.6)
  expect_equal(actual$q3, expected$q3, tolerance = 1e-7)
  ep <- expected$pairs
  ap <- actual$pairs
  ek <- paste(pmin(as.character(ep$item1), as.character(ep$item2)),
              pmax(as.character(ep$item1), as.character(ep$item2)), sep = ":")
  ak <- paste(pmin(as.character(ap$item1), as.character(ap$item2)),
              pmax(as.character(ap$item1), as.character(ap$item2)), sep = ":")
  expect_equal(length(ak), length(ek))
  expect_equal(anyDuplicated(ak), 0L)
  expect_setequal(ak, ek)
  order_actual <- match(ek, ak)
  expect_equal(ap$q3[order_actual], ep$q3, tolerance = 1e-7)
  expect_identical(ap$flagged[order_actual], ep$flagged)

  # No complete people remain, so a Rasch model cannot be fitted.
  expect_error(check_q3(incomplete, cutoff = -0.6), regexp = ".+")
})
