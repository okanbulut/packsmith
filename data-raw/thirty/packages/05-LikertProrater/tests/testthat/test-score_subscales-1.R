test_that("prorated totals agree with independently scored misty means", {
  x <- data.frame(
    a = c(1, 2, 3, 4, 5, 1, 2, 3, 4, 5, NA, NA),
    b = c(5, 4, 4, 2, 1, 4, 5, 3, 2, NA, 2, NA),
    c = c(1, 2, 4, 3, 5, 2, 1, 3, 5, NA, 4, NA),
    d = c(0, 1, 2, 3, 4, 0, 1, 2, 3, 4, NA, NA),
    e = c(4, 3, 3, 1, 0, 3, 4, 2, 1, NA, 1, NA),
    f = c(0, 1, 3, 2, 4, 1, 0, 2, 4, NA, 3, NA)
  )
  scales <- list(first = c("a", "b", "c"), second = c("d", "e", "f"))
  result <- score_subscales(x, scales, reverse = c("b", "e"),
                            minimum = c(b = 1, e = 0),
                            maximum = c(b = 5, e = 4))
  corrected <- x
  corrected$b <- 1 + 5 - x$b
  corrected$e <- 0 + 4 - x$e
  expected_first <- 3 * misty::item.scores(corrected, a, b, c,
                                           fun = "mean", prorated = TRUE,
                                           append = FALSE)
  expected_second <- 3 * misty::item.scores(corrected, d, e, f,
                                            fun = "mean", prorated = TRUE,
                                            append = FALSE)
  expected_first[is.nan(expected_first)] <- NA_real_
  expected_second[is.nan(expected_second)] <- NA_real_
  expect_equal(unname(result$scores$first), unname(expected_first), tolerance = 1e-8)
  expect_equal(unname(result$scores$second), unname(expected_second), tolerance = 1e-8)
  expect_true(is.na(result$scores$first[12]))
  expect_true(is.na(result$scores$second[12]))
})
