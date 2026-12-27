test_that("Q3 recovers hand-calculated Rasch residual correlations", {
  # Each pair of complementary score-2 patterns occurs 8, 3, or 1
  # times. Add each score-1 pattern and its score-3 complement once.
  patterns <- rbind(c(1, 1, 0, 0), c(0, 0, 1, 1),
                    c(1, 0, 1, 0), c(0, 1, 0, 1),
                    c(1, 0, 0, 1), c(0, 1, 1, 0))
  x <- rbind(patterns[rep(seq_len(6), c(8, 8, 3, 3, 1, 1)), ],
             diag(4), 1 - diag(4))
  colnames(x) <- c("A", "B", "C", "D")

  # All item totals are 16, so the fitted item difficulties are equal.
  # For scores 1, 2, and 3, the Rasch person MLEs give fitted
  # probabilities 1/4, 1/2, and 3/4 for every item. Residual means
  # are zero; their sums of squares are 7.5 per item. The cross-product
  # sums are 1.5 for AB and CD, -3.5 for AC and BD, and -5.5 for
  # AD and BC. Dividing by 7.5 gives the correlations below.
  expected <- matrix(c(1, 1/5, -7/15, -11/15,
                       1/5, 1, -11/15, -7/15,
                       -7/15, -11/15, 1, 1/5,
                       -11/15, -7/15, 1/5, 1),
                     nrow = 4, byrow = TRUE,
                     dimnames = list(colnames(x), colnames(x)))
  cutoff <- -0.6
  result <- check_q3(x, cutoff = cutoff)
  expect_equal(result$q3, expected, tolerance = 1e-6)

  pairs <- result$pairs
  expect_true(all(c("item1", "item2", "q3", "flagged") %in% names(pairs)))
  i <- match(as.character(pairs$item1), colnames(x))
  j <- match(as.character(pairs$item2), colnames(x))
  expect_false(anyNA(i))
  expect_false(anyNA(j))
  expect_true(all(i != j))
  keys <- paste(pmin(i, j), pmax(i, j), sep = ":")
  wanted <- combn(seq_len(4), 2, FUN = function(z) paste(z, collapse = ":"))
  expect_equal(length(keys), 6L)
  expect_setequal(keys, wanted)
  expect_equal(pairs$q3, unname(expected[cbind(i, j)]), tolerance = 1e-6)
  expect_identical(pairs$flagged, as.logical(expected[cbind(i, j)] > cutoff))
  expect_equal(sum(pairs$flagged), 4L)

  # A cutoff equal to an observed Q3 must not flag that pair.
  boundary <- result$q3["A", "B"]
  at_boundary <- check_q3(x, cutoff = boundary)
  bp <- at_boundary$pairs
  ab <- (as.character(bp$item1) == "A" & as.character(bp$item2) == "B") |
        (as.character(bp$item1) == "B" & as.character(bp$item2) == "A")
  expect_equal(sum(ab), 1L)
  expect_false(bp$flagged[ab])
  expect_identical(bp$flagged, as.logical(bp$q3 > boundary))
})
