test_that("complete-data raw alpha agrees with ltm before and after deletion", {
  datasets <- list(
    data.frame(a = c(1, 2, 3, 4, 5, 6),
               b = c(2, 1, 4, 3, 6, 5),
               c = c(1, 4, 2, 6, 3, 8),
               d = c(8, 6, 7, 4, 5, 2)),
    data.frame(x = c(1, 2, 3, 4, 5),
               y = c(2, 4, 3, 7, 6),
               z = c(5, 1, 4, 2, 3))
  )
  for (dat in datasets) {
    result <- item_drop_alpha(dat)
    reference <- ltm::cronbach.alpha(dat, standardized = FALSE)$alpha
    expect_equal(result$raw_alpha, reference, tolerance = 0.002)
    expect_equal(result$n_people_missing, 0L)
    expect_setequal(result$item_deleted$item, names(dat))
    expect_equal(nrow(result$item_deleted), ncol(dat))
    for (item in names(dat)) {
      row <- match(item, result$item_deleted$item)
      reduced <- dat[, names(dat) != item, drop = FALSE]
      expected <- ltm::cronbach.alpha(reduced, standardized = FALSE)$alpha
      expect_equal(result$item_deleted$raw_alpha_if_deleted[row], expected,
                   tolerance = 0.002)
      expect_equal(result$item_deleted$n_missing[row], 0L)
    }
  }
})

test_that("pairwise missing-data alpha matches hand calculations", {
  dat <- data.frame(a = c(1, 2, 3, 4, NA),
                    b = c(1, 2, NA, 4, 5),
                    c = c(2, NA, 4, 3, 5))
  # Pairwise variances: 5/3, 10/3, 5/3; covariances:
  # ab = 7/3, ac = 1, bc = 17/6. Their full sum is 19.
  # Full alpha = 3/2 * (1 - (20/3)/19) = 37/38.
  # After deleting a, b, c respectively: 17/16, 3/4, 28/29.
  result <- item_drop_alpha(dat)
  expect_equal(result$raw_alpha, 37/38, tolerance = 0.002)
  expect_equal(result$n_people_missing, 3L)
  expect_setequal(result$item_deleted$item, names(dat))
  expect_equal(nrow(result$item_deleted), 3L)
  rows <- match(names(dat), result$item_deleted$item)
  expect_equal(result$item_deleted$n_missing[rows], c(1L, 1L, 1L))
  expect_equal(result$item_deleted$raw_alpha_if_deleted[rows],
               c(17/16, 3/4, 28/29), tolerance = 0.002)
})
