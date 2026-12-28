test_that("missing answers use pairwise observations and are counted by person and item", {
  dat <- data.frame(a = c(1, 2, 3, 4, NA),
                    b = c(1, 2, NA, 4, 5),
                    c = c(2, NA, 4, 3, 5))
  # Variances are 5/3, 10/3, 5/3 and covariances are
  # 7/3, 1, 17/6. Pairwise deletion therefore gives these alphas.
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

test_that("unavailable pairwise covariance yields missing alpha where required", {
  dat <- data.frame(a = c(1, 2, NA, NA),
                    b = c(NA, NA, 1, 2),
                    c = c(1, 2, 1, 2))
  result <- item_drop_alpha(dat)
  expect_true(is.na(result$raw_alpha))
  expect_equal(result$n_people_missing, 4L)
  expect_setequal(result$item_deleted$item, names(dat))
  expect_equal(nrow(result$item_deleted), 3L)
  rows <- match(names(dat), result$item_deleted$item)
  expect_equal(result$item_deleted$n_missing[rows], c(2L, 2L, 0L))
  # The a-c and b-c pairs are identical on their shared observations.
  expect_equal(result$item_deleted$raw_alpha_if_deleted[rows[1:2]],
               c(12/11, 12/11), tolerance = 0.002)
  expect_true(is.na(result$item_deleted$raw_alpha_if_deleted[rows[3]]))
})

test_that("deleting from a two-item scale leaves undefined alpha", {
  dat <- data.frame(a = c(1, 2, 3, NA), b = c(2, 4, NA, 8))
  # Variances are 1 and 28/3; the pairwise covariance is 1.
  result <- item_drop_alpha(dat)
  expect_equal(result$raw_alpha, 12/37, tolerance = 0.002)
  expect_equal(result$n_people_missing, 2L)
  expect_setequal(result$item_deleted$item, names(dat))
  expect_equal(nrow(result$item_deleted), 2L)
  rows <- match(names(dat), result$item_deleted$item)
  expect_equal(result$item_deleted$n_missing[rows], c(1L, 1L))
  expect_true(all(is.na(result$item_deleted$raw_alpha_if_deleted[rows])))
})
