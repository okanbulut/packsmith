test_that("missing observations are omitted from a connected fit", {
  x <- diag(4)
  colnames(x) <- paste0("i", 1:4)
  x[cbind(1:4, c(2, 3, 4, 1))] <- NA
  fit <- item_fit_flags(x)
  expect_setequal(as.character(fit$item), colnames(x))
  fit <- fit[match(colnames(x), as.character(fit$item)), ]

  # Every person and item has one success in three observed responses.
  # Symmetry gives p = 1/3 on every observed edge, so both mean squares
  # are 1 for every item, as in the three-person identity example.
  expect_equal(as.numeric(fit$n_used), rep(3, 4))
  expect_equal(as.numeric(fit$infit), rep(1, 4), tolerance = 1e-5)
  expect_equal(as.numeric(fit$outfit), rep(1, 4), tolerance = 1e-5)
  expect_equal(as.character(fit$infit_flag), rep("none", 4))
  expect_equal(as.character(fit$outfit_flag), rep("none", 4))
})

test_that("exclusions are iterated and excluded items remain in the result", {
  x <- rbind(c(1, 0, 0, NA),
             c(0, 1, 0, NA),
             c(0, 0, 1, NA),
             c(0, 0, 0, 1))
  colnames(x) <- c("i1", "i2", "i3", "excluded")
  # The last item has only one observed response. Once it is excluded,
  # the last person's remaining responses are all zero and are excluded.
  fit <- item_fit_flags(x)
  expect_setequal(as.character(fit$item), colnames(x))
  fit <- fit[match(colnames(x), as.character(fit$item)), ]
  expect_equal(as.numeric(fit$n_used[1:3]), rep(3, 3))
  expect_equal(as.numeric(fit$infit[1:3]), rep(1, 3), tolerance = 1e-5)
  expect_equal(as.numeric(fit$outfit[1:3]), rep(1, 3), tolerance = 1e-5)
  expect_equal(as.character(fit$infit_flag[1:3]), rep("none", 3))
  expect_equal(as.character(fit$outfit_flag[1:3]), rep("none", 3))
  expect_true(is.na(fit$infit[4]))
  expect_true(is.na(fit$outfit[4]))
  expect_true(is.na(fit$infit_flag[4]))
  expect_true(is.na(fit$outfit_flag[4]))
})

test_that("disconnected observed responses cannot identify the model", {
  x <- matrix(NA_real_, 4, 4)
  x[1:2, 1:2] <- diag(2)
  x[3:4, 3:4] <- diag(2)
  colnames(x) <- paste0("i", 1:4)
  # Each person and item varies, but there are two disconnected components.
  expect_error(item_fit_flags(x))
})
