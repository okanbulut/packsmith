test_that("identity responses yield unit fit and the specified flags", {
  x <- diag(3)
  colnames(x) <- c("i1", "i2", "i3")
  fit <- item_fit_flags(x)
  expect_setequal(as.character(fit$item), colnames(x))
  fit <- fit[match(colnames(x), as.character(fit$item)), ]

  # Each fitted probability is 1/3. Per item, squared residuals sum to
  # (2/3)^2 + 2*(1/3)^2 = 2/3, as do the three variances 2/9.
  # Thus infit is 1; averaging the three standardized squared residuals
  # also gives outfit 1.
  expect_equal(as.numeric(fit$n_used), rep(3, 3))
  expect_equal(as.numeric(fit$infit), rep(1, 3), tolerance = 1e-5)
  expect_equal(as.numeric(fit$outfit), rep(1, 3), tolerance = 1e-5)
  expect_equal(as.character(fit$infit_flag), rep("none", 3))
  expect_equal(as.character(fit$outfit_flag), rep("none", 3))

  over <- item_fit_flags(x, lower = 1.01, upper = 1.1)
  under <- item_fit_flags(x, lower = 0.9, upper = 0.99)
  expect_equal(as.character(over$infit_flag), rep("overfit", 3))
  expect_equal(as.character(over$outfit_flag), rep("overfit", 3))
  expect_equal(as.character(under$infit_flag), rep("underfit", 3))
  expect_equal(as.character(under$outfit_flag), rep("underfit", 3))

  # Reuse the computed value as the cutoff to test equality without rounding it.
  for (stat in c("infit", "outfit")) {
    cutoff <- fit[[stat]][1]
    at_lower <- item_fit_flags(x, lower = cutoff, upper = 2)
    at_upper <- item_fit_flags(x, lower = 0.1, upper = cutoff)
    at_lower <- at_lower[match("i1", as.character(at_lower$item)), ]
    at_upper <- at_upper[match("i1", as.character(at_upper$item)), ]
    flag <- paste0(stat, "_flag")
    expect_equal(at_lower[[stat]], cutoff, tolerance = 0)
    expect_equal(at_upper[[stat]], cutoff, tolerance = 0)
    expect_equal(as.character(at_lower[[flag]]), "none")
    expect_equal(as.character(at_upper[[flag]]), "none")
  }
})
