test_that("incomplete pairs are removed from both ICC and plot", {
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())

    test <- c(2, 4, 6, NA, 8, 10, NA, 13, 15, 18)
    retest <- c(3, NA, 7, 8, 7, 11, NA, 15, 14, 20)
    result <- test_retest(test, retest)
    keep <- !is.na(test) & !is.na(retest)
    complete <- test_retest(test[keep], retest[keep])

    expect_equal(result$n, 7)
    expect_equal(result$n_excluded, 3)
    expect_equal(complete$n_excluded, 0)
    expect_equal(result$icc, complete$icc, tolerance = 1e-10)
    expect_equal(result$points$mean, c(2.5, 6.5, 7.5, 10.5, 14, 14.5, 19))
    differences <- c(-1, -1, 1, -1, -2, 1, -2)
    expect_equal(result$points$difference, differences)
    expect_equal(unname(result$lines[c("mean_difference", "lower_limit", "upper_limit")]),
      c(mean(differences), mean(differences) - 1.96 * stats::sd(differences),
        mean(differences) + 1.96 * stats::sd(differences)), tolerance = 1e-10)
  })
})

test_that("invalid and insufficient data are rejected", {
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())

    expect_error(test_retest(c(1, 2, 3), c(1, 2)))
    expect_error(test_retest(c(1, Inf, 3), c(1, 2, 3)))
    expect_error(test_retest(c(1, 2, 3), c(1, -Inf, 3)))
    expect_error(test_retest(c(1, NA, 3), c(1, 2, NA)))
  })
})
