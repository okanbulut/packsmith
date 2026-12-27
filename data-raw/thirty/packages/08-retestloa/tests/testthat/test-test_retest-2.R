test_that("Bland-Altman values recover the hand-calculated example", {
  local({
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())

    result <- test_retest(c(1, 2, 3, 4), c(0, 2, 2, 2))
    expect_equal(result$points$mean, c(0.5, 2, 2.5, 3))
    expect_equal(result$points$difference, c(1, 0, 1, 2))
    # Differences have mean 1 and sample variance (0 + 1 + 0 + 1) / 3.
    expect_equal(unname(result$lines[c("mean_difference", "lower_limit", "upper_limit")]),
      c(1, 1 - 1.96 * sqrt(2 / 3), 1 + 1.96 * sqrt(2 / 3)),
      tolerance = 1e-10)
  })
})
