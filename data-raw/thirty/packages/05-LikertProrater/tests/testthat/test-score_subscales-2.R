test_that("raw alpha agrees with psych on independently reverse-coded items", {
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
  for (nm in names(scales)) {
    reference <- suppressWarnings(psych::alpha(
      corrected[, scales[[nm]], drop = FALSE], use = "pairwise",
      na.rm = TRUE, check.keys = FALSE, delete = FALSE,
      impute = NULL, warnings = FALSE, discrete = FALSE
    )$total$raw_alpha)
    observed <- result$reliability$alpha[result$reliability$subscale == nm]
    expect_length(observed, 1)
    expect_true(is.finite(reference))
    expect_equal(unname(observed), unname(reference), tolerance = 1e-8)
  }
})
