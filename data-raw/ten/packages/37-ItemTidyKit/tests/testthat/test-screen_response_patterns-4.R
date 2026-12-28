test_that('runs and sample variability match hand calculations', {
  d <- as.data.frame(matrix(c(2, 2, NA, 2, 2, 1, 1, 2, 2, 2, NA, NA, 4, NA, NA, NA, NA, NA, NA, NA, 1, 2, 1, 2, 1), nrow = 5, byrow = TRUE))
  names(d) <- paste0('i', 1:5)
  out <- screen_response_patterns(d, items = names(d))
  out <- out[match(1:5, out$row), , drop = FALSE]
  # Row 1 has two runs of length 2, separated by NA, and SD 0.
  # Rows 2 and 5 have squared deviations summing to 1.2, so SD = sqrt(1.2/4).
  expect_equal(nrow(out), 5L)
  expect_equal(as.numeric(out$row), c(1, 2, 3, 4, 5))
  expect_equal(as.numeric(out$n_answered), c(4, 5, 1, 0, 5))
  expect_equal(as.numeric(out$longest_run), c(2, 3, 1, NA, 1))
  expect_equal(as.numeric(out$irv), c(0, sqrt(0.3), NA, NA, sqrt(0.3)))
})
