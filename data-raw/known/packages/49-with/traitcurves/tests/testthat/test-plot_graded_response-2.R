test_that('category curves recover the logistic differences and original labels', {
  fit <- list(
    item_parameters = data.frame(item = rep('item1', 3), category = 1:3,
                                 threshold = c(NA, -1, 1), discrimination = rep(1, 3)),
    category_map = data.frame(item = rep('item1', 3),
                              original_category = c('low', 'middle', 'high'),
                              fitted_category = 1:3, observed = TRUE),
    convergence = 'test fixture'
  )
  theta <- c(-2, 0, 2)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  result <- plot_graded_response(fit, item = 'item1', theta = theta)
  expect_equal(nrow(result), length(theta) * 3L)
  for (z in theta) {
    rows <- result[result$theta == z, , drop = FALSE]
    rows <- rows[order(rows$category), , drop = FALSE]
    # P(Y >= 2) = logistic(z + 1), P(Y >= 3) = logistic(z - 1).
    c2 <- 1 / (1 + exp(-(z + 1)))
    c3 <- 1 / (1 + exp(-(z - 1)))
    expected <- c(1 - c2, c2 - c3, c3)
    expect_equal(as.character(rows$item), rep('item1', 3))
    expect_equal(as.integer(rows$category), 1:3)
    expect_equal(as.character(rows$original_category), c('low', 'middle', 'high'))
    expect_equal(rows$probability, expected, tolerance = 1e-10)
    expect_equal(sum(rows$probability), 1, tolerance = 1e-10)
  }
})
