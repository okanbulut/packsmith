test_that('item curves reject missing parameters and abilities', {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  pars <- data.frame(item = c('A', 'B'), a = c(1, 1.5), b = c(-0.5, 0.7))
  theta <- c(-1, 0, 1)
  got <- plot_item_curves(pars, theta)
  expected <- expand.grid(theta = theta, item = pars$item, stringsAsFactors = FALSE)
  idx <- match(paste(expected$item, expected$theta), paste(got$item, got$theta))
  j <- match(expected$item, pars$item)
  expect_false(anyNA(idx))
  expect_equal(as.numeric(got$probability[idx]), plogis(pars$a[j] * (expected$theta - pars$b[j])), tolerance = 0.002)
  expect_error(plot_item_curves(pars, c(0, NA_real_)))
  for (column in c('item', 'a', 'b')) {
    bad <- pars
    bad[1, column] <- NA
    expect_error(plot_item_curves(bad, theta))
  }
})
