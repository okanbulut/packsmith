test_that('partially answered rows contribute and entirely missing rows are removed', {
  set.seed(391)
  n <- 700L
  theta <- rnorm(n)
  a <- c(1.0, 1.2, 0.9, 1.1)
  complete <- as.data.frame(vapply(seq_along(a), function(i) {
    p <- outer(theta, c(-0.8, 0.8), function(z, b) 1 / (1 + exp(-a[i] * (z - b))))
    as.integer(rowSums(p > runif(n)))
  }, integer(n)))
  names(complete) <- paste0('item', seq_along(a))
  partial <- complete[rep(1L, n), , drop = FALSE]
  partial[] <- NA_integer_
  partial$item1 <- 2L
  with_partial <- rbind(complete, partial)
  empty <- partial[seq_len(10L), , drop = FALSE]
  empty$item1 <- NA_integer_

  base_fit <- fit_graded_response(complete)
  partial_fit <- fit_graded_response(with_partial)
  empty_fit <- fit_graded_response(rbind(with_partial, empty))
  order_parameters <- function(fit) {
    p <- fit$item_parameters
    p[order(p$item, p$category), , drop = FALSE]
  }
  p <- order_parameters(partial_fit)
  e <- order_parameters(empty_fit)
  expect_equal(as.character(p$item), as.character(e$item))
  expect_equal(p$category, e$category)
  expect_equal(p$threshold, e$threshold, tolerance = 0.0001)
  expect_equal(p$discrimination, e$discrimination, tolerance = 0.0001)

  base_item <- base_fit$item_parameters[base_fit$item_parameters$item == 'item1', , drop = FALSE]
  partial_item <- p[p$item == 'item1', , drop = FALSE]
  base_high <- base_item$threshold[base_item$category == 3]
  partial_high <- partial_item$threshold[partial_item$category == 3]
  expect_length(base_high, 1L)
  expect_length(partial_high, 1L)
  # Many additional top-category responses must lower its fitted boundary.
  expect_lt(partial_high, base_high - 0.3)
})

test_that('an item with fewer than two observed categories is rejected', {
  responses <- data.frame(item1 = c(1L, NA, 1L, NA),
                          item2 = c(0L, 1L, 0L, 1L),
                          item3 = c(1L, 0L, 1L, 0L))
  expect_error(fit_graded_response(responses))
})
