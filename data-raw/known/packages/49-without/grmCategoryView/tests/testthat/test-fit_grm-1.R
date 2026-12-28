test_that("fit_grm recovers observed-category parameters", {
  set.seed(2101)
  n <- 7000L
  item_names <- paste0("q", 1:4)
  a <- c(1.2, 1.5, 0.9, 1.7)
  b <- rbind(c(-1.0, 0.8), c(-0.8, 1.0),
             c(-1.2, 0.6), c(-0.6, 1.2))
  theta <- stats::rnorm(n)
  y <- sapply(seq_along(a), function(j) {
    u <- stats::runif(n)
    1L + (u < stats::plogis(a[j] * (theta - b[j, 1]))) +
      (u < stats::plogis(a[j] * (theta - b[j, 2])))
  })
  # The first item's three generated categories have labels 1, 3, and 4.
  y[, 1] <- c(1, 3, 4)[y[, 1]]
  y <- as.data.frame(y)
  names(y) <- item_names
  lev <- list(q1 = c(1, 2, 3, 4), q2 = 1:3, q3 = 1:3, q4 = 1:3)
  fit <- fit_grm(y, levels = lev)

  est_a <- fit$items$discrimination[match(item_names, fit$items$item)]
  expect_equal(length(est_a), length(a))
  expect_false(anyNA(est_a))
  expect_lt(max(abs(est_a - a)), 0.25)

  for (j in seq_along(item_names)) {
    observed_labels <- if (j == 1L) c(1, 3, 4) else 1:3
    for (k in 1:2) {
      hit <- fit$thresholds$item == item_names[j] &
        fit$thresholds$lower_category == observed_labels[k] &
        fit$thresholds$upper_category == observed_labels[k + 1L]
      expect_equal(sum(hit), 1L)
      expect_lt(abs(fit$thresholds$threshold[hit] - b[j, k]), 0.18)
    }
  }
  unused <- fit$categories$item == "q1" & fit$categories$category == 2
  expect_equal(sum(unused), 1L)
  expect_equal(fit$categories$count[unused], 0)
  expect_false(fit$categories$observed[unused])
})
