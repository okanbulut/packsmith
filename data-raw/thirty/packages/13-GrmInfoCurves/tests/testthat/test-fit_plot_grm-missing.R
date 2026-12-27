test_that("partially observed respondents contribute and wholly missing rows are omitted", {
  set.seed(7381)
  n <- 700L
  a <- c(1.0, 1.2, 1.4, 0.9)
  b <- rbind(c(-1, 1), c(-0.8, 0.7), c(-1.1, 0.6), c(-0.6, 1.2))
  z <- stats::rnorm(n)
  complete <- sapply(seq_along(a), function(j) {
    q1 <- stats::plogis(a[j] * (z - b[j, 1]))
    q2 <- stats::plogis(a[j] * (z - b[j, 2]))
    u <- stats::runif(n)
    1L + as.integer(u < q1) + as.integer(u < q2)
  })
  colnames(complete) <- paste0("item", seq_along(a))
  partial <- matrix(rep(c(3, 3, NA, NA), 250L), ncol = 4, byrow = TRUE,
                    dimnames = list(NULL, colnames(complete)))
  observed <- rbind(complete, partial)
  empty <- matrix(NA_real_, nrow = 15, ncol = 4,
                  dimnames = list(NULL, colnames(complete)))
  supplied <- rbind(observed, empty)
  theta <- c(-1, 0, 1)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  set.seed(412)
  with_empty <- fit_plot_grm(supplied, theta = theta)
  set.seed(412)
  without_empty <- fit_plot_grm(observed, theta = theta)
  set.seed(412)
  complete_only <- fit_plot_grm(complete, theta = theta)

  expect_equal(sort(as.numeric(unlist(with_empty$sample_size))),
               sort(c(nrow(supplied), nrow(observed))))
  expect_equal(sort(as.numeric(unlist(without_empty$sample_size))),
               rep(as.numeric(nrow(observed)), 2))
  expect_equal(sort(as.numeric(unlist(complete_only$sample_size))),
               rep(as.numeric(nrow(complete)), 2))

  order_parameters <- function(p) {
    p[order(as.character(p$item), p$category), , drop = FALSE]
  }
  p1 <- order_parameters(with_empty$parameters)
  p2 <- order_parameters(without_empty$parameters)
  expect_equal(as.character(p1$item), as.character(p2$item))
  expect_equal(p1$category, p2$category)
  expect_equal(as.numeric(p1$discrimination), as.numeric(p2$discrimination), tolerance = 1e-3)
  expect_equal(as.numeric(p1$threshold), as.numeric(p2$threshold), tolerance = 1e-3)
  expect_equal(with_empty$test_information$information,
               without_empty$test_information$information, tolerance = 1e-3)

  # The additional partial rows all have the highest category for item1.
  # Their inclusion must change its fitted parameters, not just the count.
  p3 <- order_parameters(complete_only$parameters)
  full_item <- p2[as.character(p2$item) == "item1", , drop = FALSE]
  complete_item <- p3[as.character(p3$item) == "item1", , drop = FALSE]
  expect_gt(max(abs(full_item$threshold - complete_item$threshold)), 0.05)
})
