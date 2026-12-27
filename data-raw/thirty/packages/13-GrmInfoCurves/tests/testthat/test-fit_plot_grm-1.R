test_that("GRM parameters are recovered and information follows the category probabilities", {
  set.seed(13021)
  n <- 5000L
  a <- c(1.0, 1.25, 1.45, 0.9)
  b <- rbind(c(-1, 1), c(-0.8, 0.7), c(-1.1, 0.6), c(-0.6, 1.2))
  items <- paste0("item", seq_along(a))
  z <- stats::rnorm(n)
  x <- sapply(seq_along(a), function(j) {
    q1 <- stats::plogis(a[j] * (z - b[j, 1]))
    q2 <- stats::plogis(a[j] * (z - b[j, 2]))
    u <- stats::runif(n)
    1L + as.integer(u < q1) + as.integer(u < q2)
  })
  colnames(x) <- items
  theta <- c(-1, 0, 1)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  result <- fit_plot_grm(x, theta = theta)

  p <- result$parameters
  for (j in seq_along(items)) {
    pj <- p[as.character(p$item) == items[j], , drop = FALSE]
    pj <- pj[order(pj$category), , drop = FALSE]
    expect_equal(nrow(pj), 2L)
    expect_equal(as.numeric(pj$discrimination), rep(a[j], 2), tolerance = 0.25)
    expect_equal(as.numeric(pj$threshold), b[j, ], tolerance = 0.18)

    # P(Y=k) is the difference of adjacent cumulative probabilities;
    # item information is sum_k P'(Y=k)^2 / P(Y=k).
    for (t in theta) {
      q <- stats::plogis(pj$discrimination[1] * (t - pj$threshold))
      dq <- pj$discrimination[1] * q * (1 - q)
      prob <- c(1 - q[1], q[1] - q[2], q[2])
      deriv <- c(-dq[1], dq[1] - dq[2], dq[2])
      expected <- sum(deriv^2 / prob)
      observed <- result$item_information$information[
        as.character(result$item_information$item) == items[j] &
          result$item_information$theta == t
      ]
      expect_length(observed, 1L)
      expect_equal(as.numeric(observed), expected, tolerance = 1e-5)
    }
  }

  # For a=1, thresholds -1 and 1, and theta=0, the middle
  # category has derivative zero and each outer category has
  # probability plogis(-1) and derivative magnitude q*(1-q).
  q <- stats::plogis(1)
  hand_info <- 2 * (q * (1 - q))^2 / stats::plogis(-1)
  info_at_zero <- result$item_information$information[
    as.character(result$item_information$item) == items[1] &
      result$item_information$theta == 0
  ]
  expect_equal(as.numeric(info_at_zero), hand_info, tolerance = 0.09)

  for (t in theta) {
    individual <- result$item_information$information[result$item_information$theta == t]
    total <- result$test_information$information[result$test_information$theta == t]
    expect_length(individual, length(items))
    expect_length(total, 1L)
    expect_equal(as.numeric(total), sum(individual), tolerance = 1e-6)
  }
})
