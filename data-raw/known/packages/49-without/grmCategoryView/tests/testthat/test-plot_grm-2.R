test_that("plot_grm returns cumulative-logistic category differences", {
  fit <- list(
    items = data.frame(item = "q1", discrimination = 1.4),
    thresholds = data.frame(item = c("q1", "q1"),
                            lower_category = c(1, 3), upper_category = c(3, 4),
                            threshold = c(-0.7, 1.1)),
    categories = data.frame(item = rep("q1", 4), category = 1:4,
                            count = c(40, 0, 35, 25),
                            observed = c(TRUE, FALSE, TRUE, TRUE))
  )
  theta <- c(-3, -0.5, 0, 0.8, 3)
  # P(Y >= 3) and P(Y >= 4); adjacent differences give category probabilities.
  p3 <- stats::plogis(1.4 * (theta + 0.7))
  p4 <- stats::plogis(1.4 * (theta - 1.1))
  expected <- list(1 - p3, rep(0, length(theta)), p3 - p4, p4)
  (function() {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    out <- plot_grm(fit, item = "q1", theta = theta)
    expect_equal(nrow(out), 4L * length(theta))
    expect_true(all(out$item == "q1"))
    for (k in 1:4) {
      rows <- out[out$category == k, , drop = FALSE]
      expect_equal(nrow(rows), length(theta))
      pos <- match(theta, rows$theta)
      expect_false(anyNA(pos))
      expect_equal(rows$probability[pos], expected[[k]], tolerance = 1e-8)
      expect_equal(rows$observed[pos], rep(k != 2, length(theta)))
    }
    totals <- vapply(theta, function(t) sum(out$probability[out$theta == t]), numeric(1))
    expect_equal(totals, rep(1, length(theta)), tolerance = 1e-8)
  })()
})
