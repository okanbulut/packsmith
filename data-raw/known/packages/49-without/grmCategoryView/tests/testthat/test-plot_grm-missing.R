test_that("plot_grm rejects missing theta values", {
  fit <- list(
    items = data.frame(item = "q1", discrimination = 1),
    thresholds = data.frame(item = "q1", lower_category = 1,
                            upper_category = 2, threshold = 0),
    categories = data.frame(item = c("q1", "q1"), category = 1:2,
                            count = c(5, 5), observed = c(TRUE, TRUE))
  )
  (function() {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    out <- plot_grm(fit, item = "q1", theta = 0)
    expect_equal(out$probability[match(1:2, out$category)], c(0.5, 0.5),
                 tolerance = 1e-8)
    expect_error(plot_grm(fit, item = "q1", theta = c(-1, NA_real_, 1)))
  })()
})
