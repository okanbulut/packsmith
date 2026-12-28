test_that('missing item, trait values, and required parameters are rejected', {
  fit <- list(
    item_parameters = data.frame(item = rep('item1', 3), category = 1:3,
                                 threshold = c(NA, -1, 1), discrimination = rep(1, 3)),
    category_map = data.frame(item = rep('item1', 3),
                              original_category = c('low', 'middle', 'high'),
                              fitted_category = 1:3, observed = TRUE),
    convergence = 'test fixture'
  )
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_error(plot_graded_response(fit, item = NA_character_, theta = 0))
  expect_error(plot_graded_response(fit, item = 'item1', theta = c(0, NA_real_)))
  expect_error(plot_graded_response(fit, item = 'not_an_item', theta = 0))
  no_threshold <- fit
  no_threshold$item_parameters$threshold[2] <- NA_real_
  expect_error(plot_graded_response(no_threshold, item = 'item1', theta = 0))
  no_discrimination <- fit
  no_discrimination$item_parameters$discrimination[] <- NA_real_
  expect_error(plot_graded_response(no_discrimination, item = 'item1', theta = 0))
})
