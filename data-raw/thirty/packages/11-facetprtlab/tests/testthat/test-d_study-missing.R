test_that('D-study handles missing variance components as specified', {
  dat <- expand.grid(person = 1:5, rater = 1:4, task = 1:4)
  p <- dat$person - 3
  r <- dat$rater - 2.5
  t <- dat$task - 2.5
  dat$score <- p + r + t + 0.4*p*r + 0.35*p*t + 0.5*r*t + 0.3*p*r*t
  gs <- g_study(dat, 'person', 'rater', 'task', 'score')
  component_names <- c('person', 'rater', 'task', 'person_rater', 'person_task', 'rater_task', 'person_rater_task', 'residual')
  idx <- which(vapply(gs, function(x) is.numeric(x) && all(component_names %in% names(x)), logical(1)))
  expect_equal(length(idx), 1L)
  gs[[idx]][component_names] <- c(4, 1, 2, 3, 5, 7, NA, 11)

  got <- d_study(gs, n_raters = 2L, n_tasks = 3L)
  # Relative error: 3/2 + 5/3 + 11/6 = 5.
  # Absolute error adds 1/2 + 2/3 + 7/6, giving 22/3.
  expect_equal(nrow(got), 1L)
  expect_equal(got$universe_variance, 4)
  expect_equal(got$relative_error_variance, 5)
  expect_equal(got$absolute_error_variance, 22/3)
  expect_equal(got$generalizability, 4/9)
  expect_equal(got$dependability, 6/17)
  zero_three_way <- gs
  zero_three_way[[idx]][['person_rater_task']] <- 0
  expect_equal(d_study(zero_three_way, n_raters = 2L, n_tasks = 3L), got)

  for (nm in setdiff(component_names, 'person_rater_task')) {
    incomplete <- gs
    incomplete[[idx]][[nm]] <- NA_real_
    expect_error(d_study(incomplete, n_raters = 2L, n_tasks = 3L))
  }

  zero <- gs
  zero[[idx]][component_names] <- 0
  zero_result <- d_study(zero, n_raters = 2L, n_tasks = 3L)
  expect_true(is.na(zero_result$generalizability))
  expect_true(is.na(zero_result$dependability))
})
