test_that('balanced G-study components agree with crossed ANOVA', {
  dat <- expand.grid(person = 1:5, rater = 1:4, task = 1:4)
  p <- dat$person - 3
  r <- dat$rater - 2.5
  t <- dat$task - 2.5
  dat$score <- p + r + t + 0.4*p*r + 0.35*p*t + 0.5*r*t + 0.3*p*r*t

  got <- g_study(dat, 'person', 'rater', 'task', 'score')
  ref <- gtheoryr::gstudy_crossed(dat, person = 'person', facets = c('rater', 'task'), score = 'score')
  component_names <- c('person', 'rater', 'task', 'person_rater', 'person_task', 'rater_task', 'person_rater_task', 'residual')
  components <- Filter(function(x) is.numeric(x) && all(component_names %in% names(x)), got)[[1L]]
  reference_names <- c('person', 'rater', 'task', 'person:rater', 'person:task', 'rater:task', 'residual')
  expect_true(all(ref$variance_components[reference_names] > 0))
  expect_true(is.na(components[['person_rater_task']]))
  expect_equal(
    unname(components[c('person', 'rater', 'task', 'person_rater', 'person_task', 'rater_task', 'residual')]),
    unname(ref$variance_components[reference_names]),
    tolerance = 0.002
  )
})
