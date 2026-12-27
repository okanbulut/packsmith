test_that('missing scores and identifiers are omitted once per row', {
  dat <- expand.grid(person = 1:5, rater = 1:4, task = 1:4)
  p <- dat$person - 3
  r <- dat$rater - 2.5
  t <- dat$task - 2.5
  dat$score <- p + r + t + 0.4*p*r + 0.35*p*t + 0.5*r*t + 0.3*p*r*t
  # Leave an incomplete, but still broadly crossed, design.
  clean <- dat[-c(1, 27, 53), ]
  bad <- clean[1:5, ]
  bad$person[1] <- NA
  bad$rater[2] <- NA
  bad$task[3] <- NA
  bad$score[4] <- NA
  bad$person[5] <- NA
  bad$score[5] <- NA
  with_missing <- rbind(clean, bad)

  got <- g_study(with_missing, 'person', 'rater', 'task', 'score')
  ref <- g_study(clean, 'person', 'rater', 'task', 'score')
  expect_equal(got$n_used, nrow(clean))
  expect_equal(got$n_omitted, 5)
  expect_equal(ref$n_used, nrow(clean))
  expect_equal(ref$n_omitted, 0)
  component_names <- c('person', 'rater', 'task', 'person_rater', 'person_task', 'rater_task', 'person_rater_task', 'residual')
  got_v <- Filter(function(x) is.numeric(x) && all(component_names %in% names(x)), got)[[1L]]
  ref_v <- Filter(function(x) is.numeric(x) && all(component_names %in% names(x)), ref)[[1L]]
  expect_true(is.na(got_v[['person_rater_task']]))
  expect_equal(got_v[component_names], ref_v[component_names], tolerance = 1e-6)
})
