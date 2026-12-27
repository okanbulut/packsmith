test_that('D-study projections agree with crossed ANOVA projections', {
  dat <- expand.grid(person = 1:5, rater = 1:4, task = 1:4)
  p <- dat$person - 3
  r <- dat$rater - 2.5
  t <- dat$task - 2.5
  dat$score <- p + r + t + 0.4*p*r + 0.35*p*t + 0.5*r*t + 0.3*p*r*t

  gs <- g_study(dat, 'person', 'rater', 'task', 'score')
  ref_gs <- gtheoryr::gstudy_crossed(dat, person = 'person', facets = c('rater', 'task'), score = 'score')
  expect_true(all(ref_gs$variance_components > 0))
  nr <- c(1L, 2L, 4L)
  nt <- c(1L, 3L, 5L)
  got <- d_study(gs, n_raters = nr, n_tasks = nt)
  expect_equal(nrow(got), length(nr) * length(nt))
  for (r_count in nr) for (t_count in nt) {
    row <- got[got$n_raters == r_count & got$n_tasks == t_count, , drop = FALSE]
    expect_equal(nrow(row), 1L)
    ref <- gtheoryr::dstudy_crossed(ref_gs, design_levels = c(rater = r_count, task = t_count))
    expect_equal(row$relative_error_variance, ref$relative_error, tolerance = 0.002)
    expect_equal(row$absolute_error_variance, ref$absolute_error, tolerance = 0.002)
    expect_equal(row$generalizability, ref$g_coefficient, tolerance = 0.002)
    expect_equal(row$dependability, ref$phi_coefficient, tolerance = 0.002)
  }
})
