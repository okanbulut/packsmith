test_that("missing responses do not alter fitted numerical results", {
  # The plan does not specify category probabilities or the binary
  # reformatting rule, so it does not determine a valid recovery simulation.
  # This test covers the missing-response portion of the check instead.
  set.seed(712)
  d <- expand.grid(pid = seq_len(120), iid = seq_len(6))
  person_x <- rnorm(120)
  person_b <- rnorm(120, sd = 0.5)
  item_z <- c(-1.2, -0.7, -0.2, 0.2, 0.7, 1.2)
  d$x <- person_x[d$pid]
  d$z <- item_z[d$iid]
  eta <- 0.6 * d$x - 0.5 * d$z + person_b[d$pid]
  first <- rbinom(nrow(d), 1, plogis(eta + 0.4))
  second <- rbinom(nrow(d), 1, plogis(eta - 0.7))
  d$score <- as.integer(first * (1 + second))

  extra <- d[1:3, , drop = FALSE]
  extra$score <- NA_integer_
  with_missing <- rbind(d, extra)
  f <- resp ~ 0 + step + x + z + (1 | person_id)

  clean_fit <- fit_poly_explanatory(d, id = "pid", item = "iid",
                                    response = "score", formula = f)
  missing_fit <- fit_poly_explanatory(with_missing, id = "pid", item = "iid",
                                      response = "score", formula = f)
  expect_equal(missing_fit$n_responses, as.integer(nrow(d)))
  expect_equal(missing_fit$n_missing_responses, 3L)
  expect_equal(clean_fit$n_missing_responses, 0L)
  expect_equal(missing_fit$fixed_effects, clean_fit$fixed_effects,
               tolerance = 1e-6)
  expect_equal(missing_fit$random_effects, clean_fit$random_effects,
               tolerance = 1e-6)
  expect_equal(missing_fit$log_likelihood, clean_fit$log_likelihood,
               tolerance = 1e-6)
})
