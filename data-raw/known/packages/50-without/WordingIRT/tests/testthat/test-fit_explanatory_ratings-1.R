test_that('the model recovers wording, group, and threshold values', {
  # The first brms model compilation may exceed the requested 20-second limit.
  set.seed(1041)
  n_person <- 80L
  n_item <- 36L
  d <- expand.grid(person_id = seq_len(n_person), item_id = seq_len(n_item))
  d$group <- as.numeric(d$person_id %% 2L == 0L)
  d$wording <- as.numeric(d$item_id %% 2L == 0L)
  person_effect <- rnorm(n_person, 0, 0.5)
  item_effect <- rnorm(n_item, 0, 0.3)
  eta <- 1.4 * d$group - 1.6 * d$wording +
    person_effect[d$person_id] + item_effect[d$item_id]
  true_thresholds <- c(-1, 0.15, 1.2)
  cumulative <- sapply(true_thresholds, function(t) plogis(t - eta))
  u <- runif(nrow(d))
  category <- 1L + rowSums(u > cumulative)
  # The labels deliberately do not sort in category order.
  d$rating <- ordered(c('z', 'a', 'm', 'b')[category],
                      levels = c('z', 'a', 'm', 'b'))
  omitted <- sample(seq_len(nrow(d)), 17L)
  d$rating[omitted] <- NA

  set.seed(1042)
  fit <- fit_explanatory_ratings(
    d, response = 'rating', person = 'person_id', item = 'item_id',
    predictors = ~ group + wording, iter = 300L, chains = 1L
  )

  expect_equal(fit$sample$n_input, nrow(d))
  expect_equal(fit$sample$n_omitted, 17L)
  expect_equal(fit$sample$n_used, nrow(d) - 17L)
  expect_length(fit$coefficients$estimate, 2L)
  expect_length(fit$thresholds$estimate, 3L)
  # Parameter labels are not specified in the plan, so compare sorted values.
  expect_lt(max(abs(sort(fit$coefficients$estimate) - sort(c(1.4, -1.6)))), 0.7)
  expect_lt(max(abs(sort(fit$thresholds$estimate) - true_thresholds)), 0.7)
})
