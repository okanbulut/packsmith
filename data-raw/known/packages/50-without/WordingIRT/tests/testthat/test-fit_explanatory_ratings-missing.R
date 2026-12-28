test_that('missing rows are omitted and declared response levels are retained', {
  # The first brms model compilation may exceed the requested 20-second limit.
  d <- expand.grid(person_id = seq_len(8L), item_id = seq_len(4L))
  d$group <- as.numeric(d$person_id %% 2L == 0L)
  d$wording <- as.numeric(d$item_id %% 2L == 0L)
  category <- 1L + (7L * d$person_id + 11L * d$item_id) %% 3L
  d$rating <- ordered(c('z', 'a', 'm')[category],
                      levels = c('z', 'a', 'm', 'unused'))
  d$rating[1L] <- NA
  d$person_id[2L] <- NA
  d$item_id[3L] <- NA
  d$group[4L] <- NA
  d$wording[5L] <- NA

  set.seed(2041)
  fit <- fit_explanatory_ratings(
    d, response = 'rating', person = 'person_id', item = 'item_id',
    predictors = ~ group + wording, iter = 20L, chains = 1L
  )
  expect_equal(fit$sample$n_input, nrow(d))
  expect_equal(fit$sample$n_used, nrow(d) - 5L)
  expect_equal(fit$sample$n_omitted, 5L)
  # Four declared categories require three common thresholds, even though
  # the last category is unobserved.
  expect_equal(nrow(fit$thresholds), 3L)

  one_category <- d
  one_category$rating[!is.na(one_category$rating)] <- 'z'
  expect_error(fit_explanatory_ratings(
    one_category, response = 'rating', person = 'person_id', item = 'item_id',
    predictors = ~ group + wording, iter = 200L, chains = 1L
  ))
})
