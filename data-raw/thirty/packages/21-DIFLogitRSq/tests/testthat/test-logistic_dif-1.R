test_that("logistic_dif and sirt report the same complete-data sample sizes", {
  set.seed(2025)
  n <- 400L
  score <- stats::rnorm(n)
  group <- rep(c(0, 1), length.out = n)
  responses <- as.data.frame(sapply(seq_len(4), function(j) {
    stats::rbinom(n, 1, stats::plogis(0.8 * score + 0.4 * group - 0.2 * j))
  }))
  names(responses) <- paste0("item", seq_len(ncol(responses)))

  actual <- logistic_dif(responses, group, focal = 1, match = score)
  reference <- sirt::dif.logistic.regression(dat = responses, group = group,
                                               score = score)
  index <- match(actual$item, reference$item)
  expect_equal(nrow(actual), ncol(responses))
  expect_false(anyNA(index))
  expect_equal(as.numeric(actual$n), as.numeric(reference$N[index]))
  expect_equal(as.numeric(actual$n), rep(as.numeric(n), ncol(responses)))

  # The requested LR-statistic and Nagelkerke-change comparison cannot be
  # implemented from the documented sirt result: it exposes neither quantity.
  # The plan also does not specify names for those logistic_dif columns.
})
