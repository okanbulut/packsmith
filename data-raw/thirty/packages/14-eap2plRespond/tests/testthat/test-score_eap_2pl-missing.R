test_that("missing responses are omitted per respondent", {
  items <- data.frame(a = c(0.7, 1.2, 1.8, 0.9),
                      b = c(-1.1, -0.2, 0.6, 1.4))
  responses <- rbind(
    partial = c(NA, 1, 0, NA),
    single = c(1, NA, NA, NA),
    empty = c(NA, NA, NA, NA),
    other = c(0, 1, NA, 1)
  )
  actual <- score_eap_2pl(responses, items, nqp = 2001)

  # Independently integrate the normal-prior posterior after dropping NAs.
  posterior_mean <- function(y, item_subset) {
    likelihood_prior <- function(theta) {
      value <- stats::dnorm(theta)
      for (j in seq_along(y)) {
        logit <- item_subset$a[j] * (theta - item_subset$b[j])
        value <- value * stats::plogis(if (y[j] == 1) logit else -logit)
      }
      value
    }
    stats::integrate(function(theta) theta * likelihood_prior(theta), -4, 4)$value /
      stats::integrate(likelihood_prior, -4, 4)$value
  }
  expected <- c(
    posterior_mean(c(1, 0), items[c(2, 3), , drop = FALSE]),
    posterior_mean(1, items[1, , drop = FALSE]),
    NA_real_,
    posterior_mean(c(0, 1, 1), items[c(1, 2, 4), , drop = FALSE])
  )
  expect_identical(names(actual), rownames(responses))
  expect_true(is.na(actual[3]))
  expect_equal(unname(actual), expected, tolerance = 0.001)
})
