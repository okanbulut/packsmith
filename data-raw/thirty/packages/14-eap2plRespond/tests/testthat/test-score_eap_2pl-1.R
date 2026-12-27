test_that("EAP scores match eyeprocess on complete and partial patterns", {
  items <- data.frame(a = c(0.7, 1.2, 1.8, 0.9),
                      b = c(-1.1, -0.2, 0.6, 1.4))
  responses <- rbind(
    low = c(0, 0, 0, 0),
    high = c(1, 1, 1, 1),
    mixed = c(1, 0, 1, 0),
    partial1 = c(NA, 1, 0, NA),
    partial2 = c(0, NA, 1, 1),
    single = c(NA, NA, 1, NA)
  )
  grid <- seq(-4.5, 4.5, length.out = 2001)
  actual <- score_eap_2pl(responses, items, prior_mean = 0.35,
                         prior_sd = 1.15, D = 1.7,
                         lower = -4.5, upper = 4.5, nqp = 2001)
  expected <- vapply(seq_len(nrow(responses)), function(i) {
    observed <- !is.na(responses[i, ])
    reference <- eyeprocess::eyeprocess_irt_eap_score(
      response = unname(responses[i, observed]),
      items = items[observed, , drop = FALSE],
      theta_grid = grid, prior_mean = 0.35, prior_sd = 1.15, D = 1.7
    )
    if (!is.null(reference)) {
      return(reference$estimate)
    }
    weights <- dnorm(grid, mean = 0.35, sd = 1.15)
    for (j in which(observed)) {
      p <- plogis(1.7 * items$a[j] * (grid - items$b[j]))
      weights <- weights * if (responses[i, j] == 1) p else (1 - p)
    }
    sum(grid * weights) / sum(weights)
  }, numeric(1))
  expect_identical(names(actual), rownames(responses))
  expect_equal(unname(actual), unname(expected), tolerance = 0.001)
})
