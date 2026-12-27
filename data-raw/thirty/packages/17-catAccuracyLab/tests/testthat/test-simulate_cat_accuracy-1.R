test_that('adaptive selections, EAP estimates, and accuracy measures agree with independent calculations', {
  bank <- data.frame(
    a = c(1.8, 1.3, 0.9, 1.5, 1.1),
    b = c(0, -1.2, 1.3, 0.8, -0.7),
    c = c(0, 0.15, 0.05, 0.10, 0),
    d = c(1, 0.95, 0.90, 1, 1)
  )
  rownames(bank) <- as.character(seq_len(nrow(bank)))
  abilities <- c(-1.5, -0.5, 0, 0.7, 1.5)
  set.seed(412)
  result <- simulate_cat_accuracy(bank, abilities, 3L)
  ex <- result$examinees
  adm <- result$administrations
  s <- result$summary

  expect_equal(nrow(ex), length(abilities))
  expect_equal(sort(ex$true_ability), sort(abilities))
  expect_equal(anyDuplicated(ex$examinee_id), 0L)
  expect_equal(nrow(adm), 3L * length(abilities))
  expect_equal(nrow(s), 1L)

  # For P = c + (d-c)L, L = logistic(a*(theta-b)), Fisher
  # information is (dP/dtheta)^2 / (P*(1-P)).
  information <- function(theta) {
    L <- stats::plogis(bank$a * (theta - bank$b))
    p <- bank$c + (bank$d - bank$c) * L
    dp <- (bank$d - bank$c) * bank$a * L * (1 - L)
    dp^2 / (p * (1 - p))
  }
  # EAP is the ratio of the first and zeroth likelihood-weighted
  # standard normal integrals; responses are conditionally independent.
  eap <- function(items, responses) {
    likelihood_prior <- function(theta) {
      value <- stats::dnorm(theta)
      for (j in seq_along(items)) {
        i <- items[j]
        p <- bank$c[i] + (bank$d[i] - bank$c[i]) *
          stats::plogis(bank$a[i] * (theta - bank$b[i]))
        value <- value * if (responses[j] == 1) p else (1 - p)
      }
      value
    }
    denominator <- stats::integrate(likelihood_prior, -Inf, Inf)$value
    numerator <- stats::integrate(function(x) x * likelihood_prior(x), -Inf, Inf)$value
    numerator / denominator
  }

  expect_true(all(as.character(adm$examinee_id) %in% as.character(ex$examinee_id)))
  for (r in seq_len(nrow(ex))) {
    rows <- adm[as.character(adm$examinee_id) == as.character(ex$examinee_id[r]), , drop = FALSE]
    rows <- rows[order(rows$position), , drop = FALSE]
    expect_equal(as.numeric(rows$position), c(1, 2, 3))
    items <- match(as.character(rows$item_id), rownames(bank))
    expect_false(anyNA(items))
    expect_equal(anyDuplicated(items), 0L)
    expect_true(all(rows$response %in% c(0, 1)))
    for (k in seq_along(items)) {
      previous <- if (k == 1L) integer(0) else seq_len(k - 1L)
      theta <- if (k == 1L) 0 else eap(items[previous], rows$response[previous])
      available <- setdiff(seq_len(nrow(bank)), items[previous])
      info <- information(theta)
      # Allow a small difference for numerical EAP quadrature.
      expect_lte(max(info[available]) - info[items[k]], 0.005)
    }
    expect_equal(ex$estimated_ability[r], eap(items, rows$response), tolerance = 0.02)
  }

  valid <- is.finite(ex$estimated_ability)
  errors <- ex$estimated_ability[valid] - ex$true_ability[valid]
  expect_equal(as.numeric(s$n_total), as.numeric(nrow(ex)))
  expect_equal(as.numeric(s$n_valid), as.numeric(sum(valid)))
  if (length(errors)) {
    expect_equal(s$bias, mean(errors), tolerance = 1e-10)
    expect_equal(s$rmse, sqrt(mean(errors^2)), tolerance = 1e-10)
  } else {
    expect_true(is.na(s$bias))
    expect_true(is.na(s$rmse))
  }
})
