test_that("missing responses are omitted and unobserved people are excluded", {
  set.seed(715)
  n <- 600
  skill <- stats::rbinom(n, 1, 0.5)
  p <- ifelse(skill == 1, 0.85, 0.10)
  first <- stats::rbinom(n, 1, p)
  other <- matrix(stats::rbinom(n * 4, 1, rep(p, 4)), nrow = n)
  responses <- rbind(cbind(first, first, other),
                     c(NA, 1, 1, 0, 1, 1),
                     c(1, NA, 1, 0, 1, 1),
                     rep(NA_real_, 6))
  rownames(responses) <- c(paste0("p", seq_len(n)), "partial_a", "partial_b", "unobserved")
  colnames(responses) <- paste0("item", seq_len(6))
  q <- matrix(1, nrow = 6, ncol = 1,
              dimnames = list(colnames(responses), "skill1"))

  fit <- fit_dina(responses, q)
  without_unobserved <- fit_dina(responses[rownames(responses) != "unobserved", , drop = FALSE], q)
  m <- fit$mastery
  missing_person <- m[m$person == "unobserved", , drop = FALSE]
  expect_equal(nrow(missing_person), 1L)
  expect_true(is.na(missing_person$mastery_probability))
  expect_true(is.na(missing_person$mastered))

  observed_names <- rownames(responses)[rownames(responses) != "unobserved"]
  m1 <- m[match(observed_names, m$person), ]
  m2 <- without_unobserved$mastery[match(observed_names, without_unobserved$mastery$person), ]
  expect_equal(m1$mastery_probability, m2$mastery_probability, tolerance = 1e-5)
  expect_equal(m1$mastered, m2$mastered)
  ip1 <- fit$item_parameters[match(rownames(q), fit$item_parameters$item), ]
  ip2 <- without_unobserved$item_parameters[match(rownames(q), without_unobserved$item_parameters$item), ]
  expect_equal(ip1$guess, ip2$guess, tolerance = 1e-5)
  expect_equal(ip1$slip, ip2$slip, tolerance = 1e-5)

  # The first two items have identical data apart from the two mirror-image
  # partial rows. Omitting missing contributions makes their likelihoods equal.
  a <- m[m$person == "partial_a", , drop = FALSE]
  b <- m[m$person == "partial_b", , drop = FALSE]
  expect_false(is.na(a$mastery_probability))
  expect_equal(a$mastery_probability, b$mastery_probability, tolerance = 0.002)
  expect_equal(a$mastered, b$mastered)

  no_item_data <- responses
  no_item_data[, 3] <- NA
  expect_error(fit_dina(no_item_data, q))
})
