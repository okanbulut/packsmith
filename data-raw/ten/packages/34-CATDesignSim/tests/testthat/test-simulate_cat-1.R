test_that("fixed-length CAT agrees with known paths and catIrt estimates", {
  bank <- cbind(a = c(2, 1.6, 1.2, 0.8, 0.4, 0.2),
                b = 0, c = 0, d = 1)
  rownames(bank) <- as.character(seq_len(nrow(bank)))
  resp <- rbind(c(1, 0, 1, 0, 1, 0),
                c(0, 1, 0, 1, 0, 1),
                c(1, 0, 0, 1, 1, 0),
                c(0, 1, 1, 0, 0, 1))
  abilities <- c(-1, -0.3, 0.3, 1)

  set.seed(123)
  got <- simulate_cat(
    item_bank = bank, abilities = abilities, responses = resp,
    start = list(nrItems = 1, theta = 0, randomesque = 1),
    test = list(method = "BM", itemSelect = "MFI",
                priorDist = "norm", priorPar = c(0, 1), range = c(-4, 4)),
    stop = list(rule = "length", thr = 3),
    final = list(method = "BM", priorDist = "norm",
                 priorPar = c(0, 1), range = c(-4, 4))
  )
  set.seed(123)
  ref <- catIrt::catIrt(
    params = bank[, 1:3], mod = "brm", resp = resp,
    catStart = list(n.start = 1, init.theta = 0, select = "UW-FI",
                    at = "theta", n.select = 1, score = "BME",
                    range = c(-4, 4)),
    catMiddle = list(select = "UW-FI", at = "theta", n.select = 1,
                     score = "BME", range = c(-4, 4), expos = "none"),
    catTerm = list(term = "fixed", score = "BME", n.min = 1, n.max = 3),
    ddist = stats::dnorm, progress = FALSE
  )

  # At theta zero item 1 has the most information. After either first
  # response, item 2 is most informative; after the mixed first two
  # responses, item 3 is most informative. All maxima are unique.
  expected_items <- as.character(1:3)
  expected_theta <- vapply(seq_len(nrow(resp)), function(i) {
    stats::optimize(function(theta) {
      p <- stats::plogis(bank[1:3, "a"] * theta)
      sum(stats::dbinom(resp[i, 1:3], size = 1, prob = p, log = TRUE)) +
        stats::dnorm(theta, log = TRUE)
    }, interval = c(-4, 4), maximum = TRUE, tol = 1e-10)$maximum
  }, numeric(1))

  ex <- got$examinees[match(abilities, got$examinees$true_ability), ]
  expect_equal(ex$true_ability, abilities)
  expect_equal(as.numeric(ex$test_length), as.numeric(ref$cat_length))
  expect_equal(as.numeric(ex$test_length), rep(3, length(abilities)))
  expect_equal(as.numeric(ex$estimated_ability), as.numeric(ref$cat_theta),
               tolerance = 0.002)
  expect_equal(as.numeric(ex$estimated_ability), expected_theta,
               tolerance = 0.002)
  expect_equal(as.numeric(ref$cat_theta), expected_theta, tolerance = 0.002)
  for (i in seq_along(abilities)) {
    adm <- got$administrations[
      got$administrations$examinee_id == ex$examinee_id[i], ]
    adm <- adm[order(adm$sequence), ]
    expect_equal(as.character(adm$item_id), expected_items)
  }
})
