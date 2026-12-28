test_that("missing responses, abilities and item parameters are rejected", {
  bank <- cbind(a = c(2, 1.6, 1.2, 0.8, 0.4, 0.2),
                b = 0, c = 0, d = 1)
  resp <- rbind(c(1, 0, 1, 0, 1, 0), c(0, 1, 0, 1, 0, 1))
  args <- list(
    item_bank = bank, abilities = c(-0.5, 0.5), responses = resp,
    start = list(nrItems = 1, theta = 0, randomesque = 1),
    test = list(method = "BM", itemSelect = "MFI",
                priorDist = "norm", priorPar = c(0, 1)),
    stop = list(rule = "length", thr = 3),
    final = list(method = "BM", priorDist = "norm", priorPar = c(0, 1))
  )
  set.seed(123)
  expect_error(do.call(simulate_cat, args), NA)

  bad <- args
  bad$responses[1, 6] <- NA_real_
  expect_error(do.call(simulate_cat, bad))

  bad <- args
  bad$abilities[1] <- NA_real_
  expect_error(do.call(simulate_cat, bad))

  bad <- args
  bad$item_bank[6, 2] <- NA_real_
  expect_error(do.call(simulate_cat, bad))
})
