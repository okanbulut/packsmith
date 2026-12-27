test_that("person_lz agrees with mirt Zh on a fitted 2PL model", {
  set.seed(418)
  a <- matrix(c(0.7, 0.9, 1.1, 1.3, 0.8, 1.2, 1.4, 1.0), ncol = 1)
  d <- matrix(c(-1.2, -0.8, -0.4, 0, 0.3, 0.6, 0.9, 1.2), ncol = 1)
  responses <- mirt::simdata(a, d, 400, itemtype = rep("2PL", 8))
  fit <- mirt::mirt(responses, 1, itemtype = "2PL", verbose = FALSE)
  fitted_items <- methods::getGeneric("coef", where = asNamespace("mirt"))(fit, IRTpars = TRUE, simplify = TRUE)$items
  item_params <- as.data.frame(fitted_items[, c("a", "b"), drop = FALSE])
  theta <- seq(-1.25, 1.25, length.out = nrow(responses))
  critical <- 0

  reference <- mirt::personfit(fit, Theta = matrix(theta, ncol = 1))
  result <- person_lz(responses, item_params, theta, model = "2PL", D = 1, critical = critical)

  expect_equal(nrow(result), nrow(responses))
  expect_equal(result$n_answered, rep.int(ncol(responses), nrow(responses)))
  expect_equal(result$lz, reference$Zh, tolerance = 1e-5)
  expect_equal(result$flagged, reference$Zh < critical)
  expect_true(any(reference$Zh < critical))
  expect_true(any(reference$Zh >= critical))
})
