test_that("dichotomous response rates agree with psychotools", {
  n <- 12000L
  theta <- rep(c(-1.2, 0, 1.3), each = n)
  b <- c(-1, 0.2, 1.1)
  cases <- list(
    list(model = "1PL", items = data.frame(b = b), a = rep(1, 3), g = rep(0, 3)),
    list(model = "1PL", items = data.frame(a = rep(1.3, 3), b = b), a = rep(1.3, 3), g = rep(0, 3)),
    list(model = "2PL", items = data.frame(a = c(0.7, 1.2, 1.8), b = b), a = c(0.7, 1.2, 1.8), g = rep(0, 3)),
    list(model = "3PL", items = data.frame(a = c(0.7, 1.2, 1.8), b = b, g = c(0.1, 0.2, 0.3)), a = c(0.7, 1.2, 1.8), g = c(0.1, 0.2, 0.3))
  )
  set.seed(1401)
  for (case in cases) {
    actual <- simulate_responses(theta = theta, model = case$model, items = case$items, D = 1)
    reference <- psychotools::rpl(theta = theta, a = case$a, b = b, g = case$g, return_setting = FALSE)
    for (ability in unique(theta)) {
      rows <- theta == ability
      expect_lt(max(abs(colMeans(actual[rows, , drop = FALSE]) - colMeans(reference[rows, , drop = FALSE]))), 0.035)
    }
  }
})
