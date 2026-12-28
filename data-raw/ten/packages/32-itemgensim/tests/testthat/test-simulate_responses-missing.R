test_that("missing abilities and required item parameters cause errors", {
  dichotomous <- data.frame(a = 1, b = 0, g = 0.2)
  expect_error(simulate_responses(theta = c(0, NA_real_), model = "1PL", items = data.frame(b = 0)))
  expect_error(simulate_responses(theta = 0, model = "1PL", items = data.frame(b = NA_real_)))
  expect_error(simulate_responses(theta = 0, model = "2PL", items = data.frame(a = NA_real_, b = 0)))
  expect_error(simulate_responses(theta = 0, model = "3PL", items = data.frame(a = 1, b = 0, g = NA_real_)))

  for (model in c("GRM", "GPCM")) {
    missing_a <- data.frame(a = NA_real_)
    missing_a$d <- list(c(-1, 1))
    expect_error(simulate_responses(theta = 0, model = model, items = missing_a))
    missing_d <- data.frame(a = 1)
    missing_d$d <- list(c(-1, NA_real_))
    expect_error(simulate_responses(theta = 0, model = model, items = missing_d))
  }
})
