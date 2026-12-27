test_that("accuracy matches Rud.P for positive standard errors", {
  cut <- 0.4
  ability <- c(-1.4, -0.15, 0.4, 0.8, 1.8, 0.1)
  se <- c(0.3, 0.7, 1.1, 0.2, 1.5, 0.4)

  assigned_prob <- vapply(seq_along(ability), function(i) {
    probabilities <- as.numeric(cacIRT::Rud.P(
      cutscore = cut, theta = ability[i], sem = se[i]
    )$Conditional$Accuracy)
    probabilities[1L]
  }, numeric(1))

  result <- rudner_accuracy(ability, se, cut)
  expect_equal(result, c(accuracy = mean(assigned_prob)), tolerance = 1e-7)

  mixed <- rudner_accuracy(c(ability, cut), c(se, 0), cut)
  expect_equal(mixed, c(accuracy = mean(c(assigned_prob, 1))), tolerance = 1e-7)
})

test_that("zero standard errors give perfect classification", {
  result <- rudner_accuracy(c(-1, 0.4, 2), c(0, 0, 0), 0.4)
  expect_equal(result, c(accuracy = 1))
})
