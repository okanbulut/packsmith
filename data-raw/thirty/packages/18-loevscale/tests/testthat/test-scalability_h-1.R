test_that("scalability coefficients match exametrika on complete data", {
  set.seed(1842)
  n <- 600
  trait <- rnorm(n)

  binary <- sapply(c(-1, -0.3, 0.4, 1), function(difficulty) {
    rbinom(n, 1, plogis(1.3 * trait - difficulty))
  })
  colnames(binary) <- paste0("item", seq_len(ncol(binary)))

  polytomous <- sapply(c(-0.5, 0, 0.4, 0.8), function(difficulty) {
    score <- trait + rnorm(n, sd = 0.8) - difficulty
    as.integer(score > -0.8) + as.integer(score > 0) + as.integer(score > 0.9)
  })
  colnames(polytomous) <- paste0("item", seq_len(ncol(polytomous)))

  for (responses in list(as.data.frame(binary), polytomous)) {
    actual <- scalability_h(responses)
    reference <- exametrika::Scalability(responses)

    expect_true(is.numeric(actual$item_h))
    expect_identical(names(actual$item_h), colnames(responses))
    expect_length(actual$item_h, ncol(responses))
    expect_true(is.numeric(actual$scale_h))
    expect_length(actual$scale_h, 1)
    expect_equal(as.numeric(actual$item_h), as.numeric(reference$Hj), tolerance = 1e-5)
    expect_equal(as.numeric(actual$scale_h), as.numeric(reference$H), tolerance = 1e-5)
  }
})
