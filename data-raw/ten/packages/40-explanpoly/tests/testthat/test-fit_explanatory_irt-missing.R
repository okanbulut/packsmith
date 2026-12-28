test_that("missing responses use the observed likelihood and all-missing rows are removed", {
  set.seed(2081)
  n <- 180
  theta <- rnorm(n)
  responses <- sapply(c(0.9, 1.2, 1.4, 1.1), function(a) {
    u <- runif(n)
    rowSums(sapply(c(-0.8, 0.8), function(b) u < plogis(a * (theta - b))))
  })
  colnames(responses) <- paste0("item", 1:4)
  responses[cbind(seq(1, n, 3), rep(1:4, length.out = length(seq(1, n, 3))))] <- NA

  # Independently maximize the observed-response likelihood using normal
  # Gauss-Hermite quadrature. Missing item contributions are exactly one.
  q <- 31
  jacobi <- matrix(0, q, q)
  for (j in seq_len(q - 1)) jacobi[j, j + 1] <- jacobi[j + 1, j] <- sqrt(j)
  eig <- eigen(jacobi, symmetric = TRUE)
  nodes <- eig$values
  weights <- eig$vectors[1, ]^2
  negloglik <- function(par) {
    likelihood <- matrix(1, q, n)
    for (j in 1:4) {
      a <- exp(par[j])
      d1 <- par[4 + j]
      d2 <- d1 - exp(par[8 + j])
      p1 <- plogis(a * nodes + d1)
      p2 <- plogis(a * nodes + d2)
      probabilities <- cbind(1 - p1, p1 - p2, p2)
      observed <- which(!is.na(responses[, j]))
      likelihood[, observed] <- likelihood[, observed, drop = FALSE] *
        probabilities[, responses[observed, j] + 1, drop = FALSE]
    }
    -sum(log(colSums(likelihood * weights)))
  }
  optimum <- stats::optim(c(rep(0, 4), rep(0.8, 4), rep(log(1.6), 4)),
                          negloglik, method = "BFGS",
                          control = list(maxit = 500, reltol = 1e-9))
  set.seed(2082)
  observed_fit <- fit_explanatory_irt(responses)
  expect_equal(unname(observed_fit$fit$log_likelihood), -optimum$value,
               tolerance = 0.002)

  person_covariates <- data.frame(x = rnorm(n))
  with_empty <- rbind(responses, rep(NA_real_, ncol(responses)))
  cov_with_empty <- rbind(person_covariates, data.frame(x = 100))
  set.seed(2083)
  expect_warning(full_fit <- fit_explanatory_irt(
    with_empty, person_covariates = cov_with_empty, latent_regression = ~x))
  set.seed(2083)
  reduced_fit <- fit_explanatory_irt(
    responses, person_covariates = person_covariates, latent_regression = ~x)
  expect_equal(full_fit$coefficients, reduced_fit$coefficients, tolerance = 0.002)
  expect_equal(full_fit$fit, reduced_fit$fit, tolerance = 0.002)

  bad_person <- person_covariates
  bad_person$x[1] <- NA_real_
  expect_error(fit_explanatory_irt(responses, person_covariates = bad_person))
  item_covariates <- data.frame(z = c(0, 1, NA, 1))
  expect_error(fit_explanatory_irt(responses, item_covariates = item_covariates))
})
