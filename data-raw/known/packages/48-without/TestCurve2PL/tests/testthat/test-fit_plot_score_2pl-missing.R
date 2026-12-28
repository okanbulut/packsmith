test_that("missing responses are unobserved and empty rows are excluded", {
  (function() {
    set.seed(7182)
    n <- 2500L
    a <- c(0.8, 1.0, 1.2, 1.4, 1.1, 1.5, 0.9, 1.3)
    b <- c(-0.8, -0.5, -0.2, 0.1, 0.3, 0.6, 0.8, -0.4)
    theta <- rnorm(n)
    p <- plogis(outer(theta, a, "*") - rep(a * b, each = n))
    y <- matrix(as.numeric(runif(length(p)) < p), nrow = n)
    colnames(y) <- paste0("I", seq_along(a))
    y[1, c(1, 3, 6)] <- NA
    y[2, c(2, 5)] <- NA
    grid <- c(-2, 0, 2)

    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    base <- fit_plot_score_2pl(y, theta_grid = grid)
    extended <- fit_plot_score_2pl(rbind(y, rep(NA_real_, ncol(y)),
                                          rep(NA_real_, ncol(y))),
                                   theta_grid = grid)
    items <- colnames(y)
    p1 <- base$item_parameters[match(items, base$item_parameters$item), ]
    p2 <- extended$item_parameters[match(items, extended$item_parameters$item), ]
    expect_lt(max(abs(p1$discrimination - p2$discrimination)), 0.002)
    expect_lt(max(abs(p1$difficulty - p2$difficulty)), 0.002)

    s1 <- base$person_scores[match(seq_len(n), base$person_scores$row), ]
    s2 <- extended$person_scores[match(seq_len(n + 2L), extended$person_scores$row), ]
    expect_true(all(is.na(s2$theta[(n + 1L):(n + 2L)])))
    expect_true(all(is.na(s2$se[(n + 1L):(n + 2L)])))
    expect_lt(max(abs(s1$theta - s2$theta[seq_len(n)])), 0.002)
    expect_lt(max(abs(s1$se - s2$se[seq_len(n)])), 0.002)

    for (i in 1:2) {
      observed <- !is.na(y[i, ])
      ai <- p1$discrimination[observed]
      bi <- p1$difficulty[observed]
      yi <- y[i, observed]
      log_posterior <- function(t) {
        z <- ai * (t - bi)
        sum(ifelse(yi == 1, plogis(z, log.p = TRUE),
                   plogis(-z, log.p = TRUE))) - t^2 / 2
      }
      mode <- optimize(log_posterior, c(-12, 12), maximum = TRUE,
                       tol = 1e-10)$maximum
      pi <- plogis(ai * (mode - bi))
      expect_lt(abs(s1$theta[i] - mode), 0.002)
      expect_lt(abs(s1$se[i] - 1 / sqrt(1 + sum(ai^2 * pi * (1 - pi)))),
                0.002)
    }

    invalid <- y
    invalid[, 1] <- NA_real_
    expect_error(fit_plot_score_2pl(invalid, theta_grid = grid))
    invalid[1:100, 1] <- 0
    expect_error(fit_plot_score_2pl(invalid, theta_grid = grid))
    invalid[1:100, 1] <- 1
    expect_error(fit_plot_score_2pl(invalid, theta_grid = grid))
  })()
})
