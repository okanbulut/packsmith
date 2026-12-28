test_that("2PL parameters recover generating values and determine scores and curves", {
  (function() {
    set.seed(41021)
    n <- 6000L
    a <- c(0.8, 1.0, 1.2, 1.4, 1.1, 1.5, 0.9, 1.3)
    b <- c(-0.8, -0.5, -0.2, 0.1, 0.3, 0.6, 0.8, -0.4)
    items <- paste0("I", seq_along(a))
    theta <- rnorm(n)
    p <- plogis(outer(theta, a, "*") - rep(a * b, each = n))
    y <- matrix(as.numeric(runif(length(p)) < p), nrow = n,
                dimnames = list(NULL, items))
    y[1, c(2, 5)] <- NA
    y[2, c(1, 4, 7)] <- NA
    y[3, 8] <- NA
    y[(n - 1L):n, ] <- NA
    grid <- c(-3, -1.25, 0, 0.7, 2.5)

    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    result <- fit_plot_score_2pl(y, theta_grid = grid)
    pars <- result$item_parameters
    expect_equal(nrow(pars), length(items))
    expect_setequal(pars$item, items)
    pars <- pars[match(items, pars$item), , drop = FALSE]
    expect_gt(pars$discrimination[1], 0)
    expect_lt(max(abs(pars$discrimination - a)), 0.30)
    expect_lt(max(abs(pars$difficulty - b)), 0.20)

    scores <- result$person_scores
    expect_equal(nrow(scores), n)
    expect_equal(sort(scores$row), seq_len(n))
    scores <- scores[match(seq_len(n), scores$row), , drop = FALSE]
    expect_true(all(is.na(scores$theta[(n - 1L):n])))
    expect_true(all(is.na(scores$se[(n - 1L):n])))
    for (i in c(1L, 2L, 3L, 10L, 100L, 1000L)) {
      observed <- !is.na(y[i, ])
      ai <- pars$discrimination[observed]
      bi <- pars$difficulty[observed]
      yi <- y[i, observed]
      log_posterior <- function(t) {
        z <- ai * (t - bi)
        sum(ifelse(yi == 1, plogis(z, log.p = TRUE),
                   plogis(-z, log.p = TRUE))) - t^2 / 2
      }
      mode <- optimize(log_posterior, c(-12, 12), maximum = TRUE,
                       tol = 1e-10)$maximum
      pi <- plogis(ai * (mode - bi))
      se <- 1 / sqrt(1 + sum(ai^2 * pi * (1 - pi)))
      expect_lt(abs(scores$theta[i] - mode), 0.002)
      expect_lt(abs(scores$se[i] - se), 0.002)
    }

    curves <- result$curves
    j <- match(curves$item, items)
    g <- match(curves$theta, grid)
    expect_false(anyNA(j))
    expect_false(anyNA(g))
    expect_equal(sort((j - 1L) * length(grid) + g),
                 seq_len(length(items) * length(grid)))
    expected <- plogis(pars$discrimination[j] *
                       (curves$theta - pars$difficulty[j]))
    expect_equal(curves$probability, expected, tolerance = 1e-7)
    expect_equal(result$plot_limits$xlim, range(grid))
    expect_equal(result$plot_limits$ylim, c(0, 1))
  })()
})
