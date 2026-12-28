test_that("missing observations are removed according to the matching-score rule", {
  set.seed(1203)
  n <- 1600
  x <- stats::rnorm(n)
  g <- stats::rbinom(n, 1, 0.5)
  dat <- as.data.frame(sapply(1:4, function(j) {
    stats::rbinom(n, 1, stats::plogis(-0.3 + 0.5*x + 0.2*j*g + 0.1*x*g))
  }))
  names(dat) <- paste0("item", 1:4)
  g[c(1, 2)] <- NA
  x[c(3, 4)] <- NA
  dat[c(1, 5, 6), 1] <- NA
  dat[c(3, 7, 8, 9), 2] <- NA
  dat[c(10, 11), 3] <- NA
  dat[c(12, 13, 14, 15, 16), 4] <- NA

  for (supplied in c(FALSE, TRUE)) {
    if (supplied) {
      result <- logistic_dif(dat, group = g, focal = 1, match = x)
    } else {
      result <- logistic_dif(dat, group = g, focal = 1)
    }
    for (j in seq_along(dat)) {
      score <- if (supplied) x else rowSums(dat)
      keep <- !is.na(g) & !is.na(score) & !is.na(dat[[j]])
      y <- dat[[j]][keep]
      ability <- score[keep]
      group <- g[keep]
      m1 <- stats::glm(y ~ ability, family = stats::binomial())
      m2 <- stats::glm(y ~ ability + group, family = stats::binomial())
      m3 <- stats::glm(y ~ ability * group, family = stats::binomial())
      lr <- c(stats::deviance(m1) - stats::deviance(m2),
              stats::deviance(m2) - stats::deviance(m3),
              stats::deviance(m1) - stats::deviance(m3))
      p <- stats::pchisq(lr, df = c(1, 1, 2), lower.tail = FALSE)
      row <- result[match(names(dat)[j], result$item), , drop = FALSE]
      expect_equal(row$n, sum(keep))
      expect_equal(c(row$uniform_chisq, row$nonuniform_chisq, row$overall_chisq), lr, tolerance = 1e-7)
      expect_equal(c(row$uniform_p, row$nonuniform_p, row$overall_p), p, tolerance = 1e-7)
      expect_equal(row$group_log_odds, unname(stats::coef(m3)["group"]), tolerance = 1e-7)
      expect_equal(row$interaction_log_odds, unname(stats::coef(m3)["ability:group"]), tolerance = 1e-7)
    }
  }
})
