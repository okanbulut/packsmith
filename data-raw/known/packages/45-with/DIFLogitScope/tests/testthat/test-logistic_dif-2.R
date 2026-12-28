test_that('nested fits recover LR tests, Nagelkerke change, and magnitude', {
  # For each pattern of the three other items, the reference group has
  # 2, 4, 6, or 8 target successes out of 10 as the other-item score
  # goes from 0 to 3; the focal group has 6, 7, 8, or 9 out of 10.
  patterns <- expand.grid(a = 0:1, b = 0:1, c = 0:1, g = 0:1, y = 0:1)
  other_score <- patterns$a + patterns$b + patterns$c
  successes <- ifelse(patterns$g == 0, c(2, 4, 6, 8)[other_score + 1],
                      c(6, 7, 8, 9)[other_score + 1])
  frequencies <- ifelse(patterns$y == 1, successes, 10 - successes)
  expanded <- patterns[rep(seq_len(nrow(patterns)), frequencies), , drop = FALSE]
  responses <- data.frame(target = expanded$y, a = expanded$a, b = expanded$b, c = expanded$c)
  group <- expanded$g
  score <- rowSums(responses)

  for (alpha in c(0.05, 0.20)) {
    result <- logistic_dif(responses, group, focal = 1, alpha = alpha)
    result <- result[match(names(responses), result$item), , drop = FALSE]
    expect_equal(as.character(result$item), names(responses))
    expect_equal(as.numeric(result$n), rep(as.numeric(nrow(responses)), ncol(responses)))
    for (j in seq_along(responses)) {
      d <- data.frame(y = responses[[j]], score = score, group = group)
      m0 <- stats::glm(y ~ 1, family = stats::binomial(), data = d)
      m1 <- stats::glm(y ~ score, family = stats::binomial(), data = d)
      m2 <- stats::glm(y ~ score + group, family = stats::binomial(), data = d)
      m3 <- stats::glm(y ~ score * group, family = stats::binomial(), data = d)
      # Bernoulli log likelihood is sum(y*log(p) + (1-y)*log(1-p)).
      ll <- vapply(list(m0, m1, m2, m3), function(m) {
        p <- stats::fitted(m)
        sum(d$y * log(p) + (1 - d$y) * log1p(-p))
      }, numeric(1))
      chisq <- c(2 * (ll[3] - ll[2]), 2 * (ll[4] - ll[3]), 2 * (ll[4] - ll[2]))
      pvalues <- stats::pchisq(chisq, df = c(1, 1, 2), lower.tail = FALSE)
      # The common Nagelkerke denominator is 1 - exp(2*ll0/n).
      delta <- (exp(2 * (ll[1] - ll[2]) / nrow(d)) -
                exp(2 * (ll[1] - ll[4]) / nrow(d))) /
               (1 - exp(2 * ll[1] / nrow(d)))
      magnitude <- if (pvalues[3] >= alpha || delta < 0.035) 'A' else if (delta < 0.07) 'B' else 'C'
      expect_equal(unname(as.numeric(result[j, c('uniform_chisq', 'nonuniform_chisq', 'overall_chisq')])), chisq, tolerance = 0.002)
      expect_equal(unname(as.numeric(result[j, c('uniform_p', 'nonuniform_p', 'overall_p')])), pvalues, tolerance = 0.002)
      expect_equal(result$delta_nagelkerke_r2[j], unname(delta), tolerance = 0.002)
      expect_equal(as.character(result$magnitude[j]), magnitude)
    }
  }
})
